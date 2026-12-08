from __future__ import annotations

import json
from pathlib import Path

from fastapi import FastAPI, HTTPException, Query, Request
from fastapi.responses import FileResponse, PlainTextResponse, Response
from fastapi.staticfiles import StaticFiles
from redis.exceptions import RedisError

from gee_extractor import __version__
from gee_extractor.core.config import settings
from gee_extractor.core.models import ExtractionRequest, JobState, JobSubmitResponse
from gee_extractor.core.queue import get_queue, get_redis_connection
from gee_extractor.core.storage import (
    append_log,
    get_raw_dir,
    get_processed_dir,
    get_request_path,
    get_zip_path,
    init_job_dirs,
    load_logs,
    load_state,
    read_json,
    save_request,
    save_state,
    update_state,
)
from gee_extractor.worker.pipeline import _annotate_hydrobasins, _hydrobasins_collection, _pick_seed_basin, _upstream_basins
from gee_extractor.worker.tasks import _zip_job_outputs, run_extraction_job
from gee_extractor.previews import raster_catalogue, raster_png
from gee_extractor.routing import job_routing, routing_csv


LOOPBACK_HOSTS = {"127.0.0.1", "localhost", "::1"}


def _host_name(host_header: str) -> str:
    """Return the host of a Host header without its port or IPv6 brackets."""
    host = host_header.strip().lower()
    if host.startswith("["):
        return host[1:].split("]", 1)[0]
    return host.rsplit(":", 1)[0] if host.count(":") == 1 else host


app = FastAPI(title=settings.app_name, version=__version__)
# The UI and the R app call this API from its own origin, so no CORS policy is
# needed; without one, other websites cannot read responses or send JSON jobs.
# Checking the Host header also blocks DNS-rebinding pages on a loopback bind.
# Starlette's TrustedHostMiddleware cannot parse "[::1]:port", so check here.
if settings.api_host not in {"0.0.0.0", "::"}:
    _allowed_hosts = LOOPBACK_HOSTS | {_host_name(settings.api_host)}

    @app.middleware("http")
    async def _check_host(request: Request, call_next):
        if _host_name(request.headers.get("host", "")) not in _allowed_hosts:
            return PlainTextResponse("Invalid host header", status_code=400)
        return await call_next(request)

PREVIEW_SIMPLIFY_M = 750
PREVIEW_MAX_SUBCATCHMENTS = 150


def _initialize_ee_preview():
    try:
        import ee
    except Exception as exc:
        raise HTTPException(status_code=500, detail="earthengine-api is not installed.") from exc

    try:
        project = (settings.ee_project or "").strip() or None
        if settings.ee_use_service_account:
            key_file = (settings.ee_private_key_file or "").strip()
            account = (settings.ee_service_account_email or "").strip()
            if not key_file or not account:
                raise RuntimeError("Service account mode is enabled but EE credentials are incomplete.")
            credentials = ee.ServiceAccountCredentials(account, key_file)
            ee.Initialize(credentials, project=project)
        else:
            ee.Initialize(project=project)
    except Exception as exc:
        raise HTTPException(
            status_code=500,
            detail=(
                "Earth Engine initialization failed. Check `earthengine authenticate`, "
                "`earthengine set_project`, and app EE settings."
            ),
        ) from exc

    return ee


def _simplify_fc(ee, feature_collection, tolerance_m: int):
    def _simplify(feature):
        feature = ee.Feature(feature)
        geom = feature.geometry().simplify(tolerance_m)
        return ee.Feature(geom).copyProperties(feature)

    return feature_collection.map(_simplify)


def _build_upstream_preview(latitude: float, longitude: float, hydrobasins_level: int) -> dict:
    ee = _initialize_ee_preview()

    basins = _hydrobasins_collection(ee, hydrobasins_level)
    try:
        _, seed_feature = _pick_seed_basin(ee, basins, latitude, longitude)
    except RuntimeError as exc:
        raise HTTPException(status_code=404, detail=str(exc)) from exc

    seed_hybas_id = int(seed_feature.get("HYBAS_ID").getInfo())
    upstream = _upstream_basins(ee, basins, seed_feature.get("HYBAS_ID"))
    upstream_count = int(upstream.size().getInfo())

    domain_fc = ee.FeatureCollection(
        [
            ee.Feature(
                upstream.geometry().dissolve(1).simplify(PREVIEW_SIMPLIFY_M),
                {
                    "layer": "domain",
                    "seed_hybas_id": seed_hybas_id,
                    "upstream_feature_count": upstream_count,
                },
            )
        ]
    )
    domain_geojson = domain_fc.getInfo()

    include_subcatchments = upstream_count <= PREVIEW_MAX_SUBCATCHMENTS
    subcatchments_geojson = None
    message = f"Upstream preview ready for HYBAS_ID {seed_hybas_id} ({upstream_count} catchments)."

    if include_subcatchments:
        subcatchments_geojson = _simplify_fc(ee, upstream, PREVIEW_SIMPLIFY_M).getInfo()
    else:
        message = (
            f"Upstream preview ready for HYBAS_ID {seed_hybas_id}. "
            f"Showing dissolved domain only because {upstream_count} catchments exceeds "
            f"the preview limit of {PREVIEW_MAX_SUBCATCHMENTS}."
        )

    return {
        "seed_hybas_id": seed_hybas_id,
        "hydrobasins_level": hydrobasins_level,
        "upstream_feature_count": upstream_count,
        "subcatchments_included": include_subcatchments,
        "message": message,
        "domain_geojson": domain_geojson,
        "subcatchments_geojson": subcatchments_geojson,
    }


def _build_upstream_geojson(latitude: float, longitude: float, hydrobasins_level: int) -> dict:
    ee = _initialize_ee_preview()
    basins = _hydrobasins_collection(ee, hydrobasins_level)
    try:
        _, seed_feature = _pick_seed_basin(ee, basins, latitude, longitude)
    except RuntimeError as exc:
        raise HTTPException(status_code=404, detail=str(exc)) from exc

    upstream = _upstream_basins(ee, basins, seed_feature.get("HYBAS_ID"))
    return _annotate_hydrobasins(ee, upstream).getInfo()


def _job_upstream_geojson_paths(job_id: str) -> tuple[Path, Path]:
    raw_path = get_raw_dir(job_id) / "Upstream_HydroBASINS.geojson"
    processed_path = get_processed_dir(job_id) / "Upstream_HydroBASINS.geojson"
    return raw_path, processed_path


def _materialize_job_upstream_geojson(job_id: str) -> Path:
    raw_path, processed_path = _job_upstream_geojson_paths(job_id)
    if processed_path.exists():
        return processed_path
    if raw_path.exists():
        processed_path.parent.mkdir(parents=True, exist_ok=True)
        processed_path.write_bytes(raw_path.read_bytes())
        state = load_state(job_id)
        if get_zip_path(job_id).exists() or (state is not None and state.status == "completed"):
            _zip_job_outputs(job_id)
        return processed_path

    request_payload = read_json(get_request_path(job_id))
    if request_payload is None:
        raise HTTPException(status_code=404, detail="Job request not found.")

    request = ExtractionRequest.model_validate(request_payload)
    geojson = _build_upstream_geojson(
        latitude=request.latitude,
        longitude=request.longitude,
        hydrobasins_level=request.hydrobasins_level,
    )

    raw_path.parent.mkdir(parents=True, exist_ok=True)
    processed_path.parent.mkdir(parents=True, exist_ok=True)
    raw_path.write_text(json.dumps(geojson), encoding="utf-8")
    processed_path.write_text(json.dumps(geojson), encoding="utf-8")
    state = load_state(job_id)
    if get_zip_path(job_id).exists() or (state is not None and state.status == "completed"):
        _zip_job_outputs(job_id)
    return processed_path


@app.get("/api/health")
def health() -> dict:
    redis_ok = False
    error = ""
    try:
        redis_ok = bool(get_redis_connection().ping())
    except Exception as exc:
        error = str(exc)

    return {
        "name": settings.app_name,
        "redis_ok": redis_ok,
        "artifact_root": str(settings.artifact_root_path),
        "error": error,
    }


@app.get("/api/preview/upstream")
def preview_upstream(
    latitude: float = Query(..., ge=-90.0, le=90.0),
    longitude: float = Query(..., ge=-180.0, le=180.0),
    hydrobasins_level: int = Query(default=settings.default_hydrobasins_level, ge=1, le=12),
) -> dict:
    return _build_upstream_preview(latitude=latitude, longitude=longitude, hydrobasins_level=hydrobasins_level)


@app.get("/api/jobs/{job_id}/preview/upstream")
def preview_job_upstream(job_id: str) -> dict:
    request_payload = read_json(get_request_path(job_id))
    if request_payload is None:
        raise HTTPException(status_code=404, detail="Job request not found.")

    request = ExtractionRequest.model_validate(request_payload)
    preview = _build_upstream_preview(
        latitude=request.latitude,
        longitude=request.longitude,
        hydrobasins_level=request.hydrobasins_level,
    )
    preview["job_id"] = job_id
    preview["spatial_unit"] = request.spatial_unit
    preview["message"] = f"Extracted upstream catchments for job {job_id}: {preview['message']}"
    return preview


@app.post("/api/jobs", response_model=JobSubmitResponse)
def submit_job(request: ExtractionRequest) -> JobSubmitResponse:
    state = JobState(status="queued", message="Queued")
    job_id = state.job_id

    init_job_dirs(job_id)
    save_request(job_id, request.model_dump(mode="json"))
    save_state(state)

    try:
        queue = get_queue()
        rq_job = queue.enqueue(
            run_extraction_job,
            job_id,
            request.model_dump(mode="json"),
            job_timeout=settings.job_timeout_seconds,
            result_ttl=settings.task_result_ttl_seconds,
        )
    except RedisError as exc:
        update_state(job_id, status="failed", message=f"Redis queue unavailable: {exc}", progress=1.0)
        raise HTTPException(status_code=503, detail="Redis queue unavailable. Start Redis then retry.") from exc

    update_state(job_id, rq_job_id=rq_job.id, message="Queued in Redis")
    return JobSubmitResponse(
        job_id=job_id,
        status_url=f"/api/jobs/{job_id}",
        logs_url=f"/api/jobs/{job_id}/logs",
        download_url=f"/api/jobs/{job_id}/download",
    )


@app.get("/api/jobs/{job_id}")
def get_job(job_id: str) -> dict:
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")
    return state.model_dump(mode="json")


@app.post("/api/jobs/{job_id}/resume", response_model=JobSubmitResponse)
def resume_job(job_id: str) -> JobSubmitResponse:
    """Requeue a failed spatial job with its saved request and source cache."""
    if len(job_id) != 32 or any(c not in "0123456789abcdef" for c in job_id):
        raise HTTPException(status_code=400, detail="Invalid job ID")
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")
    if state.status != "failed":
        raise HTTPException(status_code=409, detail="Only failed jobs can be resumed. Load Job Status to check this job.")
    payload = read_json(get_request_path(job_id))
    if payload is None:
        raise HTTPException(status_code=404, detail="Saved job request not found")
    request = ExtractionRequest.model_validate(payload)
    if request.output_format != "spatial_rasters":
        raise HTTPException(status_code=400, detail="Resume is available for spatial raster jobs only.")

    # Set queued before enqueue: a worker may pick up the job immediately.
    update_state(job_id, status="queued", progress=0.0, started_at=None,
                 finished_at=None, rq_job_id="", output_zip="", output_dir="",
                 message="Resuming with the saved request; reusing completed source files and tiles")
    try:
        rq_job = get_queue().enqueue(
            run_extraction_job, job_id, request.model_dump(mode="json"),
            job_timeout=settings.job_timeout_seconds,
            result_ttl=settings.task_result_ttl_seconds,
        )
    except RedisError as exc:
        update_state(job_id, status="failed", progress=1.0,
                     message=f"Resume failed: Redis queue unavailable: {exc}")
        raise HTTPException(status_code=503, detail="Redis queue unavailable. Start Redis then resume again.") from exc
    update_state(job_id, rq_job_id=rq_job.id)
    append_log(job_id, "Resume requested: keeping saved dates, resolution and completed source files/tiles.")
    return JobSubmitResponse(
        job_id=job_id, status_url=f"/api/jobs/{job_id}",
        logs_url=f"/api/jobs/{job_id}/logs", download_url=f"/api/jobs/{job_id}/download",
    )


@app.get("/api/jobs/{job_id}/logs", response_class=PlainTextResponse)
def get_job_logs(job_id: str) -> str:
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")
    return load_logs(job_id)


@app.get("/api/jobs/{job_id}/spatial-manifest")
def spatial_manifest(job_id: str) -> dict:
    # The job identifier chooses a server-owned directory, never an arbitrary path.
    if len(job_id) != 32 or any(c not in "0123456789abcdef" for c in job_id):
        raise HTTPException(status_code=400, detail="Invalid job ID")
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")
    if state.status != "completed":
        raise HTTPException(status_code=409, detail="Wait for the spatial download job to complete")
    root = settings.artifact_root_path / job_id / "spatial"
    path = root / "app_manifest.json"
    if not path.exists():
        raise HTTPException(status_code=404, detail="This job produced tables. Select Spatial rasters when submitting a new job.")
    manifest = read_json(path)
    manifest["local_root"] = str(root.resolve())
    # Include topology for legacy jobs too, without changing their saved package.
    manifest["routing"] = job_routing(job_id)
    return manifest


@app.get("/api/jobs/{job_id}/routing")
def get_job_routing(job_id: str) -> dict:
    return job_routing(job_id)


@app.get("/api/jobs/{job_id}/download/routing")
def download_job_routing(job_id: str, outlets: bool = False):
    filename = "Routing_outlets.csv" if outlets else "Routing.csv"
    return Response(routing_csv(job_routing(job_id), outlets), media_type="text/csv",
                    headers={"Content-Disposition": f'attachment; filename="{filename}"'})


@app.get("/api/jobs/{job_id}/rasters")
def list_job_rasters(job_id: str) -> dict:
    return raster_catalogue(job_id)


@app.get("/api/jobs/{job_id}/raster-preview")
def preview_job_raster(job_id: str, file: str = Query(...), band: int = Query(1, ge=1)):
    return Response(raster_png(job_id, file, band), media_type="image/png",
                    headers={"Cache-Control": "no-store"})


@app.get("/api/jobs/{job_id}/download")
def download_job_output(job_id: str):
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")
    if state.status != "completed":
        raise HTTPException(status_code=409, detail="Job is not completed yet.")
    if not state.output_zip:
        raise HTTPException(status_code=404, detail="Output zip is not available.")

    zip_path = Path(state.output_zip)
    if not zip_path.is_absolute():
        zip_path = settings.repo_root / zip_path
    if not zip_path.exists():
        raise HTTPException(status_code=404, detail="Output zip file is missing.")

    return FileResponse(path=zip_path, filename=f"gee_extract_{job_id}.zip", media_type="application/zip")


@app.get("/api/jobs/{job_id}/download/upstream-geojson")
def download_job_upstream_geojson(job_id: str):
    state = load_state(job_id)
    if state is None:
        raise HTTPException(status_code=404, detail="Job not found")

    geojson_path = _materialize_job_upstream_geojson(job_id)

    return FileResponse(
        path=geojson_path,
        filename=f"upstream_{job_id}.geojson",
        media_type="application/geo+json",
    )


ui_dir = Path(__file__).resolve().parent / "ui"
app.mount("/", StaticFiles(directory=str(ui_dir), html=True), name="ui")

from __future__ import annotations

from datetime import datetime, timezone
from pathlib import Path
import traceback
import zipfile

from gee_extractor.core.config import settings
from gee_extractor.core.models import ExtractionRequest
from gee_extractor.core.storage import (
    append_log,
    get_job_dir,
    get_processed_dir,
    get_zip_path,
    init_job_dirs,
    load_state,
    update_state,
)
from gee_extractor.worker.pipeline import run_gee_extraction
from gee_extractor.worker.postprocess import build_rwassi_outputs


def _zip_job_outputs(job_id: str) -> Path:
    src_root = get_job_dir(job_id)
    zip_path = get_zip_path(job_id)
    with zipfile.ZipFile(zip_path, "w", zipfile.ZIP_DEFLATED) as zf:
        for path in src_root.rglob("*"):
            if path == zip_path:
                continue
            if path.is_file():
                zf.write(path, arcname=path.relative_to(src_root))
    return zip_path


def run_extraction_job(job_id: str, request_payload: dict) -> dict:
    init_job_dirs(job_id)
    request = ExtractionRequest.model_validate(request_payload)

    update_state(
        job_id,
        status="running",
        message="Running extraction",
        progress=0.05,
        started_at=datetime.now(timezone.utc),
    )
    append_log(job_id, "Worker started extraction job.")

    try:
        if request.output_format == "spatial_rasters":
            from gee_extractor.worker.spatial import build_spatial_package
            warnings = build_spatial_package(job_id, request)
            processed_dir = get_job_dir(job_id) / "spatial"
        else:
            warnings = run_gee_extraction(job_id, request)

            update_state(job_id, status="postprocessing", message="Building rWaSSI tables", progress=0.80)
            post = build_rwassi_outputs(job_id, request)
            warnings.extend(post.warnings)
            processed_dir = get_processed_dir(job_id)

        zip_path = _zip_job_outputs(job_id)
        rel_zip = str(zip_path.relative_to(settings.repo_root)) if zip_path.is_absolute() else str(zip_path)
        rel_out = str(processed_dir.relative_to(settings.repo_root))

        state = update_state(
            job_id,
            status="completed",
            message="Completed",
            progress=1.0,
            finished_at=datetime.now(timezone.utc),
            warnings=sorted(set(warnings)),
            output_zip=rel_zip,
            output_dir=rel_out,
        )
        append_log(job_id, f"Job completed. Output zip: {state.output_zip}")
        return {"job_id": job_id, "status": state.status, "output_zip": state.output_zip}

    except Exception as exc:
        append_log(job_id, f"ERROR: {exc}")
        append_log(job_id, traceback.format_exc())
        state = update_state(
            job_id,
            status="failed",
            message=str(exc),
            progress=1.0,
            finished_at=datetime.now(timezone.utc),
        )
        return {"job_id": job_id, "status": state.status, "error": str(exc)}

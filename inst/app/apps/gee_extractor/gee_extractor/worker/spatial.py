"""Reuse the regional download/QC workflow to build app preparation rasters."""
from __future__ import annotations

import hashlib
import json
from pathlib import Path
import subprocess
import sys

from gee_extractor.core.config import settings
from gee_extractor.core.models import ExtractionRequest
from gee_extractor.core.storage import append_log, get_job_dir, update_state
from gee_extractor.worker.pipeline import _initialize_ee, _hydrobasins_collection, _pick_seed_basin, _upstream_basins, _annotate_hydrobasins
from gee_extractor.routing import routing_from_geojson, routing_csv
from gee_extractor.landcover import igbp_metadata


def build_spatial_package(job_id: str, request: ExtractionRequest) -> list[str]:
    ee, _ = _initialize_ee(job_id)
    basins = _hydrobasins_collection(ee, request.hydrobasins_level)
    _, seed = _pick_seed_basin(ee, basins, request.latitude, request.longitude)
    upstream = _upstream_basins(ee, basins, seed.get("HYBAS_ID"))
    count = int(upstream.size().getInfo())
    # Use the full geometry, never the simplified map preview, for extraction.
    geometry = upstream.geometry().dissolve(1)
    boundary = ee.FeatureCollection([ee.Feature(geometry, {"WS_ID": 1})]).getInfo()
    root = get_job_dir(job_id) / "spatial"
    source = root / "source"
    source.mkdir(parents=True, exist_ok=True)
    boundary_path = source / "boundary.geojson"
    boundary_path.write_text(json.dumps(boundary), encoding="utf-8")
    subcatchments = json.dumps(_annotate_hydrobasins(ee, upstream).getInfo())
    (get_job_dir(job_id) / "raw" / "Upstream_HydroBASINS.geojson").write_text(subcatchments, encoding="utf-8")
    (source / "Upstream_HydroBASINS.geojson").write_text(subcatchments, encoding="utf-8")
    routing = routing_from_geojson(json.loads(subcatchments), seed.get("HYBAS_ID").getInfo())
    (root / "Routing.csv").write_text(routing_csv(routing), encoding="utf-8")
    (root / "Routing_outlets.csv").write_text(routing_csv(routing, outlets=True), encoding="utf-8")
    (source / "selection.json").write_text(json.dumps({"latitude": request.latitude, "longitude": request.longitude,
        "seed_hybas_id": seed.get("HYBAS_ID").getInfo(), "upstream_count": count,
        "hydrobasins_level": request.hydrobasins_level,
        "method": "Full upstream HydroBASINS; individual input catchments, dissolved raster download domain"}), encoding="utf-8")
    append_log(job_id, f"Spatial package: {count} upstream subcatchments for app processing; dissolved domain for raster downloads.")
    code = settings.repo_root / "workflows/global_inputs_2026-10-05/code"

    def run(command: list[str]) -> None:
        # Stream progress without retaining authenticated URLs or credentials in logs.
        with subprocess.Popen(command, cwd=settings.repo_root, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                              text=True) as process:
            for line in process.stdout:
                append_log(job_id, line.rstrip())
            if process.wait() != 0:
                raise RuntimeError(f"Spatial preparation step failed: {Path(command[1]).name}")

    precipitation = "chirps" if -50 <= request.latitude <= 50 else "era5"
    command = [sys.executable, str(code / "download_inputs.py"), "--boundary", str(boundary_path),
               "--output", str(root), "--first-year", str(request.start_date.year),
               "--last-year", str(request.end_date.year), "--precipitation", precipitation,
               "--land-cover-product", request.land_cover_product]
    if request.land_cover_year is not None:
        command.extend(["--land-cover-year", str(request.land_cover_year)])
    if settings.ee_project:
        command.extend(["--project", settings.ee_project])
    if settings.ee_use_service_account:
        command.extend(["--service-account", settings.ee_service_account_email,
                        "--key-file", settings.ee_private_key_file])
    update_state(job_id, message="Downloading native source rasters", progress=.15)
    run(command)
    update_state(job_id, message="Downloading published SAC-SMA soil", progress=.60)
    run(["Rscript", str(code / "download_soil.R"), str(root)])
    update_state(job_id, status="postprocessing", message="Preparing monthly rasters and LAI support", progress=.75)
    run(["Rscript", str(code / "prepare_rasters.R"), str(root)])
    run(["Rscript", str(code / "prepare_app_grid.R"), str(root), str(request.scale_m)])
    manifest = {
        "format": "rWaSSI_spatial_inputs", "schema_version": "1.0", "job_id": job_id,
        "first_year": request.start_date.year, "last_year": request.end_date.year,
        "resolution_m": request.scale_m, "nonvegetated_codes": [3], "impervious_units": "fraction",
        "boundary": "source/Upstream_HydroBASINS.geojson",
        "download_boundary": "source/boundary.geojson", "spatial_unit": "hydrobasins",
        "routing": {"file": "Routing.csv", "outlets_file": "Routing_outlets.csv",
                    "outlet_ws_id": routing["outlet_ws_id"], "link_count": routing["link_count"],
                    "method": routing["method"]},
        "rasters": {"Temp": "rasters/app_grid/temperature_monthly.tif", "Prcp": "rasters/app_grid/precipitation_monthly.tif",
                    "Lc": "rasters/app_grid/landcover_3class.tif", "DEM": "rasters/app_grid/elevation_m.tif",
                    "Soil": "rasters/app_grid/soil_SACSMA_11layer.tif", "Imp": "rasters/app_grid/impervious_fraction_proxy.tif",
                    "LAI": "rasters/app_grid/LAI_monthly_QCaccepted.tif", "Support": "rasters/app_grid/LAI_monthly_support_fraction.tif"},
        "soil": "Published conceptual SAC-SMA parameters; no discharge calibration",
        "coverage": "Missing source values retained; review LAI support and soil coverage before simulation",
        "selection": json.loads((source / "selection.json").read_text()),
        "sources": json.loads((source / "download_settings.json").read_text()),
        "soil_provenance": json.loads((source / "published_soil_provenance.json").read_text()),
        "resampling": {"land_cover": "mode", "soil_elevation_imperviousness": "average",
                       "climate_LAI_support": "bilinear"},
        "cautions": ["Containing-basin outlet domain, not exact delineation at the clicked point.",
                     "Static WorldCover 2021 and GHSL 2020 proxies applied across the requested period.",
                     "500 m or 1 km output cells do not increase native source information."],
    }
    if request.land_cover_product == "modis_igbp":
        cover = igbp_metadata(request.land_cover_year or request.start_date.year)
        manifest["land_cover"] = cover
        manifest["nonvegetated_codes"] = cover["nonvegetated_codes"]
        # Native support for class fractions/LAI avoids losing minority classes
        # or blending accepted retrievals across classes on the display grid.
        manifest["rasters"]["Lc"] = "rasters/" + cover["filename"]
        manifest["rasters"]["LAI"] = "rasters/LAI_monthly_QCaccepted.tif"
        manifest["rasters"]["Support"] = "rasters/LAI_monthly_support_fraction.tif"
        manifest["rasters"]["Imp"] = "rasters/impervious_fraction_proxy.tif"
        manifest["cautions"][1] = f"Static MODIS IGBP {cover['year']} and GHSL 2020 applied across requested period."
        manifest["cautions"].extend([
            "MODIS forest subtypes may be confused in Australia; review against independent land cover.",
            "IGBP labels do not automatically provide class-specific ET/carbon coefficients."])
        manifest["analysis_support"] = "Native IGBP/LAI class-area weighting; 500/1000 m grid is retained for display."
        manifest["resampling"]["input_land_cover_LAI_support"] = "Native grids, exact class-area weights; no display resampling"
    (root / "app_manifest.json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")
    files = [root / manifest["boundary"], root / manifest["download_boundary"],
             root / "Routing.csv", root / "Routing_outlets.csv"] + [root / p for p in manifest["rasters"].values()]
    if request.land_cover_product == "modis_igbp":
        files.extend([source / "land_cover.json", source / f"MCD12Q1_{cover['year']}_native.tif",
                      root / "rasters/app_grid" / cover["filename"], root / "audit/class_mapping.csv"])
    hashes = {}
    for path in files:
        digest = hashlib.sha256()
        with path.open("rb") as stream:
            for block in iter(lambda: stream.read(1024 * 1024), b""):
                digest.update(block)
        hashes[str(path.relative_to(root))] = digest.hexdigest()
    (root / "SHA256.json").write_text(json.dumps(hashes, indent=2), encoding="utf-8")
    return ["HydroBASINS domain represents the outlet of the containing basin, not an exact delineation at the clicked point.",
            "Spatial package requires rWaSSI Process inputs; coverage is checked during preparation."]

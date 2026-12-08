"""Read-only, bounded TIFF plots using the spatial workflow's R dependencies."""
from __future__ import annotations

import json
from pathlib import Path
import subprocess
import tempfile

from fastapi import HTTPException

from gee_extractor.core.config import settings
from gee_extractor.core.storage import load_state

SCRIPT = Path(__file__).with_name("raster_preview.R")


def spatial_root(job_id: str) -> Path:
    if len(job_id) != 32 or any(c not in "0123456789abcdef" for c in job_id):
        raise HTTPException(status_code=400, detail="Invalid job ID")
    if load_state(job_id) is None:
        raise HTTPException(status_code=404, detail="Job not found")
    return (settings.artifact_root_path / job_id / "spatial").resolve()


def available_files(root: Path) -> list[Path]:
    # No tiles, .part downloads, arbitrary server paths or external symlinks.
    return [path for folder in ("rasters/app_grid", "rasters", "source")
            for path in sorted((root / folder).glob("*.tif"))
            if path.is_file() and not path.is_symlink() and ".part" not in path.name.lower()]


def run_r(*args: str) -> subprocess.CompletedProcess:
    try:
        result = subprocess.run(["Rscript", "--vanilla", str(SCRIPT), *args],
                                capture_output=True, text=True, timeout=60)
    except FileNotFoundError as exc:
        raise HTTPException(status_code=503, detail="TIFF previews require Rscript with terra, sf and jsonlite.") from exc
    except subprocess.TimeoutExpired as exc:
        raise HTTPException(status_code=504, detail="TIFF preview timed out; try a prepared app-grid raster.") from exc
    if result.returncode:
        raise HTTPException(status_code=422, detail=result.stderr.strip() or "Cannot preview this TIFF.")
    return result


def raster_catalogue(job_id: str) -> dict:
    root = spatial_root(job_id)
    if not available_files(root):
        return {"job_id": job_id, "rasters": [],
                "message": "No completed spatial TIFFs yet. Refresh after files finish downloading."}
    output = json.loads(run_r("catalogue", str(root)).stdout)
    allowed = {str(path.relative_to(root)) for path in available_files(root)}
    output["rasters"] = [item for item in output["rasters"] if item["file"] in allowed]
    output["job_id"] = job_id
    output["message"] = "Previews are display-only; native downloads and model inputs are unchanged."
    return output


def raster_png(job_id: str, file: str, band: int) -> bytes:
    root = spatial_root(job_id)
    selected = {str(path.relative_to(root)): path for path in available_files(root)}
    if file not in selected:
        raise HTTPException(status_code=404, detail="Select a completed TIFF from this job's preview list.")
    with tempfile.TemporaryDirectory(prefix="rwassi-tiff-preview-") as folder:
        image = Path(folder) / "preview.png"
        run_r("plot", str(root), file, str(band), str(image))
        return image.read_bytes()

from __future__ import annotations

import json
import re
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

from gee_extractor.core.config import settings
from gee_extractor.core.models import JobState


def utcnow_iso() -> str:
    return datetime.now(timezone.utc).isoformat()


def sanitize_label(value: str) -> str:
    value = (value or "").strip()
    value = re.sub(r"[^A-Za-z0-9_-]+", "_", value)
    return value.strip("_")


def ensure_root() -> Path:
    root = settings.artifact_root_path
    root.mkdir(parents=True, exist_ok=True)
    return root


def get_job_dir(job_id: str) -> Path:
    return ensure_root() / job_id


def get_raw_dir(job_id: str) -> Path:
    return get_job_dir(job_id) / "raw"


def get_processed_dir(job_id: str) -> Path:
    return get_job_dir(job_id) / "rwassi_inputs"


def get_state_path(job_id: str) -> Path:
    return get_job_dir(job_id) / "state.json"


def get_request_path(job_id: str) -> Path:
    return get_job_dir(job_id) / "request.json"


def get_log_path(job_id: str) -> Path:
    return get_job_dir(job_id) / "job.log"


def get_zip_path(job_id: str) -> Path:
    return get_job_dir(job_id) / "rwassi_inputs.zip"


def init_job_dirs(job_id: str) -> None:
    get_job_dir(job_id).mkdir(parents=True, exist_ok=True)
    get_raw_dir(job_id).mkdir(parents=True, exist_ok=True)
    get_processed_dir(job_id).mkdir(parents=True, exist_ok=True)


def write_json(path: Path, payload: dict[str, Any]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(payload, indent=2, sort_keys=True), encoding="utf-8")


def read_json(path: Path) -> dict[str, Any] | None:
    if not path.exists():
        return None
    return json.loads(path.read_text(encoding="utf-8"))


def save_request(job_id: str, payload: dict[str, Any]) -> None:
    write_json(get_request_path(job_id), payload)


def append_log(job_id: str, line: str) -> None:
    ts = utcnow_iso()
    msg = f"[{ts}] {line.rstrip()}\n"
    path = get_log_path(job_id)
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a", encoding="utf-8") as fp:
        fp.write(msg)


def load_logs(job_id: str) -> str:
    path = get_log_path(job_id)
    if not path.exists():
        return ""
    return path.read_text(encoding="utf-8")


def save_state(state: JobState) -> None:
    state.updated_at = datetime.now(timezone.utc)
    write_json(get_state_path(state.job_id), state.model_dump(mode="json"))


def load_state(job_id: str) -> JobState | None:
    payload = read_json(get_state_path(job_id))
    if payload is None:
        return None
    return JobState.model_validate(payload)


def update_state(job_id: str, **patch: Any) -> JobState:
    state = load_state(job_id)
    if state is None:
        state = JobState(job_id=job_id)
    data = state.model_dump()
    data.update(patch)
    merged = JobState.model_validate(data)
    save_state(merged)
    return merged

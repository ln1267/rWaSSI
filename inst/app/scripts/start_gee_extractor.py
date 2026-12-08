#!/usr/bin/env python3
"""Start local GEE services for the Shiny app; reuse services already running.

Usage: python scripts/start_gee_extractor.py --result /path/to/startup.json
Requires the existing .venv-gee dependencies, Redis, and configured EE credentials.
No extraction is submitted by this launcher. Services continue after Shiny closes.
"""
from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import time
from urllib.parse import urlparse
from urllib.request import urlopen

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "apps" / "gee_extractor"))


def start_services() -> dict:
    from rq import Worker
    from gee_extractor.core.config import settings
    from gee_extractor.core.queue import get_queue, get_redis_connection

    if settings.api_host not in {"127.0.0.1", "localhost", "::1"}:
        raise RuntimeError("The app launcher requires a local API_HOST (127.0.0.1).")
    host = "[::1]" if settings.api_host == "::1" else settings.api_host
    url = f"http://{host}:{settings.api_port}"
    logs = settings.artifact_root_path / "services"
    logs.mkdir(parents=True, exist_ok=True)
    children = []

    def spawn(name: str, command: list[str]) -> None:
        with (logs / f"{name}.log").open("ab") as log:
            options = {"start_new_session": True} if os.name != "nt" else {
                "creationflags": subprocess.CREATE_NEW_PROCESS_GROUP | subprocess.DETACHED_PROCESS
            }
            process = subprocess.Popen(command, cwd=REPO_ROOT, stdin=subprocess.DEVNULL,
                                       stdout=log, stderr=log, **options)
        children.append((name, process))

    def wait_for(check, name: str) -> None:
        deadline = time.monotonic() + 12
        while time.monotonic() < deadline:
            if check():
                return
            failed = [label for label, proc in children if proc.poll() is not None]
            if failed:
                raise RuntimeError(f"Service exited: {', '.join(failed)}. See logs in {logs}.")
            time.sleep(.25)
        raise RuntimeError(f"{name} did not become ready. See logs in {logs}.")

    connection = get_redis_connection()

    def redis_ready() -> bool:
        try:
            return bool(connection.ping())
        except Exception:
            return False

    if not redis_ready():
        address = urlparse(settings.redis_url)
        if address.hostname not in {"127.0.0.1", "localhost"} or address.password or address.scheme != "redis":
            raise RuntimeError("Configured Redis is unavailable. Start that Redis service before using the extractor.")
        redis_bin = shutil.which("redis-server")
        if not redis_bin:
            raise RuntimeError("Redis is unavailable: install redis-server once, then click Start GEE extractor again.")
        spawn("redis", [redis_bin, "--bind", "127.0.0.1", "--port", str(address.port or 6379),
                        "--save", "", "--appendonly", "no"])
        wait_for(redis_ready, "Redis")

    def api_ready() -> bool:
        try:
            with urlopen(url + "/api/health", timeout=1) as response:
                health = json.load(response)
            return health.get("name") == settings.app_name and health.get("redis_ok") is True
        except Exception:
            return False

    if not api_ready():
        spawn("api", [sys.executable, str(REPO_ROOT / "scripts" / "run_gee_extractor_api.py")])
        wait_for(api_ready, "GEE API")

    def worker_ready() -> bool:
        return any(worker.get_state() in {"idle", "busy", "started"} for worker in Worker.all(queue=get_queue()))

    if not worker_ready():
        spawn("worker", [sys.executable, str(REPO_ROOT / "scripts" / "run_gee_extractor_worker.py")])
        wait_for(worker_ready, "GEE worker")
    return {"status": "ready", "url": url, "message": "GEE extractor ready. Click the map to select an upstream catchment.",
            "log_directory": str(logs), "started_services": [name for name, _ in children]}


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--result", required=True, type=Path)
    args = parser.parse_args()
    try:
        result = start_services()
    except Exception as exc:
        result = {"status": "error", "message": str(exc)}
    args.result.parent.mkdir(parents=True, exist_ok=True)
    temporary = args.result.with_suffix(".tmp")
    temporary.write_text(json.dumps(result), encoding="utf-8")
    temporary.replace(args.result)
    if result["status"] == "error":
        sys.exit(1)


if __name__ == "__main__":
    main()

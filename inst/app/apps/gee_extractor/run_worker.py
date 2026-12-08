#!/usr/bin/env python3
from __future__ import annotations

from rq import Queue, SimpleWorker

from gee_extractor.core.config import settings
from gee_extractor.core.queue import get_redis_connection


def main() -> None:
    conn = get_redis_connection()
    queue = Queue(settings.queue_name, connection=conn)
    # Use SimpleWorker to avoid macOS fork-related crashes in local dev sessions.
    worker = SimpleWorker([queue], connection=conn)
    worker.work(with_scheduler=True)


if __name__ == "__main__":
    main()

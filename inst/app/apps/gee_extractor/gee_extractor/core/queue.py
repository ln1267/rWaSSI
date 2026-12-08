from __future__ import annotations

from redis import Redis
from rq import Queue

from gee_extractor.core.config import settings


_redis_conn: Redis | None = None


def get_redis_connection() -> Redis:
    global _redis_conn
    if _redis_conn is None:
        _redis_conn = Redis.from_url(settings.redis_url)
    return _redis_conn


def get_queue() -> Queue:
    return Queue(name=settings.queue_name, connection=get_redis_connection())

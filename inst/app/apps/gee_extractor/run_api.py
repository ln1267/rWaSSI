#!/usr/bin/env python3
from __future__ import annotations

import uvicorn

from gee_extractor.core.config import settings


def main() -> None:
    uvicorn.run(
        "gee_extractor.api:app",
        host=settings.api_host,
        port=settings.api_port,
        reload=False,
    )


if __name__ == "__main__":
    main()

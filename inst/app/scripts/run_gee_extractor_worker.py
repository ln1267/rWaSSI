#!/usr/bin/env python3
from __future__ import annotations

import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
APP_ROOT = REPO_ROOT / "apps" / "gee_extractor"
sys.path.insert(0, str(APP_ROOT))

from run_worker import main


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
from __future__ import annotations

import sys
from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[1]
APP_ROOT = REPO_ROOT / "apps" / "gee_extractor"
sys.path.insert(0, str(APP_ROOT))

from gee_extractor.core.config import settings


def _print(message: str) -> None:
    print(message, flush=True)


def _credential_path() -> Path:
    return Path.home() / ".config" / "earthengine" / "credentials"


def main() -> int:
    env_path = APP_ROOT / ".env"
    project = (settings.ee_project or "").strip()

    _print(f"Repo root: {REPO_ROOT}")
    _print(f"App env file: {env_path} ({'found' if env_path.exists() else 'missing'})")
    _print(f"EE_USE_SERVICE_ACCOUNT={settings.ee_use_service_account}")
    _print(f"EE_PROJECT={project or '<not set>'}")

    if settings.ee_use_service_account:
        key_file = Path((settings.ee_private_key_file or "")).expanduser()
        account = (settings.ee_service_account_email or "").strip()
        _print(f"EE_SERVICE_ACCOUNT_EMAIL={account or '<not set>'}")
        _print(f"EE_PRIVATE_KEY_FILE={key_file if str(key_file) else '<not set>'}")
        if not account or not str(key_file):
            _print("Service account mode is enabled but EE_SERVICE_ACCOUNT_EMAIL / EE_PRIVATE_KEY_FILE is incomplete.")
            return 1
        if not key_file.exists():
            _print(f"Service account key file is missing: {key_file}")
            return 1
    else:
        credentials_path = _credential_path()
        _print(f"Earth Engine user credentials: {credentials_path} ({'found' if credentials_path.exists() else 'missing'})")

    try:
        import ee
    except Exception as exc:
        _print(f"earthengine-api import failed: {exc}")
        _print("Activate the venv and install app dependencies first:")
        _print("  source .venv-gee/bin/activate")
        _print("  pip install -r apps/gee_extractor/requirements.txt")
        return 1

    try:
        if settings.ee_use_service_account:
            credentials = ee.ServiceAccountCredentials(
                settings.ee_service_account_email.strip(),
                settings.ee_private_key_file.strip(),
            )
            ee.Initialize(credentials, project=project or None)
        else:
            ee.Initialize(project=project or None)

        result = ee.Number(1).getInfo()
        _print(f"ee.Initialize() OK. Test request returned: {result}")
        return 0
    except Exception as exc:
        _print(f"ee.Initialize() failed: {exc}")
        _print("")
        _print("Recommended setup:")
        _print("  1. source .venv-gee/bin/activate")
        _print("  2. earthengine authenticate --auth_mode=localhost")
        _print("  3. earthengine set_project YOUR_PROJECT_ID")
        _print("  4. Set EE_PROJECT=YOUR_PROJECT_ID in apps/gee_extractor/.env")
        _print("  5. Re-run: python scripts/check_ee_initialize.py")
        _print("")
        _print("The selected project must already be enabled for Earth Engine.")
        return 1


if __name__ == "__main__":
    raise SystemExit(main())

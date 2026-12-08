from __future__ import annotations

from pathlib import Path

from pydantic import Field
from pydantic_settings import BaseSettings, SettingsConfigDict


APP_ROOT = Path(__file__).resolve().parents[2]


def _discover_repo_root(start: Path) -> Path:
    for candidate in [start] + list(start.parents):
        if (candidate / ".git").exists():
            return candidate
    return start


class Settings(BaseSettings):
    model_config = SettingsConfigDict(
        env_file=str(APP_ROOT / ".env"),
        env_file_encoding="utf-8",
        case_sensitive=False,
        extra="ignore",
    )

    app_name: str = "rWaSSI GEE Extractor"
    api_host: str = "127.0.0.1"
    api_port: int = 8008
    redis_url: str = "redis://127.0.0.1:6379/0"
    queue_name: str = "gee_extract"

    artifact_root: str = "runtime_outputs/gee_jobs"
    job_timeout_seconds: int = 7200
    task_result_ttl_seconds: int = 86400

    default_start_date: str = "2000-01-01"
    default_end_date: str = "2021-12-31"

    hydrobasins_template: str = "WWF/HydroSHEDS/v1/Basins/hybas_{level}"
    usa_boundary_collection_id: str = "USDOS/LSIB_SIMPLE/2017"
    usa_boundary_name_field: str = "country_na"
    usa_boundary_name_value: str = "United States"
    default_hydrobasins_level: int = Field(default=7, ge=1, le=12)
    default_grid_cell_size_m: int = Field(default=5000, ge=100, le=1000000)
    max_grid_cells: int = Field(default=5000, ge=1, le=100000)

    prism_collection_id: str = "OREGONSTATE/PRISM/ANd"
    daymet_collection_id: str = "NASA/ORNL/DAYMET_V4"
    gridmet_collection_id: str = "IDAHO_EPSCOR/GRIDMET"
    chirps_collection_id: str = "UCSB-CHG/CHIRPS/DAILY"
    era5_land_daily_collection_id: str = "ECMWF/ERA5_LAND/DAILY_AGGR"
    dem_image_id: str = "MERIT/DEM/v1_0_3"
    dem_band: str = "dem"

    # LAI defaults to MODIS; users can override with custom assets via API request.
    lai_collection_id: str = "MODIS/061/MCD15A3H"
    lai_band: str = "Lai"
    usa_lai_image_id: str = ""

    # Optional user assets (set by env or per-request overrides)
    soil_image_id: str = ""
    usa_soil_image_id: str = ""
    usa_nlcd_collection_id: str = "USGS/NLCD_RELEASES/2021_REL/NLCD"
    usa_nlcd_year: int = 2021
    impervious_image_id: str = "Tsinghua/FROM-GLC/GAIA/v10"

    default_scale_m: int = 1000
    ui_default_lat: float = 34.93
    ui_default_lon: float = -82.26
    ui_default_zoom: int = 7

    ee_use_service_account: bool = False
    ee_service_account_email: str = ""
    ee_private_key_file: str = ""
    ee_project: str = ""

    @property
    def repo_root(self) -> Path:
        here = Path(__file__).resolve()
        return _discover_repo_root(here)

    @property
    def artifact_root_path(self) -> Path:
        root = Path(self.artifact_root)
        if root.is_absolute():
            return root
        return self.repo_root / root


settings = Settings()

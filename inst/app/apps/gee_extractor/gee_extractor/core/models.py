from __future__ import annotations

from datetime import date, datetime, timezone
from typing import Literal
from uuid import uuid4

from pydantic import BaseModel, Field, field_validator, model_validator

from gee_extractor.core.config import settings


JobStatus = Literal["queued", "running", "postprocessing", "completed", "failed"]
SpatialUnit = Literal["hydrobasins", "grid"]


class DatasetOptions(BaseModel):
    prism: bool = True
    daymet: bool = True
    gridmet_eto: bool = True
    lai: bool = True
    soil: bool = True
    impervious: bool = True


class AssetOverrides(BaseModel):
    lai_collection_id: str = ""
    lai_band: str = ""
    soil_image_id: str = ""
    impervious_image_id: str = ""


class ExtractionRequest(BaseModel):
    output_format: Literal["tables", "spatial_rasters"] = "tables"
    latitude: float = Field(..., ge=-90.0, le=90.0)
    longitude: float = Field(..., ge=-180.0, le=180.0)
    start_date: date = Field(default_factory=lambda: date.fromisoformat(settings.default_start_date))
    end_date: date = Field(default_factory=lambda: date.fromisoformat(settings.default_end_date))
    spatial_unit: SpatialUnit = "hydrobasins"
    aggregate_by_landcover: bool = False
    hydrobasins_level: int = Field(default_factory=lambda: settings.default_hydrobasins_level, ge=1, le=12)
    grid_cell_size_m: int = Field(default_factory=lambda: settings.default_grid_cell_size_m, ge=100, le=1000000)
    scale_m: int = Field(default_factory=lambda: settings.default_scale_m, ge=10, le=100000)
    # Missing fields in legacy saved requests retain their original product.
    # The UI explicitly selects MODIS for new spatial jobs.
    land_cover_product: Literal["worldcover_3class", "modis_igbp"] = "worldcover_3class"
    land_cover_year: int | None = Field(default=None, ge=2001, le=2100)
    output_label: str = ""
    dry_run: bool = False
    dataset_options: DatasetOptions = Field(default_factory=DatasetOptions)
    assets: AssetOverrides = Field(default_factory=AssetOverrides)

    @field_validator("output_label")
    @classmethod
    def _normalize_label(cls, value: str) -> str:
        return value.strip()

    @model_validator(mode="after")
    def _validate_dates(self) -> "ExtractionRequest":
        if self.end_date < self.start_date:
            raise ValueError("end_date must be on or after start_date.")
        if self.output_format == "tables" and self.scale_m > self.grid_cell_size_m:
            raise ValueError("scale_m must be less than or equal to grid_cell_size_m.")
        if self.output_format == "spatial_rasters":
            if self.dry_run:
                raise ValueError("Spatial raster packages require live downloads; dry run is available for tables only.")
            if self.start_date.year < 2003 or self.start_date.isoformat()[5:] != "01-01" or self.end_date.isoformat()[5:] != "12-31":
                raise ValueError("Spatial raster packages require complete calendar years from 2003 onward.")
            if self.scale_m not in {500, 1000}:
                raise ValueError("Choose 500 or 1000 m for spatial raster packages.")
        return self


class JobState(BaseModel):
    job_id: str = Field(default_factory=lambda: uuid4().hex)
    status: JobStatus = "queued"
    message: str = "Queued"
    created_at: datetime = Field(default_factory=lambda: datetime.now(timezone.utc))
    updated_at: datetime = Field(default_factory=lambda: datetime.now(timezone.utc))
    started_at: datetime | None = None
    finished_at: datetime | None = None
    progress: float = 0.0
    warnings: list[str] = Field(default_factory=list)
    output_zip: str = ""
    output_dir: str = ""
    rq_job_id: str = ""


class JobSubmitResponse(BaseModel):
    job_id: str
    status_url: str
    logs_url: str
    download_url: str


class JobLogResponse(BaseModel):
    job_id: str
    logs: str

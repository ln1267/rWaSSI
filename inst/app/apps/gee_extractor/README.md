# rWaSSI Input Download Service (GEE Background Extractor)

Version **1.0.0**, included in the first rWaSSI release (10 October 2026).
The API reports this software version in its OpenAPI metadata. Input-bundle and
spatial-manifest schema versions remain `1.0`; these are separate from software versions.
See the repository [release notes](https://github.com/ln1267/rWaSSI/blob/main/NEWS.md) for scope and limitations.

This companion service is part of rWaSSI's spatial input workflow, developed
around the WaSSI model foundation. It acquires and prepares source data; it does
not implement new WaSSI process theory or perform the catchment simulation.
Its contribution is linking map selection, background jobs, source metadata and
previews to the local rWaSSI preparation interface.

The service supports:

- Point-click selection of upstream HydroBASINS catchments.
- Optional conversion of the upstream domain to a clipped regular grid.
- Spatial downloads of climate, LAI/QC, land cover, elevation and built-surface
  proxy data through Earth Engine, plus published SAC-SMA soil directly from CSIRO.
- Failed-job resume, local TIFF previews, and individual subcatchment/FROM-TO
  topology handoff to rWaSSI.
- Spatial packages for Shiny input preparation, or the separate table-extraction
  profile and its downloadable ZIP.

HydroBASINS, Earth Engine, the source datasets and the processing libraries retain
their own attribution. The rWaSSI contribution is their integration into a
reproducible input workflow, not authorship of these datasets or algorithms.

Outputs are stored under `runtime_outputs/gee_jobs/<job_id>/`.

Map clicks, upstream previews and new-job coordinates wrap longitude into
[-180, 180] when panning across repeated world copies. For example,
-243.061523 degrees is the same location as 116.938477 degrees east. This does
not change the analysis CRS or existing jobs.

## Structure

- `gee_extractor/api.py`: FastAPI service (`/api/jobs`, `/api/jobs/{id}`, logs, download)
- `gee_extractor/worker/tasks.py`: RQ worker entrypoint
- `gee_extractor/worker/pipeline.py`: HydroBASINS + GEE extraction
- `gee_extractor/worker/postprocess.py`: rWaSSI table preparation
- `gee_extractor/ui/`: map-based browser UI

## Prerequisites

1. Python 3.10+
2. Redis installed locally (the rWaSSI launcher starts it if needed)
3. Earth Engine credentials configured on this machine:
   - user auth: `earthengine authenticate`
   - or service account credentials via env vars

## Install

```bash
python -m venv .venv-gee
source .venv-gee/bin/activate
pip install -r apps/gee_extractor/requirements.txt
```

Optional env config:

```bash
cp apps/gee_extractor/env.example apps/gee_extractor/.env
# edit values as needed
```

Recommended Earth Engine setup:

```bash
source .venv-gee/bin/activate
earthengine authenticate --auth_mode=localhost
earthengine set_project YOUR_PROJECT_ID
```

Then set the project in `apps/gee_extractor/.env`:

```bash
EE_PROJECT=YOUR_PROJECT_ID
```

Verify initialization before starting the app:

```bash
python scripts/check_ee_initialize.py
```

## Run

From rWaSSI, choose **Inputs → Prepare rasters → Get source data → Start GEE extractor**.
It starts the local API, Redis and worker as needed and opens the map in a dialog.
The ready status checks the API, queue and worker; Earth Engine authentication is
checked when the map requests an upstream preview or a live job starts.
Startup logs are in `runtime_outputs/gee_jobs/services/`. Existing services are reused,
and running downloads continue after you close the dialog or rWaSSI.

Use `RWASSI_GEE_ROOT` in R if the installed app cannot locate the repository.
Use `RWASSI_GEE_PYTHON` to override its `.venv-gee` interpreter.
The default browser profile is **Spatial rasters for rWaSSI input preparation**.
It calls the source download/QC workflow under `workflows/global_inputs_2026-10-05`
and writes eight common-grid rasters plus `spatial/app_manifest.json` and checksums.
Choose complete calendar years from 2003 onward and a 500 or 1000 m scale.
In rWaSSI paste the completed Job ID, click **Import GEE job**, then **Process inputs**.
Import uses the individual upstream HydroBASINS polygons with their original
`WS_ID` values, so Process inputs creates one set of inputs per subcatchment.

### Routing topology

Load a job and use **Routing network → Download Routing.csv**. The table contains
`FROM,TO` links only between selected subcatchments, derived from the saved full
HydroBASINS `HYBAS_ID`, `WS_ID` and `NEXT_DOWN` attributes. The separate
`Routing_outlets.csv` preserves the outlet's original external downstream ID.
No fake `TO=0` link or channel/travel-time parameters are added. Single-catchment
jobs have a header-only internal-link table.

New spatial-job ZIPs include both files and their checksums. Existing jobs can
download them without changing the original ZIP or downloading sources again.
The API checks unique IDs, cycles, connectivity and the selected outlet.
**Import GEE job** also imports routing and selects its outlet station; a manual
routing upload overrides this network. **Save inputs**, **Download inputs ZIP**
and RDS bundles retain it. Ten-digit HydroBASINS IDs are not cast to 32-bit integers.
Only area-weighted accumulation is supported; topology is not calibrated flow routing.

The dissolved `source/boundary.geojson` remains the raster download/grid extent;
new manifests distinguish `boundary` (subcatchments) from `download_boundary`
(dissolved domain). Older completed jobs reuse `raw/Upstream_HydroBASINS.geojson`
on import without downloading again. When changing from merged to individual
catchments, select Replace for all existing input tables before processing.

The API handoff is `/api/jobs/{job_id}/spatial-manifest`; both apps must run on the
same computer. R requires `terra`, `sf`, `jsonlite` and `curl`, and `Rscript` must be on PATH.
Import checks the job state first: queued, running and postprocessing jobs must
finish before import; failed jobs report their error and direct you to the job log.

To resume a failed **spatial raster** job, open the extractor, paste its ID into
**Existing Job ID**, click **Load Job Status**, then **Resume failed job**.
The same job ID, saved request, dates and resolution are retained. Completed
source rasters and tiles are skipped; unfinished downloads and processing continue.
Logs are appended, not cleared. Transient HTTP and connection failures have at
most three transfer attempts; permanent errors still fail and require correction.
Do not use **Submit Job** to resume: it creates a new job without the old cache.
The equivalent API call is `POST /api/jobs/{job_id}/resume`. Queued, running and
completed jobs cannot be resumed. Import only after status is **completed**.

### Downloaded TIFF previews

Load an existing job, then use **Downloaded TIFF previews** below the map.
Choose a file and its month/band/soil parameter, then click **Preview TIFF**.
Click the plot to open it full size. **Refresh TIFF list** discovers files that
have finished downloading, including available files from running or failed
spatial jobs; unfinished `.part` files and internal download tiles are excluded.
Prepared app-grid rasters, prepared source-grid rasters and native downloads
are grouped separately. The preview uses local files only, never submits a new
GEE job, and needs the same `Rscript`, `terra`, `sf` and `jsonlite` dependencies
as spatial preparation. Table-only/dry-run jobs do not have TIFF previews.

Plots show catchment outlines, source labels, bands/dates, units and legends.
The preview also shows raster/plot CRS names, EPSG identifiers where available,
and actual coordinate units. Custom projections are labelled without inventing
an EPSG code; expand **Full raster and plot CRS definitions** for PROJ parameters
and WKT. The PNG footer carries its plot CRS. Native MODIS plots explicitly use
the sinusoidal sphere for boundary alignment while retaining the source TIFF's
CRS metadata separately. The Leaflet basemap is EPSG:3857 and GeoJSON is WGS 84;
the standalone TIFF plot is not reprojected to that map or overlaid on it.
WorldCover uses its source categories/colours; grouped class 2 is explicitly
labelled **Other vegetation and built-up**. Raw MODIS LAI is displayed with its
0.1 scale but **without QC filtering**; QC bands remain encoded flags. Prepared
monthly LAI is QC-accepted, and the companion support raster is a fraction.
Zero is retained as a valid value; missing/fill cells are pale grey, not zero.
Large images use a bounded regular nearest-cell display sample (not the model's
majority/average resampling). Native and prepared TIFFs remain unchanged.
An unreadable/all-missing band reports an error and keeps the last successful
plot. Previewing a TIFF does not establish complete or scientifically valid
model inputs. The endpoints are `GET /api/jobs/{id}/rasters` and
`GET /api/jobs/{id}/raster-preview?file=...&band=1`.

Spatial sources are CHIRPS (ERA5-Land outside CHIRPS latitude coverage), ERA5-Land
temperature, MODIS LAI/QC, selected land cover, GHSL 2020 built-surface proxy and MERIT
DEM. Published conceptual SAC-SMA soil is downloaded directly from CSIRO, not GEE.
Display grids use land-cover mode, soil/DEM/imperviousness average, and
climate/LAI/support bilinear. MODIS input preparation uses native IGBP classes,
native monthly LAI/support and native built-surface proxy instead of the display
copies. Native data and missing retrievals are retained.
Static products are historical proxies; output resolution does not increase
source detail. No discharge calibration is transferred to a new map selection.
The upstream domain uses the containing HydroBASINS basin's outlet, not exact
delineation at the clicked point. MERIT coverage limits this profile to 60S–84N.

### MODIS IGBP land cover

#### Optional seasonal LAI filling in rWaSSI

After **Import GEE job**, open **3. Land cover and LAI** and enable
**Fill missing LAI using same-class seasonal means**. Set the donor-year range
(populated from this job's available years), select **Replace** for LAI if an
older table is loaded, then click **Process inputs**. Filling is off by default
and resets off when importing another job: donor rules are not transferred
silently between catchments.

Only missing values are filled, using the unweighted mean of at least two
original estimates from the same catchment, class and calendar month. Partial
estimates with positive retrieval support are eligible. Low-support donors are
flagged at 10% (an audit choice, not a universal acceptance threshold). Existing
values, raw rasters and retrieval coverage are unchanged. If fewer than two
eligible donors exist, the gap remains missing and still blocks simulation.

Input CSV exports include `LAI_original`, `LAI_gap_fills`, `LAI_gap_donors` and
original `LAI_coverage`; the RDS bundle records the full method and donor audit.

#### Source classes and spatial support

New spatial jobs in the UI default to `MODIS/061/MCD12Q1`, `LC_Type1`, with a
fixed reference year (start year if blank). Select an available year explicitly
if the requested year is unavailable; no nearest-year substitution is made.
All represented IGBP codes remain separate, including urban, wetland, barren,
water and forest subtypes. `source/land_cover.json` records the full legend,
year, column names and assumptions. Raw `LC_Type1`, `QC` and `LW` are retained.
Fill 255 and unclassified land/water QC 1/3 stay missing; QC zero is valid.

The native categorical map supplies fractions and class-area LAI weights.
The separate 500/1000 m LAEA map is for display; mode can remove minority classes.
`Cellinfo`, `Impinfo` and `LAI` use matching `IGBP_<code>_<name>` columns.
Snow/ice, barren and water have explicitly documented structural LAI zero;
urban does not. Missing positive-area LAI is never automatically filled.
IGBP labels alone do not select or validate class-dependent ET/carbon parameters.
NASA notes forest-subtype confusion in Australia and cautions against treating
annual classification differences as observed land-cover change.

Legacy requests without the new product field still use WorldCover's original
three groups, so resuming a job never changes its scientific settings. Direct
API clients must explicitly send `land_cover_product: "modis_igbp"` to opt in.
The UI also retains that legacy option. Source documentation:
[GEE catalogue](https://developers.google.com/earth-engine/datasets/catalog/MODIS_061_MCD12Q1),
[NASA user guide](https://lpdaac.usgs.gov/documents/1409/MCD12_User_Guide_V61.pdf).

**Existing table extraction** keeps the previous pipeline, optional grid mode,
dataset controls, overrides and synthetic dry runs described below.

Alternatively, start the services manually:

Start API server:

```bash
python scripts/run_gee_extractor_api.py
```

Start worker in another terminal:

```bash
python scripts/run_gee_extractor_worker.py
```

Open UI:

- <http://127.0.0.1:8008/>

## API quick use

Submit:

```bash
curl -s -X POST http://127.0.0.1:8008/api/jobs \
  -H 'content-type: application/json' \
  -d '{
    "latitude": 34.93,
    "longitude": -82.26,
    "start_date": "2000-01-01",
    "end_date": "2021-12-31",
    "spatial_unit": "grid",
    "hydrobasins_level": 7,
    "grid_cell_size_m": 5000,
    "scale_m": 1000,
    "dry_run": true
  }'
```

Status:

```bash
curl -s http://127.0.0.1:8008/api/jobs/<job_id>
```

Download:

```bash
curl -L http://127.0.0.1:8008/api/jobs/<job_id>/download -o gee_extract.zip
```

## Notes

- If `dry_run=true`, the worker writes synthetic data for pipeline validation.
- `spatial_unit="hydrobasins"` extracts by upstream HydroBASINS polygons.
- `spatial_unit="grid"` uses the upstream HydroBASINS domain, then builds a clipped fishnet with `grid_cell_size_m`.
- Time-series datasets (`PRISM`, `Daymet`, `GRIDMET ET0`, `LAI`) are extracted year by year and merged back into the canonical raw CSV filenames. Yearly chunk files are kept under `raw/yearly/`.
- Grid jobs also write `.tif` files under `raw/tif/` inside the ZIP bundle. In live mode these are GeoTIFF summaries by grid cell; in dry-run mode they are placeholder TIFFs for pipeline testing.
- Every job writes `raw/Upstream_HydroBASINS.geojson`, and the API exposes it at `/api/jobs/{job_id}/download/upstream-geojson`.
- The extractor reads `apps/gee_extractor/.env` directly, even when launched from the repo root.
- `EE_PROJECT` should match the Earth Engine-enabled Google Cloud project you selected with `earthengine set_project`.
- Default asset routing is spatially aware:
  - USA points use `USA_SOIL_IMAGE_ID` and `USA_LAI_IMAGE_ID`
  - USA points also use `USA_NLCD_COLLECTION_ID` for impervious and auxiliary land-cover export
  - non-USA points use `SOIL_IMAGE_ID`, `LAI_COLLECTION_ID`, and global impervious
- Default climate routing is spatially aware:
  - USA points use PRISM / Daymet / GRIDMET
  - non-USA points use merged CHIRPS precipitation + ERA5-Land temperature for climate
- Mean elevation in `Cellinfo.csv` is computed from `DEM_IMAGE_ID` / `DEM_BAND` (default `MERIT/DEM/v1_0_3:dem`).
- Default impervious extraction uses `IMPERVIOUS_IMAGE_ID=Tsinghua/FROM-GLC/GAIA/v10`, converted to a built-up fraction mask (`change_year_index > 0`).
- USA jobs also export `raw/Landcover_NLCD_2021_mode.csv` as an auxiliary dominant NLCD land-cover table by extraction zone.
- If `aggregate_by_landcover=true`, USA hydrobasin jobs also export `raw/landcover/*.csv` and copy them into `rwassi_inputs/landcover/` as per-catchment summaries by NLCD class.
- The USA LAI asset can be a stacked `IMAGE` with `LAI_YYYY_DDD` bands; non-USA LAI can remain an `IMAGE_COLLECTION` such as MODIS.
- Soil and impervious extraction can still be overridden per job via `assets`.
- Extracted files include both raw exports and postprocessed `rwassi_inputs` tables.

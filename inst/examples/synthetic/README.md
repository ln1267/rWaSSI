# rWaSSI Synthetic Test Dataset

This dataset is generated for end-to-end testing of the rWaSSI workflow.

## Folder structure

- `raw_inputs/`: files for **Input preparation** tab
  - `watersheds.gml`
  - `dem.tif`
  - `landcover.tif`
  - `temperature_monthly_2000_2001.tif`
  - `precipitation_monthly_2000_2001.tif`
  - `lai_monthly_2000_2001.tif`
  - `soil_parameters_11band.tif`
  - `impervious_ratio.tif`
- `input_tables/`: files for **Upload input data** tab
  - `Cellinfo.csv`, `Climate.csv`, `LAI.csv`, `Soilinfo.csv`, `Impinfo.csv`, `PETinfo.csv`, `WaterUse.csv`
- `auxiliary/`: optional routing and evaluation files
  - `routing_FROM_TO.csv`
  - `validation_obs_Q_mm.csv`
  - `calibration_obs.csv`

## Suggested UI settings

- `yearStartClimate`: `2000`
- `yearStartLai`: `2000`
- Date range for simulation: within `2000-01` to `2001-12`

## Regenerate

Run from the source package checkout, choosing a new output directory:

```bash
Rscript --vanilla inst/app/scripts/generate_test_dataset.R /path/to/new-example
Rscript --vanilla inst/app/scripts/build_synthetic_bundle.R /path/to/new-example
```

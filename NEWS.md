# rWaSSI 1.0.3

The public Git history starts at 1.0.3. Notes for earlier releases are kept
below.

- SAC-SMA test fixtures now use synthetic forcing only. The engine is
  unchanged.

# rWaSSI 1.0.2

- Add public Shiny mode with session-specific files, downloads and a bundled
  example, and a hosted Shiny entry point (`deploy/` in the source repository).
- Public mode limits uploads to 30 MB, runs to 100 watersheds and Morris
  screening to 20 trajectories and 10 levels. Hosts can change these with
  `options(rwassi.public.limits = list(...))`.
- Public sessions never read uploaded RDS files and keep server paths out of
  exports, logs, messages and run records. Uncaught errors show Shiny's
  generic message; the host's log keeps the full text.
- Run records name the package version and, for GitHub installs, the exact
  commit. Snapshots archive and hash every app source file used by the run.
- The R and C SAC-SMA routines no longer produce NaN when both lower free
  stores are full and LZSK = LZPK = 0.
- Flow routing:
  - accumulated flow works for networks of any depth; it previously failed
    beyond 501 links;
  - routing tables may mark outlets with TO = 0, as in HydroBASINS;
  - a run stops with a clear message when the routing table lists an upstream
    WS_ID that is not in Cellinfo.
- Calibration keeps its fit and other outputs when the summary PDF cannot be
  drawn, and no longer fails without a screen device, such as under `Rscript`.
- A failed sensitivity run now says so instead of staying at "Running
  sensitivity ...".
- The Earth Engine extractor API no longer allows cross-origin requests and
  accepts only loopback host names and its configured host.

# rWaSSI 1.0.1

- Correct lower primary free-water overflow in the R SAC-SMA engine. Lower
  tension storage takes the overflow up to its capacity. Upper free storage
  receives only the remainder.
- Add a wet-soil water-balance regression using parameters within the
  calibration bounds.

# rWaSSI 1.0.0

- Licence changed from MIT to GNU GPL (>= 2), consistent with the bundled
  `hydromad` Sacramento C routines.
- The monthly SAC-SMA engine `sacSma()` is replaced by an independent
  implementation (`inst/app/R/sacsma_engine.R`) that no longer derives from the
  unlicensed sacsmaR package. It reproduces the previous engine's outputs
  (golden master in `inst/app/tests/fixtures/sacsma/`) and runs faster.
- Ecosystem-services imports reject non-numeric, negative or non-finite yield
  and baseflow, and baseflow above total yield (tolerance 1e-8 mm/month).
- Reference-run comparisons report whether code, step mode, PET, soil
  parameters, initialization, domain, land cover, LAI and imperviousness
  match, differ or are unknown. Completed runs record the software version,
  a code identity (MD5 of the app sources), the initialization and the ET
  coefficients in their run settings.
- DESCRIPTION pins `hydromad` to commit `e2b5466` (`Remotes`).

## First release on 10 October 2026

First release of rWaSSI as a reproducible catchment-modelling and analysis
platform built on established WaSSI theory. The contribution includes the local
application, input-preparation and analysis workflows developed around the core
model, rather than only its translation into R.

Core process relationships remain attributed to WaSSI. rWaSSI's contributions
are the software implementation and integrated research workflows listed below;
the underlying datasets, calibration/sensitivity methods and libraries retain
their own attribution.

- R/Shiny model input preparation, simulation, scenario comparison and exports.
- GEE background download app with upstream HydroBASINS selection, failed-job
  resume, local TIFF previews and source/CRS metadata.
- 500 m / 1 km spatial preparation, source-labelled MODIS IGBP classes,
  QC-accepted monthly LAI, coverage reporting and optional audited seasonal filling.
- Individual subcatchment import, FROM/TO topology, outlet selection and routing
  retained in input bundles and exports, including large HydroBASINS identifiers.
- Ecosystem-services indicators with single-catchment/upstream selection,
  routing upload, selection overview map and explicitly labelled annual scope.

## Scientific and operational limits

- Clicks select the containing HydroBASINS basin's upstream outlet domain, not
  exact catchment delineation at the clicked pixel.
- Finer output grids do not increase native source information. Static land-cover
  and built-surface products are proxies outside their reference years.
- New downloads use published conceptual soil parameters, not transferred
  discharge calibrations. Routing uses area-weighted accumulation, not calibrated
  travel-time routing.
- Missing LAI remains missing unless seasonal filling is explicitly selected;
  donor information and filled values are retained for audit.
- Water-yield and baseflow indicators alone do not establish water supplied to
  beneficiaries or observed groundwater recharge. Catchment-specific validation
  remains necessary.
- Python dependencies, Redis and Earth Engine authentication must be configured
  locally. Credentials and downloaded datasets are not distributed with source.

Software version `1.0.0` does not change the existing `1.0` input-bundle or
spatial-manifest schemas. Historical output archives retain their original versions.

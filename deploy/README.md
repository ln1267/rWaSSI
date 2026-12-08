# Public Shiny deployment

Version 1.0.3 provides a public entry point for the installed rWaSSI package.
It enables the six-watershed example, browser CSV and spatial uploads,
simulation and session-specific downloads. Public mode disables the
server file browser, local saves, Earth Engine and RDS uploads. The
desktop app opens in local mode by default.

## Preview

Install the package from this checkout using the instructions in the package
README. From the checkout root in R, run:

```r
shiny::runApp("deploy/public")
```

Under **Inputs → Upload tables**, load the six-watershed example. Under
**Simulation**, run the baseline and export the results.

## Prepare the host

Push the clean release commit to the intended GitHub repository. From the
release checkout, generate the manifest against that remote commit:

```sh
Rscript --vanilla deploy/write_manifest.R OWNER/REPO "$(git rev-parse HEAD)"
```

The script installs the specified rWaSSI revision into a temporary R library,
checks the pinned hydromad revision and writes `deploy/public/manifest.json`.
It requires `remotes`, `rsconnect`, GitHub and package-repository access.
For Git-backed publishing, commit the generated manifest and select
`deploy/public/app.R` as the primary file.

For shinyapps.io, run this from the release checkout with a configured
rsconnect account. Use an unused app name for the staging deployment.

```r
rsconnect::deployApp(
  appDir = "deploy/public",
  manifestPath = normalizePath("deploy/public/manifest.json", mustWork = TRUE),
  appName = "rwassi-staging",
  server = "shinyapps.io"
)
```

Build and run the example on the staging host before sharing the link.
Verify two independent browser sessions can upload different files with
the same name and download their own results. Check the validation export
includes the HTML and its supporting assets. End one session and check the
other can still download its results. Repeat this check when upgrading
Shiny because public upload validation uses Shiny's session upload registry.

## Limit each visitor's work

An R process runs one computation at a time, so a long run in one session
pauses every other session in that process. Set the host to one connection
per worker process (shinyapps.io: **Max Connections** = 1 in Advanced
settings; Posit Connect: **Max connections per process** = 1), with enough
worker processes for your expected visitors.
Public mode also caps uploads, watershed counts and Morris screening size.
Change the caps in `app.R` before `shinyAppDir()` if needed:

```r
options(rwassi.public.limits = list(max_upload_mb = 30, max_watersheds = 100,
  max_morris_trajectories = 20, max_morris_levels = 10))
```

A private GitHub repository needs a `GITHUB_PAT` for `write_manifest.R`, and
the host needs access to the repository to install the package.

The public entry point uses the package's current interactive calibration
settings.
[Posit Connect Cloud deployment](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html) ·
[shinyapps.io deployment](https://docs.posit.co/shinyapps.io/guide/getting_started/)

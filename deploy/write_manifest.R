# Run from the package checkout after pushing the release commit to GitHub.
# Usage: Rscript --vanilla deploy/write_manifest.R OWNER/REPO FULL_COMMIT_SHA
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L || !grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", args[1]) ||
    !grepl("^[a-f0-9]{40}$", args[2])) {
  stop("Supply the GitHub repository and full SHA for the public release commit.")
}
options(repos = c(CRAN = "https://cloud.r-project.org"))
library_dir <- tempfile("rwassi-deploy-library-")
dir.create(library_dir)
.libPaths(c(library_dir, .libPaths()))
remotes::install_github(paste0(args[1], "@", args[2]), dependencies = NA, upgrade = "never", lib = library_dir, force = TRUE)
description <- packageDescription("rWaSSI", lib.loc = library_dir)
stopifnot(identical(description$RemoteSha, args[2]), identical(description$Version, "1.0.3"))
hydromad_sha <- "e2b5466ae0f970888d29c68d5e04e51559fbf62f"
if (!identical(packageDescription("hydromad", fields = "RemoteSha"), hydromad_sha)) {
  remotes::install_github(paste0("ln1267/hydromad@", hydromad_sha), upgrade = "never", lib = library_dir, force = TRUE)
}
stopifnot(identical(packageDescription("hydromad", fields = "RemoteSha"), hydromad_sha))
rsconnect::writeManifest(appDir = "deploy/public", appFiles = "app.R")

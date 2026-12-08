run_app <- function(work_dir = tempfile("rwassi_app_"), launch.browser = TRUE, ...) {
  app <- system.file("app", package = "rWaSSI", mustWork = TRUE)
  if (dir.exists(work_dir) && length(list.files(work_dir, all.files = TRUE, no.. = TRUE))) {
    stop("Choose an empty work_dir to preserve existing files and results.")
  }
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(app, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  if (!all(file.copy(files, work_dir, recursive = TRUE))) stop("Could not copy the app to work_dir.")
  shiny::runApp(normalizePath(work_dir), launch.browser = launch.browser, ...)
}

example_bundle <- function() {
  system.file("examples", "synthetic", "Inputs.rds", package = "rWaSSI", mustWork = TRUE)
}

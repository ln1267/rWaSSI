#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
repo_root <- if (length(args) > 0) args[[1]] else "."
repo_root <- normalizePath(repo_root, winslash = "/", mustWork = TRUE)

src_dir <- file.path(repo_root, "src")
if (!dir.exists(src_dir)) {
  stop("Could not find src directory at: ", src_dir)
}

r_bin <- file.path(R.home("bin"), "R")
dyn_ext <- .Platform$dynlib.ext

build_shared <- function(output_name, sources) {
  output_path <- file.path(src_dir, paste0(output_name, dyn_ext))
  source_paths <- file.path(src_dir, sources)
  cmd_args <- c("CMD", "SHLIB", "-o", output_path, source_paths)
  status <- system2(r_bin, args = cmd_args)
  if (!identical(status, 0L)) {
    stop("Failed to build ", output_name, dyn_ext, " (status=", status, ").")
  }
  message("Built: ", output_path)
}

build_shared("sacramento", c("sacramento.c", "fland1.c"))
build_shared("sacramento_state", c("sacramento_state.c", "fland1.c"))

message("Native SAC-SMA libraries are ready.")

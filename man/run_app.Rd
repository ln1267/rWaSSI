\name{run_app}
\alias{run_app}
\title{Launch the rWaSSI application}
\usage{run_app(work_dir = tempfile("rwassi_app_"), launch.browser = TRUE, ...)}
\arguments{
\item{work_dir}{Empty writable directory for app files and results. Default is temporary.}
\item{launch.browser}{Whether to open the browser.}
\item{...}{Additional arguments to shiny::runApp.}}
\description{Copies the installed application to a writable directory and launches Shiny.}
\value{The return value of shiny::runApp, invisibly.}

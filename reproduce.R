#!/usr/bin/env Rscript

if (!file.exists("results/run_metadata.csv") || !file.exists("analyze.R") || !file.exists("checks.R")) {
  stop("Run reproduce.R from the repository root.", call. = FALSE)
}
if (!requireNamespace("data.table", quietly = TRUE)) {
  stop("In R, run install.packages('data.table') first.", call. = FALSE)
}

archive_url <- "https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2024/anual/2_BDD_DATOS_ABIERTOS_ENEMDU_2024_CSV.zip"
filename <- "BDDenemdu_personas_2024_anual.csv"
csv <- file.path("data", filename)
metadata <- read.csv("results/run_metadata.csv", stringsAsFactors = FALSE)
expected_md5 <- metadata$value[metadata$item == "source_md5"]

check_csv <- function(path) {
  if (!identical(unname(tools::md5sum(path)), expected_md5)) {
    stop("The persons CSV differs from the 2024 reference. Check the source before rerunning.",
         call. = FALSE)
  }
}

download_survey <- function() {
  dir.create("data", showWarnings = FALSE)
  # Stage the download on the same drive so an interrupted run leaves no partial CSV in the cache.
  staging <- tempfile("inec-", tmpdir = "data")
  if (!dir.create(staging)) stop("Cannot write to data/.", call. = FALSE)
  on.exit(unlink(staging, recursive = TRUE))

  archive <- file.path(staging, "enemdu.zip")
  previous <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(previous), add = TRUE)
  message("Downloading the 2024 annual survey from INEC...")
  status <- download.file(archive_url, archive, mode = "wb", quiet = TRUE)
  if (status != 0L) stop("INEC download failed.", call. = FALSE)

  # The archive also includes housing records and data dictionaries.
  entries <- unzip(archive, list = TRUE)
  if (sum(entries$Name == filename) != 1L) {
    stop("Expected one copy of ", filename, " in the INEC archive.", call. = FALSE)
  }
  unzip(archive, files = filename, exdir = staging)
  extracted <- file.path(staging, filename)
  check_csv(extracted)
  if (file.exists(csv) || !file.rename(extracted, csv)) {
    stop("Could not save ", csv, ". Check the data/ directory.", call. = FALSE)
  }
}

if (file.exists(csv)) {
  check_csv(csv)
  message("Using the verified local copy of ", filename)
} else {
  download_survey()
}

# Run each script in a fresh R session, just as in the manual workflow.
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
run_script <- function(script, ...) {
  status <- system2(rscript, c("--vanilla", script, ...))
  if (status != 0L) stop(script, " failed.", call. = FALSE)
}
run_script("analyze.R", csv, "rerun")
run_script("checks.R", "rerun")

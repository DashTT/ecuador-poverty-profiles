#!/usr/bin/env Rscript
# Run from the repository root. No survey download is needed for the reference checks.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript checks.R [rerun directory]")

tables <- c(
  "population_flow", "data_quality", "pca_variance", "pca_loadings", "pca_top_loadings",
  "cluster_selection", "cluster_profiles", "cluster_feature_means", "cluster_centers", "run_metadata"
)
read_run <- function(path) {
  if (!dir.exists(path)) stop("Results directory not found: ", path)
  expected <- paste0(tables, ".csv")
  actual <- list.files(path, pattern = "[.]csv$")
  missing <- setdiff(expected, actual)
  extra <- setdiff(actual, expected)
  if (length(missing)) stop("Missing tables in ", path, ": ", paste(missing, collapse = ", "))
  if (length(extra)) stop("Unexpected tables in ", path, ": ", paste(extra, collapse = ", "))

  chart <- file.path(path, "analysis_overview.png")
  if (!isTRUE(file.size(chart) > 0)) stop("Missing or empty chart: ", chart)
  setNames(lapply(file.path(path, expected), read.csv), tables)
}

ref <- read_run("results")
flow <- with(ref$population_flow, setNames(count, stage))
meta <- with(ref$run_metadata, setNames(value, item))
poor_n <- flow[["classified_poor"]]
modeled_n <- flow[["modeled_person_records"]]
excluded <- flow[["excluded_top_mahalanobis_tail"]]
stopifnot(
  flow[["input_person_records"]] == 341394,
  poor_n == 57726,
  poor_n + flow[["classified_not_poor"]] + flow[["classification_missing"]] == flow[["input_person_records"]],
  excluded == 578,
  modeled_n == 57148,
  poor_n - excluded == modeled_n,
  as.integer(meta[["modeled_records"]]) == modeled_n,
  meta[["mahalanobis_percentile"]] == "99",
  nchar(meta[["source_md5"]]) == 32
)

feature_count <- nrow(ref$data_quality)
with(ref$data_quality, stopifnot(
  feature_count == 26,
  !anyDuplicated(feature),
  records == poor_n,
  blank_raw == confirmed_skip_to_zero + assumed_skip_to_zero + expected_but_blank,
  median_imputed == expected_but_blank + coded_nonresponse_999999 + other_documented_nonresponse,
  missing_after_preparation == 0
))

secondary <- subset(ref$data_quality, feature == "p51b")
with(secondary, stopifnot(
  nrow(secondary) == 1,
  confirmed_skip_to_zero == 20536,
  assumed_skip_to_zero == 35282,
  observed_zero == 0,
  median_imputed == 0,
  records - blank_raw == 1908
))

pcs <- as.integer(meta[["principal_components"]])
with(ref$pca_variance, stopifnot(
  pcs == 14,
  length(component) == feature_count,
  abs(sum(variance_pct) - 100) < 1e-8,
  round(sum(variance_pct[seq_len(pcs)]), 2) == 80.87,
  round(cumulative_variance_pct[pcs], 2) == 80.87
))
pc_names <- paste0("PC", seq_len(pcs))
stopifnot(
  nrow(ref$pca_loadings) == feature_count,
  identical(names(ref$pca_loadings), c("feature", "label", pc_names)),
  identical(ref$pca_top_loadings$component, rep(pc_names, each = 4))
)

chosen_k <- as.integer(meta[["chosen_k"]])
with(ref$cluster_selection, {
  between_ms <- between_cluster_ss / (k - 1)
  within_ms <- within_cluster_ss / (modeled_n - k)
  stopifnot(
    identical(k, 2:10),
    converged,
    min_cluster_size > 0,
    abs(calinski_harabasz - between_ms / within_ms) < 1e-6,
    k[which.max(calinski_harabasz)] == 2,
    meta[["best_calinski_harabasz_k"]] == "2",
    chosen_k == 4
  )
})

smallest_group <- with(ref$cluster_selection, min_cluster_size[k == chosen_k])
with(ref$cluster_profiles, stopifnot(
  identical(cluster, seq_len(chosen_k)),
  identical(cluster, ref$cluster_centers$cluster),
  identical(names(ref$cluster_centers), c("cluster", pc_names)),
  nrow(ref$cluster_feature_means) == chosen_k * feature_count,
  sum(person_records) == modeled_n,
  all(diff(person_records) <= 0),
  min(person_records) == smallest_group,
  abs(sample_pct - 100 * person_records / modeled_n) < 1e-8
))

# Cross-check the job counts against the independent question on hours.
hours <- subset(ref$cluster_feature_means, feature == "p51b")
with(ref$cluster_profiles, {
  n <- second_job_hours_reported_count
  total <- reported_second_job_hours_sum
  reported <- mean_reported_second_job_hours
  stopifnot(
    identical(hours$cluster, cluster),
    round(median_household_per_capita_income_usd[2:3], 2) == c(62.50, 62.29),
    job_count_responses == c(4694, 16023, 1312, 0),
    job_count_responses[2:3] == person_records[2:3],
    people_reporting_multiple_jobs == n,
    n == c(97, 271, 1312, 0),
    total == c(386, 1426, 15125, 0),
    round(100 * people_reporting_multiple_jobs[2:3] / job_count_responses[2:3], 2) == c(1.69, 100),
    is.na(reported) == (n == 0),
    abs(reported[n > 0] * n[n > 0] - total[n > 0]) < 1e-8,
    abs(hours$modeled_mean * person_records - total) < 1e-8,
    round(reported[2:3], 2) == c(5.26, 11.53)
  )
})
message("Reference checks passed for 10 aggregate tables and the chart file.")

# The metadata CSV stores numbers as text alongside filenames and versions.
# Compare the two continuous quantities at the same tolerance as the other tables.
compare_metadata <- function(expected, actual) {
  if (!identical(expected$item, actual$item)) stop("Metadata fields differ in run_metadata.csv")
  numeric_items <- c("variance_retained_pct", "mahalanobis_threshold")
  for (item in numeric_items) {
    rows <- expected$item == item
    if (sum(rows) != 1) stop("Expected one metadata entry for ", item)
    target <- as.numeric(expected$value[rows])
    value <- as.numeric(actual$value[rows])
    if (!is.finite(target) || !is.finite(value) || !isTRUE(all.equal(target, value, tolerance = 1e-8))) {
      stop("Rerun differs in run_metadata.csv for ", item)
    }
  }
  ignore <- c(numeric_items, "source_file", "R_version", "data_table_version")
  fixed <- !expected$item %in% ignore
  if (!identical(expected$value[fixed], actual$value[fixed])) stop("Rerun differs in run_metadata.csv")
}

if (length(args)) {
  if (normalizePath(args[1], mustWork = FALSE) == normalizePath("results")) {
    stop("Use a separate rerun directory.")
  }
  rerun <- read_run(args[1])
  compare_metadata(ref$run_metadata, rerun$run_metadata)
  for (name in setdiff(tables, "run_metadata")) {
    difference <- all.equal(ref[[name]], rerun[[name]], tolerance = 1e-8)
    if (!isTRUE(difference)) stop("Rerun differs in ", name, ".csv: ", difference[1])
  }
  message("All 10 rerun tables match the reference analysis.")
}

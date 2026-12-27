#!/usr/bin/env Rscript

# ENEMDU 2024 portfolio analysis based on coursework by Juan Andrade and
# David Escobar. Only aggregate results are written to disk.

if (!requireNamespace("data.table", quietly = TRUE)) {
  stop("Install the data.table package before running: install.packages('data.table')")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L || length(args) > 2L) {
  stop("Usage: Rscript analyze.R <ENEMDU persons CSV> [results directory]")
}

input_path <- args[1]
output_dir <- if (length(args) == 2L) args[2] else "rerun"
if (!file.exists(input_path)) stop("Input CSV does not exist: ", input_path)
if (dir.exists(output_dir) && dir.exists("results") &&
    normalizePath(output_dir) == normalizePath("results")) {
  stop("Keep results/ for comparison. Choose a separate output directory, e.g. rerun/.")
}

features <- c(
  p24 = "Hours worked last week",
  p29 = "Hours available for work per week",
  p33 = "Weeks spent searching for work",
  p39 = "Weeks without work",
  p45 = "Years worked",
  p47b = "People working at establishment",
  p51a = "Primary job hours",
  p51b = "Secondary job hours",
  p51c = "Other job hours",
  p56b = "People working at secondary job establishment",
  p63 = "Employer or self-employed income",
  p64b = "Value of goods withdrawn from business",
  p65 = "Business operating expenses",
  p66 = "Employee or domestic worker income",
  p67 = "Employee deductions",
  p68b = "Employee in-kind income",
  p69 = "Secondary employment income",
  p70b = "Secondary employment in-kind payments",
  p71b = "Capital transaction income",
  p72b = "Retirement or pension income",
  p73b = "Gifts or donations received",
  p74b = "Income received from abroad",
  p76 = "Human Development Bonus amount",
  p78 = "Disability Bonus amount",
  ingrl = "Labor income",
  ingpc = "Household per capita income"
)

# Each amount follows a yes/no question. For example, p72a asks about
# receiving a pension and p72b asks how much.
gates <- c(p64b = "p64a", p68b = "p68a", p70b = "p70a", p71b = "p71a",
           p72b = "p72a", p73b = "p73a", p74b = "p74a", p76 = "p75", p78 = "p77")

# Nonresponse codes from table 14 of the INEC guide and the SPSS value labels.
amount_fields <- c("p63", "p64b", "p65", "p66", "p67", "p68b", "p69", "p70b",
                   "p71b", "p72b", "p73b", "p74b", "p76", "p78", "ingrl")
hours_or_weeks <- c("p24", "p29", "p33", "p39", "p51a", "p51b", "p51c")

required_columns <- unique(c("pobreza", "epobreza", "condact", "id_persona", "id_hogar", "p50",
                             names(features), unname(gates)))

header <- names(data.table::fread(input_path, sep = ";", nrows = 0L))
if (anyDuplicated(header)) stop("Duplicate column names in the survey header.")
missing_columns <- setdiff(required_columns, header)
if (length(missing_columns) > 0L) {
  stop("Expected ENEMDU person columns are missing: ", paste(missing_columns, collapse = ", "))
}

raw <- data.table::fread(
  input_path, sep = ";", dec = ",", select = required_columns,
  colClasses = "character", na.strings = c("", "NA"), showProgress = FALSE
)
if (nrow(raw) == 0L) stop("Input dataset is empty.")
raw[, id_persona := trimws(id_persona)]
if (anyNA(raw$id_persona) || any(!nzchar(raw$id_persona)) ||
    data.table::uniqueN(raw$id_persona) != nrow(raw)) {
  stop("Expected a unique nonmissing person-record identifier for each row.")
}
for (field in c("pobreza", "epobreza")) {
  if (any(!raw[[field]] %in% c("0", "1", NA))) {
    stop("Unexpected poverty classification in ", field)
  }
}

# The original study used one annual cutoff. Here we use INEC's poverty flag.
poor <- raw[pobreza == "1"]
if (nrow(poor) <= length(features)) stop("Too few person records classified as poor for PCA.")
if (any(!poor$condact %in% as.character(0:9))) {
  stop("Unexpected or missing activity status in the analysis cohort.")
}
for (gate in gates) {
  if (any(!poor[[gate]] %in% c("1", "2", NA))) {
    stop("Unexpected questionnaire gate code in ", gate)
  }
}

prepare_feature <- function(column, survey) {
  text <- trimws(survey[[column]])
  blank <- text %in% c("", NA)
  values <- suppressWarnings(as.numeric(chartr(",", ".", text)))
  if (any(!blank & !is.finite(values))) {
    stop("Invalid numeric value in ", column)
  }

  missing_amount <- values %in% 999999
  if (any(missing_amount) && !column %in% amount_fields) {
    stop("Unexpected 999999 code in ", column)
  }
  missing_time <- (column %in% hours_or_weeks & values %in% 999) |
                  (column == "p45" & values %in% 99)

  # ingrl = -1 flags a loss of unknown size. Keep it out of income medians.
  loss_code <- column == "ingrl" & values %in% -1
  if (any(values < 0 & !loss_code, na.rm = TRUE)) {
    stop("Unrecognized negative amount in ", column)
  }

  confirmed_skip <- expected_blank <- rep(FALSE, length(values))
  if (column %in% names(gates)) {
    answer <- survey[[gates[[column]]]]
    confirmed_skip <- blank & answer %in% "2"
    expected_blank <- blank & answer %in% "1"
  } else if (column == "p51b") {
    # Unlike the yes/no screens, p50 codes one job as 1 and multiple jobs as 2.
    jobs <- survey$p50
    if (any(!jobs %in% c("1", "2", NA))) stop("Unexpected job count code in p50")
    if (any(!blank & !jobs %in% "2")) stop("Second-job hours without multiple jobs in p50")
    if (any(jobs %in% "2" & (blank | missing_time))) {
      stop("Multiple jobs in p50 require reported hours in p51b for this survey release")
    }
    if (any(is.na(jobs) & (!is.na(survey$p51a) | survey$condact %in% as.character(1:6)))) {
      stop("Missing job count in p50 for a record with employment information")
    }
    confirmed_skip <- blank & jobs %in% "1"
  } else if (column == "ingpc") {
    expected_blank <- blank
  } else if (column == "ingrl") {
    expected_blank <- blank & survey$condact %in% c("1", "2", "3", "4", "6")
  }

  # Count assumed skips separately so we can see how many zeros depend on this choice.
  assumed_skip <- blank & !confirmed_skip & !expected_blank
  fill_median <- expected_blank | missing_amount | missing_time
  observed <- values
  observed[missing_amount | missing_time | loss_code] <- NA_real_
  median_replacement <- median(observed, na.rm = TRUE)
  if (is.na(median_replacement)) stop("No valid numeric observations in ", column)

  modeled <- observed
  modeled[confirmed_skip | assumed_skip | loss_code] <- 0
  modeled[fill_median] <- median_replacement
  if (any(!is.finite(modeled))) stop("Non-finite value after preparing ", column)

  quality <- data.frame(
    feature = column,
    label = features[[column]],
    records = length(modeled),
    blank_raw = sum(blank),
    observed_zero = sum(observed == 0, na.rm = TRUE),
    coded_nonresponse_999999 = sum(missing_amount),
    other_documented_nonresponse = sum(missing_time),
    labor_income_loss_code = sum(loss_code),
    confirmed_skip_to_zero = sum(confirmed_skip),
    assumed_skip_to_zero = sum(assumed_skip),
    expected_but_blank = sum(expected_blank),
    median_imputed = sum(fill_median),
    median_replacement = median_replacement,
    missing_after_preparation = sum(is.na(modeled))
  )
  stopifnot(
    sum(blank) == sum(confirmed_skip) + sum(assumed_skip) + sum(expected_blank),
    sum(is.na(observed)) == sum(confirmed_skip | assumed_skip | loss_code | fill_median)
  )
  list(modeled = modeled, observed = observed, loss_code = loss_code, quality = quality)
}

prepared <- lapply(names(features), prepare_feature, survey = poor)
names(prepared) <- names(features)
quality <- data.table::rbindlist(lapply(prepared, function(x) x$quality))
matrix_full <- do.call(cbind, lapply(prepared, function(x) x$modeled))
constant <- apply(matrix_full, 2, sd) == 0
if (any(constant)) {
  stop("Zero variance in ", paste(names(features)[constant], collapse = ", "))
}

# We trimmed the upper 1% in class. Some of these unusual combinations may be real.
trim_percentile <- 99
covariance <- cov(matrix_full)
if (qr(covariance)$rank != ncol(matrix_full)) stop("Feature covariance is rank deficient.")
distances <- mahalanobis(matrix_full, colMeans(matrix_full), covariance)
trim_threshold <- quantile(distances, trim_percentile / 100, names = FALSE)
keep <- distances <= trim_threshold
matrix_model <- matrix_full[keep, , drop = FALSE]
model_count <- nrow(matrix_model)
if (model_count <= ncol(matrix_model)) stop("Too few records after trimming.")

# Hours, weeks and dollars are on different scales.
component_count <- 14L
pca <- prcomp(matrix_model, center = TRUE, scale. = TRUE)
variance_share <- pca$sdev^2 / sum(pca$sdev^2)
variance_table <- data.frame(
  component = colnames(pca$rotation),
  eigenvalue = pca$sdev^2,
  variance_pct = 100 * variance_share,
  cumulative_variance_pct = 100 * cumsum(variance_share)
)

retained_pct <- variance_table$cumulative_variance_pct[component_count]

# PCA signs can flip across runs. Make the strongest loading positive
# so the direction of each component is consistent in the tables.
loadings <- pca$rotation[, seq_len(component_count), drop = FALSE]
scores <- pca$x[, seq_len(component_count), drop = FALSE]
top_loadings <- vector("list", component_count)
for (i in seq_len(component_count)) {
  largest <- order(abs(loadings[, i]), decreasing = TRUE)[1:4]
  if (loadings[largest[1], i] < 0) {
    loadings[, i] <- -loadings[, i]
    scores[, i] <- -scores[, i]
  }
  feature <- rownames(loadings)[largest]
  top_loadings[[i]] <- data.frame(
    component = colnames(loadings)[i],
    rank = seq_along(largest),
    feature = feature,
    label = features[feature],
    loading = loadings[largest, i]
  )
}
top_loadings <- data.table::rbindlist(top_loadings)
all_loadings <- data.frame(feature = rownames(loadings), label = features, loadings)

# Calinski-Harabasz peaks at k = 2 in this sample. We kept four groups
# from the original study to examine second jobs and long job searches separately.
k_values <- 2:10
chosen_k <- 4L
seed <- 123L
max_iterations <- 300L
algorithm <- "Lloyd"
diagnostics <- vector("list", length(k_values))
set.seed(seed)
for (i in seq_along(k_values)) {
  k <- k_values[i]
  fit <- kmeans(scores, centers = k, nstart = 25, iter.max = max_iterations, algorithm = algorithm)
  converged <- fit$iter <= max_iterations && all(fit$size > 0) &&
    (is.null(fit$ifault) || fit$ifault == 0)
  if (!converged) stop("K-means did not converge at k = ", k)

  between_ms <- fit$betweenss / (k - 1)
  within_ms <- fit$tot.withinss / (model_count - k)
  diagnostics[[i]] <- data.frame(
    k = k,
    within_cluster_ss = fit$tot.withinss,
    between_cluster_ss = fit$betweenss,
    calinski_harabasz = between_ms / within_ms,
    iterations = fit$iter,
    converged = converged,
    min_cluster_size = min(fit$size)
  )
  if (k == chosen_k) selected <- fit
}
selection <- data.table::rbindlist(diagnostics)
best_k <- selection$k[which.max(selection$calinski_harabasz)]

# C1 is the largest group. The numbers say nothing about poverty severity.
size_order <- order(selected$size, decreasing = TRUE)
cluster <- match(selected$cluster, size_order)
cluster_centers <- data.frame(cluster = seq_len(chosen_k), selected$centers[size_order, ])

# Use the survey responses for income medians and reported hours.
# The model still uses the prepared features, including zeros for skipped questions.
people <- data.table::data.table(
  cluster = cluster,
  employed = poor$condact[keep] %in% as.character(1:6),
  extreme_poverty = poor$epobreza[keep] == "1",
  labor_income = prepared$ingrl$observed[keep],
  loss = prepared$ingrl$loss_code[keep],
  per_capita = prepared$ingpc$observed[keep],
  jobs = poor$p50[keep],
  second_job_hours = prepared$p51b$observed[keep]
)
profiles <- people[, .(
  person_records = .N,
  sample_pct = 100 * .N / model_count,
  employed_pct = 100 * mean(employed),
  extreme_poverty_pct = 100 * mean(extreme_poverty, na.rm = TRUE),
  labor_income_reported_count = sum(!is.na(labor_income)),
  labor_loss_code_count = sum(loss),
  median_reported_labor_income_usd = median(labor_income, na.rm = TRUE),
  median_household_per_capita_income_usd = median(per_capita, na.rm = TRUE),
  job_count_responses = sum(!is.na(jobs)),
  people_reporting_multiple_jobs = sum(jobs %in% "2"),
  second_job_hours_reported_count = sum(!is.na(second_job_hours)),
  reported_second_job_hours_sum = sum(second_job_hours, na.rm = TRUE),
  mean_reported_second_job_hours = if (all(is.na(second_job_hours))) NA_real_ else
    mean(second_job_hours, na.rm = TRUE)
), keyby = cluster]

feature_means <- data.table::rbindlist(lapply(seq_len(chosen_k), function(group) {
  group_means <- colMeans(matrix_model[cluster == group, , drop = FALSE])
  data.frame(
    cluster = group,
    feature = names(group_means),
    label = features[names(group_means)],
    modeled_mean = group_means,
    standardized_mean = (group_means - pca$center) / pca$scale
  )
}))

counts <- c(
  input_person_records = nrow(raw),
  classified_not_poor = sum(raw$pobreza == "0", na.rm = TRUE),
  classified_poor = nrow(poor),
  classification_missing = sum(is.na(raw$pobreza)),
  input_distinct_household_ids = data.table::uniqueN(raw$id_hogar, na.rm = TRUE),
  poor_distinct_household_ids = data.table::uniqueN(poor$id_hogar, na.rm = TRUE),
  excluded_top_mahalanobis_tail = sum(!keep),
  modeled_person_records = model_count
)
stopifnot(
  sum(profiles$person_records) == model_count,
  abs(sum(profiles$sample_pct) - 100) < 1e-9,
  sum(!keep) + model_count == nrow(poor),
  counts["classified_not_poor"] + nrow(poor) + counts["classification_missing"] == nrow(raw),
  nrow(top_loadings) == 4 * component_count,
  ncol(scores) == component_count
)

metadata <- c(
  analysis_version = "1.0",
  source_file = basename(input_path),
  source_md5 = unname(tools::md5sum(input_path)),
  R_version = R.version$version.string,
  data_table_version = as.character(packageVersion("data.table")),
  seed = seed,
  kmeans_algorithm = algorithm,
  principal_components = component_count,
  variance_retained_pct = retained_pct,
  chosen_k = chosen_k,
  best_calinski_harabasz_k = best_k,
  mahalanobis_percentile = trim_percentile,
  mahalanobis_threshold = trim_threshold,
  modeled_records = model_count
)
tables <- list(
  population_flow = data.frame(stage = names(counts), count = counts),
  data_quality = quality,
  pca_variance = variance_table,
  pca_loadings = all_loadings,
  pca_top_loadings = top_loadings,
  cluster_selection = selection,
  cluster_profiles = profiles,
  cluster_feature_means = feature_means,
  cluster_centers = cluster_centers,
  run_metadata = data.frame(item = names(metadata), value = metadata)
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
for (name in names(tables)) {
  data.table::fwrite(tables[[name]], file.path(output_dir, paste0(name, ".csv")))
}

chart <- file.path(output_dir, "analysis_overview.png")
png(chart, width = 1680, height = 1120, res = 144,
    type = if (capabilities("cairo")) "cairo" else getOption("bitmapType", "windows"))
ink <- "#162F43"
teal <- "#006F71"
rust <- "#AE4A1D"
muted <- "#435E70"
layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE), heights = c(1.24, 1))
par(mar = rep(0, 4), xaxs = "i", yaxs = "i", las = 1, fg = ink, col.axis = muted)
plot.new()
plot.window(xlim = c(0, 1680), ylim = c(0, 620))

label <- function(x, y, caption, size = 1, color = ink, weight = 1) {
  text(x, y, caption, adj = c(0, 0.5), cex = size, col = color, font = weight)
}
label(64, 556, "Poverty profiles in Ecuador", 1.85, ink, 2)
label(1305, 556, "INEC  /  ENEMDU 2024", 1.05, teal, 2)
subtitle <- sprintf(
  "Unweighted descriptive sample after trimming  /  %s person records classified by INEC as living in income poverty",
  format(model_count, big.mark = ",")
)
label(64, 497, subtitle, 1.06, muted)
label(c(64, 175, 467, 890, 1335), 414,
      c("Group", "Records (share)", "Median household income",
        "Reported multiple jobs", "Second job"), 1.05, ink, 2)
label(c(467, 890, 1335), 375,
      c("USD per person", "Among those reporting job count", "Mean weekly hours"), 0.93, muted)

row_y <- seq(307, 79, length.out = nrow(profiles))
records <- format(profiles$person_records, big.mark = ",", trim = TRUE)
segments(64, row_y + 38, 1616, row_y + 38, col = "#D6E1E8", lwd = 1.5)
label(64, row_y, paste0("C", profiles$cluster), 1.12, ink, 2)
label(175, row_y, sprintf("%s  (%.2f%%)", records, profiles$sample_pct), 1.04)

income <- profiles$median_household_per_capita_income_usd
rect(467, row_y - 12, 725, row_y + 12, col = "#EBF1F4", border = NA)
rect(467, row_y - 12, 467 + 258 * income / max(income), row_y + 12, col = teal, border = NA)
label(746, row_y, sprintf("$%.2f", income), 1.08, teal, 2)

responses <- profiles$job_count_responses
multiple <- profiles$people_reporting_multiple_jobs
job_share <- sprintf("%s / %s  (%.2f%%)", format(multiple, big.mark = ",", trim = TRUE),
                     format(responses, big.mark = ",", trim = TRUE), 100 * multiple / responses)
label(890, row_y, ifelse(responses == 0, "N/A", job_share), 1.04)
label(1335, row_y, ifelse(is.na(profiles$mean_reported_second_job_hours), "N/A",
                          sprintf("%.2f", profiles$mean_reported_second_job_hours)), 1.08, rust, 2)

par(mar = c(3.6, 4.6, 4.4, 2.6), mgp = c(2, 0.65, 0), tcl = 0, cex.axis = 0.92)
diagnostic <- function(x, y, chosen, title, subtitle, x_ticks, y_ticks, limits) {
  plot(x, y, type = "n", xlim = range(x) + c(-0.3, 0.3), ylim = limits, axes = FALSE, ann = FALSE)
  abline(h = y_ticks, col = "#D6E1E8")
  axis(2, at = y_ticks, lwd = 0, labels = format(y_ticks, big.mark = ",", trim = TRUE))
  axis(1, at = x_ticks, lwd = 0)
  lines(x, y, type = "o", pch = 16, lwd = 3, col = teal, cex = 0.76)
  points(chosen, y[x == chosen], pch = 21, bg = rust, col = "white", cex = 1.8, lwd = 2)
  mtext(title, 3, 2.5, adj = 0, font = 2, cex = 1.17, col = ink)
  mtext(subtitle, 3, 0.9, adj = 0, cex = 0.95, col = rust)
}
diagnostic(
  seq_along(variance_share), variance_table$cumulative_variance_pct, component_count,
  title = "Cumulative variance explained (%)",
  subtitle = sprintf("%d components retain %.2f%%", component_count, retained_pct),
  x_ticks = c(1, 5, 10, component_count, 20, length(features)),
  y_ticks = seq(0, 100, 25),
  limits = c(0, 103)
)
score_ticks <- pretty(selection$calinski_harabasz, 4)
diagnostic(
  selection$k, selection$calinski_harabasz, chosen_k,
  title = "Calinski-Harabasz score by cluster count",
  subtitle = sprintf("Highest at k = %d    /    Coursework uses k = %d", best_k, chosen_k),
  x_ticks = selection$k,
  y_ticks = score_ticks,
  limits = extendrange(score_ticks, f = 0.03)
)
invisible(dev.off())

cat(nrow(raw), "records read,", nrow(poor), "in income poverty,", model_count, "after trimming.\n")
cat(sprintf("%d principal components explain %.2f%% of the variance.\n", component_count, retained_pct))
cat(sprintf("Calinski-Harabasz peaks at k = %d. Profiles use k = %d.\n", best_k, chosen_k))
print(profiles)
cat("Aggregate results written to", normalizePath(output_dir), "\n")

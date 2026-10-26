# # Shared checks for the analysis inputs
# These helpers check identifiers, coverage, numerical values and source records
# before summaries are calculated. Missing observations can change a scientific
# denominator, so a malformed required input stops with a named error.
#
# ## Inputs, outputs and use
# The inputs are data frames, declared source settings or candidate file paths.
# Most check_* helpers return the checked input invisibly without changing it.
# The covariance and country-mapping helpers return review tables. record_input()
# writes a checksum record. Source this file before R/additional_analyses.R.

# Input checks shared by the import, analysis, and supplementary analyses.
# These functions use base R so they can be tested without loading the pipeline.

# ### Covariance checks before interpreting longitudinal intervals
# Added flags for an AR1 estimate within 1e-6 of its boundary, correlation of at
# least 0.99, and remaining normalized lag-one correlation above 0.20 in magnitude.
# These flags identify fits that need closer statistical review.
# Example: longitudinal_covariance_flags(1, 0.43) flags both the boundary and
# remaining serial correlation, even after the optimizer has converged.
longitudinal_covariance_flags <- function(ar1, normalized_lag1_acf) {
  if (length(ar1) != 1L || length(normalized_lag1_acf) != 1L ||
      !is.numeric(ar1) || !is.numeric(normalized_lag1_acf) ||
      (!is.na(ar1) && (!is.finite(ar1) || abs(ar1) > 1)) ||
      (!is.na(normalized_lag1_acf) && (!is.finite(normalized_lag1_acf) || abs(normalized_lag1_acf) > 1)))
    stop("Covariance checks need scalar correlations between -1 and 1, or NA.", call. = FALSE)
  boundary <- !is.na(ar1) && 1 - abs(ar1) <= 1e-6
  high <- !is.na(ar1) && abs(ar1) >= 0.99
  residual_flag <- !is.na(normalized_lag1_acf) && abs(normalized_lag1_acf) > 0.20
  unavailable <- is.na(normalized_lag1_acf)
  data.frame(ar1_near_boundary = boundary, ar1_high_correlation = high,
             residual_lag1_flag = residual_flag,
             covariance_review_required = high || residual_flag || unavailable,
             inference_status = if (high || residual_flag || unavailable)
               "Covariance review pending before manuscript inference" else
               "No covariance flags. Residual diagnostics still need review")
}

# ### Distinguish unavailable covariance estimates from positive matrices
# nlme sometimes returns a diagnostic message when it has difficulty estimating
# the covariance of the variance parameters. This helper preserves that message.
# Callers check the fixed-effect covariance separately. Positive definiteness
# checks numerical stability. Residual patterns and assumptions also need review.
covariance_matrix_status <- function(x) {
  if (!is.matrix(x) || !is.numeric(x) || nrow(x) == 0L || nrow(x) != ncol(x) || any(!is.finite(x)))
    return(list(positive_definite = FALSE, smallest_eigenvalue = NA_real_,
                message = if (is.character(x)) paste(x, collapse = " ") else "Unavailable or malformed covariance matrix"))
  if (max(abs(x - t(x))) > 1e-8 * max(1, max(abs(x))))
    return(list(positive_definite = FALSE, smallest_eigenvalue = NA_real_, message = "Covariance matrix is not symmetric"))
  smallest <- min(eigen(x, symmetric = TRUE, only.values = TRUE)$values)
  list(positive_definite = smallest > 0, smallest_eigenvalue = smallest,
       message = if (smallest > 0) "Positive definite" else "Non-positive definite covariance matrix")
}

# ### Required input columns
# This check identifies missing columns before a calculation uses them. The
# message names the absent fields so the input table can be corrected.
require_columns <- function(data, columns, label = "data") {
  absent <- setdiff(columns, names(data))
  if (length(absent)) stop(label, " is missing: ", paste(absent, collapse = ", "), call. = FALSE)
  invisible(data)
}

# ### Unique observation identifiers
# Missing or repeated keys can make joins and summaries ambiguous. This check
# identifies those rows before the analysis proceeds.
check_keys <- function(data, keys, label = "data") {
  require_columns(data, keys, label)
  if (!nrow(data)) stop(label, " contains no rows.", call. = FALSE)
  bad <- vapply(data[keys], function(x) any(is.na(x) | trimws(as.character(x)) == ""), logical(1))
  if (any(bad)) stop(label, " has missing key values in: ", paste(keys[bad], collapse = ", "), call. = FALSE)
  if (anyDuplicated(data[keys])) stop(label, " has duplicate keys: ", paste(keys, collapse = ", "), call. = FALSE)
  invisible(data)
}

# ### Valid numerical inputs
# This check verifies types, missingness and numerical ranges. The permitted
# range depends on whether the quantity can be zero and whether missing values are allowed.
check_numeric <- function(data, columns, label = "data", allow_missing = FALSE, positive = FALSE) {
  require_columns(data, columns, label)
  for (column in columns) {
    x <- data[[column]]
    if (!is.numeric(x)) stop(label, "$", column, " must be numeric.", call. = FALSE)
    invalid <- is.nan(x) | (!is.na(x) & (!is.finite(x) | if (positive) x <= 0 else x < 0)) |
      (!allow_missing & is.na(x))
    if (any(invalid)) stop(label, "$", column, " has missing, non-finite, or invalid values at rows ",
                           paste(head(which(invalid), 8), collapse = ", "), ".", call. = FALSE)
  }
  invisible(data)
}

# ### Published source bounds
# The bounds are checked against their point estimate. A one-sided or reversed
# interval is reported for correction before uncertainty summaries are calculated.
check_gbd_intervals <- function(data, label = "GBD export") {
  check_numeric(data, "value", label)
  require_columns(data, c("lower", "upper"), label)
  check_numeric(data, c("lower", "upper"), label, allow_missing = TRUE)
  if (any(xor(is.na(data$lower), is.na(data$upper))))
    stop(label, " has an interval with only one bound. Supply both bounds or neither.", call. = FALSE)
  known <- !is.na(data$lower) & !is.na(data$upper)
  if (any(data$lower[known] > data$value[known] | data$value[known] > data$upper[known]))
    stop(label, " has values outside their uncertainty bounds.", call. = FALSE)
  invisible(data)
}

# ### Complete years within every observed series
# This builds the expected years for each country or country-sex series and
# reports missing combinations. Checking the dataset's overall year range would
# miss gaps within one country. expected_sexes also catches a missing entire sex.
# A country absent from every row needs a separate check against the dictionary.
check_complete_panel <- function(data, keys = c("iso3", "sex"), years = 2000:2022,
                                 label = "analysis panel", expected_sexes = NULL) {
  check_keys(data, c(keys, "year"), label)
  if (!is.numeric(data$year) || any(!data$year %in% years))
    stop(label, " has invalid or unexpected years.", call. = FALSE)
  series <- unique(data[keys])
  grid <- merge(series, data.frame(year = years), by = NULL)
  if (!is.null(expected_sexes)) {
    require_columns(data, c("iso3", "sex"), label)
    expected <- expand.grid(iso3 = sort(unique(data$iso3)), sex = expected_sexes,
                            stringsAsFactors = FALSE)
    observed <- unique(data[c("iso3", "sex")])
    missing_sexes <- merge(expected, transform(observed, present = TRUE),
                           by = c("iso3", "sex"), all.x = TRUE)
    if (anyNA(missing_sexes$present))
      stop(label, " is missing at least one expected country/sex series. Expected sexes: ",
           paste(expected_sexes, collapse = ", "), call. = FALSE)
  }
  covered <- merge(grid, transform(data[c(keys, "year")], present = TRUE),
                   by = c(keys, "year"), all.x = TRUE)
  missing <- covered[is.na(covered$present), c(keys, "year"), drop = FALSE]
  if (nrow(missing)) {
    preview <- apply(head(missing, 6), 1, paste, collapse = "/")
    stop(label, " is not a complete panel. Missing: ", paste(preview, collapse = ", "),
         ". Obtain these observations or explicitly revise the cohort before running trends.", call. = FALSE)
  }
  invisible(data)
}

# ### Primary burden measurements
# The required measures and country-sex-year panel are checked together.
# The DALY identity and derived quantities are checked for consistency.
check_rate_panel <- function(data, years = 2000:2022, label = "GBD rates",
                             expected_sexes = c("Both", "Female", "Male")) {
  rates <- c("incidence_rate", "prevalence_rate", "deaths_rate", "dalys_rate", "yll_rate", "yld_rate")
  check_complete_panel(data, years = years, label = label, expected_sexes = expected_sexes)
  check_numeric(data, rates, label)
  # The ratio and its logarithm require a positive YLD denominator.
  check_numeric(data, "yld_rate", label, positive = TRUE)
  # ### Reconcile the burden components
  # DALYs should equal YLL plus YLD in the same units and source stratum.
  # A small absolute and relative allowance accommodates rounded exports.
  difference <- abs(data$dalys_rate - data$yll_rate - data$yld_rate)
  tolerance <- 1e-6 + 1e-5 * pmax(data$dalys_rate, data$yll_rate + data$yld_rate)
  if (any(difference > tolerance))
    stop(label, " violates DALYs = YLL + YLD beyond rounding tolerance. Review the export and units.", call. = FALSE)
  # Derived columns are recalculated to check that the master matches its component rates.
  derived <- list(yll_yld_ratio = data$yll_rate / data$yld_rate,
                  yld_share_dalys = data$yld_rate / data$dalys_rate,
                  yll_share_dalys = data$yll_rate / data$dalys_rate)
  for (name in intersect(names(derived), names(data))) {
    check_numeric(data, name, label)
    if (any(abs(data[[name]] - derived[[name]]) > 1e-6 + 1e-5 * abs(derived[[name]])))
      stop(label, " has an inconsistent derived variable: ", name, ". Rebuild the master from its components.", call. = FALSE)
  }
  invisible(data)
}

# ### Population coverage for weighted summaries
# Countries with population data need a complete series for the analysis period.
# This keeps the weighted summaries from changing their country coverage between years.
check_weighted_panel <- function(data, years = 2000:2022) {
  require_columns(data, c("iso3", "year", "population_wb"), "population weights")
  check_numeric(data, "population_wb", "population weights", allow_missing = TRUE, positive = TRUE)
  available <- data[!is.na(data$population_wb), , drop = FALSE]
  if (!nrow(available)) stop("No observed population weights are available.", call. = FALSE)
  check_complete_panel(available, keys = "iso3", years = years, label = "population-weighted country panel")
  invisible(data)
}

# ### Unambiguous source selection
# An explicit path or a single available candidate determines the input.
# When several candidates exist, the error lists them for an explicit selection.
select_input_file <- function(candidates, explicit = "", label = "input") {
  if (nzchar(explicit)) {
    if (!file.exists(explicit)) stop(label, " does not exist: ", explicit, call. = FALSE)
    return(normalizePath(explicit, mustWork = TRUE))
  }
  existing <- unique(normalizePath(candidates[file.exists(candidates)], mustWork = TRUE))
  if (!length(existing)) stop("No ", label, " found. Checked: ", paste(candidates, collapse = ", "), call. = FALSE)
  if (length(existing) > 1L) stop("More than one ", label, " found. Select the intended export explicitly: ",
                                paste(existing, collapse = ", "), call. = FALSE)
  existing[[1]]
}

# ### Input provenance
# The file path, size and checksum are saved alongside declared source settings.
# These records identify the exact input file. Its scientific suitability depends
# on the source definitions and export settings, which need separate review.
record_input <- function(path, label, metadata = list(), output_dir = "outputs/logs") {
  path <- normalizePath(path, mustWork = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  out <- data.frame(input = label, path = path, bytes = file.info(path)$size,
                    md5 = unname(tools::md5sum(path)), stringsAsFactors = FALSE)
  # A setting can list several years, sexes or measures. Save that selection
  # in one metadata cell so the provenance record remains one row per file.
  for (name in names(metadata)) out[[name]] <- paste(as.character(metadata[[name]]), collapse = "; ")
  utils::write.csv(out, file.path(output_dir, paste0("input_", gsub("[^a-z0-9]+", "_", tolower(label)), ".csv")),
                   row.names = FALSE, na = "")
  invisible(out)
}

# ### Local source declarations
# Source settings are read from the local configuration when it is available.
# Otherwise the tracked template leaves unknown settings visible for review.
load_source_metadata <- function(root = ".") {
  path <- file.path(root, "config", "source_metadata.R")
  local <- file.path(root, "config", "source_metadata.local.R")
  if (file.exists(local)) path <- local
  env <- new.env(parent = baseenv())
  sys.source(path, envir = env)
  if (!is.list(env$source_metadata)) stop("source_metadata must be a list.", call. = FALSE)
  env$source_metadata
}

# ### Required GBD and ECIS export settings
# The declaration is checked for the release and dimensions needed by this study.
# This documents the intended selection. It still needs to be checked against the export.
check_source_metadata <- function(metadata, source_name) {
  required <- switch(source_name,
    gbd = c("release", "standard_population"),
    ecis = c("index_year", "sex", "cancer", "prevalence_definition", "duration_years", "standard_population"),
    stop("Unknown metadata source.", call. = FALSE))
  values <- metadata[[source_name]]
  missing <- required[vapply(required, function(x) {
    z <- values[[x]]
    is.null(z) || length(z) != 1L || is.na(z) || !nzchar(trimws(as.character(z)))
  }, logical(1))]
  if (length(missing)) stop("Complete config/source_metadata.local.R for ", source_name, ": ",
                            paste(missing, collapse = ", "), ". See README.md.", call. = FALSE)
  # The original download date can be unknown even when the source settings
  # and raw estimates are confirmed. Keep the date empty and require an explicit
  # reason. Receiving the files today does not establish when they were exported.
  known_date <- !is.null(values$download_date) && length(values$download_date) == 1L &&
    !is.na(values$download_date) && nzchar(values$download_date)
  if (known_date) {
    if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", values$download_date) ||
        is.na(as.Date(values$download_date))) stop("download_date must be a valid YYYY-MM-DD date.", call. = FALSE)
  } else if (is.null(values$download_date_unknown_reason) ||
      length(values$download_date_unknown_reason) != 1L || is.na(values$download_date_unknown_reason) ||
      !nzchar(values$download_date_unknown_reason))
    stop("Record the download date or explain why it is unknown.", call. = FALSE)
  if (source_name == "ecis" && (values$index_year != 2020 || values$sex != "Both" ||
                                values$cancer != "Multiple myeloma"))
    stop("The primary ECIS comparison requires 2020, Both sexes, Multiple myeloma. Review the selected export.", call. = FALSE)
  invisible(values)
}

# ### Country and regional labels
# Country identifiers and regional labels are compared with the tracked dictionary.
# This catches inconsistent mappings before country summaries are produced.
check_cohort_dictionary <- function(data, dictionary) {
  require_columns(data, c("iso3", "country", "region"), "analysis cohort")
  index <- match(data$iso3, dictionary$iso3)
  if (anyNA(index)) stop("Analysis input contains a country outside the tracked country definitions.", call. = FALSE)
  if (any(is.na(data$country) | is.na(data$region) |
          as.character(data$country) != as.character(dictionary$country[index]) |
          as.character(data$region) != as.character(dictionary$region[index])))
    stop("Country or region labels disagree with the tracked country definitions. Resolve the mapping before analysis.", call. = FALSE)
  invisible(data)
}

# ### Numerical fields in source CSV files
# Only valid numerical fields are accepted here. Embedded labels or footnotes
# are reported because extracting a number from them could hide an input problem.
# GBD CSV numbers use a decimal point. Formatted publication tables need parsing
# that follows their own decimal marks and thousands separators.
parse_source_number <- function(x, label = "source numeric field") {
  text <- trimws(as.character(x))
  missing <- is.na(x) | text %in% c("", "NA", "N/A", "NaN")
  value <- suppressWarnings(as.numeric(text))
  if (any(!missing & is.na(value)))
    stop(label, " contains non-numeric source values. Supply the numeric CSV export.", call. = FALSE)
  value[missing] <- NA_real_
  value
}

# ### Record every country label before selecting national comparisons
# The mapping table keeps every original ECIS label and records whether it matches the
# national country dictionary. UK constituent registries are flagged separately.
# A national standardised rate needs the appropriate population and age-specific
# data for those registries.
# Example: audit_country_mapping(c("France", "UK-England"),
# c("France", "UK-England"), dictionary) retains the unmatched England row.
audit_country_mapping <- function(original, standardized, dictionary) {
  require_columns(dictionary, c("country", "iso3"), "country dictionary")
  check_keys(dictionary, "country", "country dictionary")
  if (!length(original) || length(original) != length(standardized) ||
      anyNA(original) || anyNA(standardized) || any(!nzchar(trimws(original))))
    stop("Country mapping needs nonmissing original and standardized labels of equal length.", call. = FALSE)
  index <- match(standardized, dictionary$country)
  constituent <- grepl("^(UK[-, ]*)?(England|Scotland|Wales|Northern Ireland)$",
                        trimws(original), ignore.case = TRUE)
  data.frame(source_row = seq_along(original), original_country = original,
             standardized_country = standardized, iso3 = dictionary$iso3[index],
             retained_in_national_comparison = !is.na(index),
             mapping_status = ifelse(constituent, "UK constituent registry. National aggregation needs review",
               ifelse(is.na(index), "Unmatched or outside the project country list", "Matched to project country")))
}

# # Compare people living after a cancer diagnosis across countries and dates
# These functions use cumulative limited-duration prevalence counts. Each count
# describes people alive at the index date whose diagnosis falls within a stated
# number of years. Matching dates, ages, sexes and case definitions makes the
# subtraction interpretable. Population denominators also allow crude rates.
# A country's age distribution can change over time. Crude rates describe the
# resident population. Standardised rates provide a complementary age-adjusted
# comparison when the original source supplies a consistent age standard.
# When the source provides cumulative rates standardised to the European 2013
# population, their differences give standardised rates for the disjoint windows.

# ## Validate the measurement and its population
# Example: checked <- validate_duration_prevalence(read.csv(path)).
# The returned table has the original counts and source definitions. Duplicate
# measurements, malformed dates and incompatible cumulative counts stop early.
validate_duration_prevalence <- function(data) {
  required <- c("source_family", "source_version", "iso3", "country", "sex",
    "age_group", "index_date", "case_definition", "prevalence_definition",
    "coverage", "population_basis", "duration_years", "prevalent_cases",
    "population", "conf_low_cases", "conf_high_cases", "source_url")
  if (!is.data.frame(data) || !nrow(data) || !all(required %in% names(data)))
    stop("Provide a populated duration table with the documented source and population fields.", call. = FALSE)
  text_fields <- setdiff(required, c("duration_years", "prevalent_cases", "population", "conf_low_cases", "conf_high_cases"))
  if (any(vapply(data[text_fields], function(x) anyNA(x) || any(!nzchar(trimws(as.character(x)))), logical(1))))
    stop("Every measurement needs a source, date and population definition.", call. = FALSE)
  if (any(!grepl("^[A-Z]{3}$", data$iso3)) || any(!data$sex %in% c("Both", "Male", "Female")) ||
      any(data$prevalence_definition != "Limited-duration prevalence"))
    stop("Use ISO3 countries, Both/Male/Female sex labels and limited-duration prevalence.", call. = FALSE)
  dates <- suppressWarnings(as.Date(data$index_date, format = "%Y-%m-%d"))
  if (anyNA(dates) || any(format(dates, "%Y-%m-%d") != data$index_date))
    stop("Index dates must be valid YYYY-MM-DD calendar dates.", call. = FALSE)
  for (field in c("duration_years", "prevalent_cases", "population")) {
    if (!is.numeric(data[[field]]) || any(!is.finite(data[[field]])))
      stop("Use finite numeric values for ", field, ".", call. = FALSE)
  }
  if (any(data$duration_years <= 0 | data$duration_years != floor(data$duration_years)) ||
      any(data$prevalent_cases < 0 | data$population <= 0 | data$prevalent_cases > data$population))
    stop("Durations need positive whole years and case counts must fit their population.", call. = FALSE)
  for (field in c("conf_low_cases", "conf_high_cases")) {
    if (!(is.numeric(data[[field]]) || all(is.na(data[[field]]))) ||
        any(!is.na(data[[field]]) & !is.finite(data[[field]])))
      stop("Confidence limits need finite numeric values or empty cells.", call. = FALSE)
  }
  has_asr <- "asr_european2013_per100000" %in% names(data)
  if (has_asr && (!is.numeric(data$asr_european2013_per100000) ||
      any(!is.finite(data$asr_european2013_per100000) | data$asr_european2013_per100000 < 0)))
    stop("European2013 standardised rates need finite nonnegative numeric values for every row.", call. = FALSE)
  if (any(xor(is.na(data$conf_low_cases), is.na(data$conf_high_cases))) ||
      any(data$conf_low_cases < 0 | data$conf_low_cases > data$prevalent_cases |
          data$conf_high_cases < data$prevalent_cases, na.rm = TRUE))
    stop("Record both confidence limits together and keep the point estimate inside them.", call. = FALSE)
  group_fields <- duration_group_fields()
  group_key <- duration_key(data, group_fields)
  if (anyDuplicated(paste(group_key, data$duration_years)))
    stop("Each country, date, population and duration needs one measurement.", call. = FALSE)
  for (index in split(seq_len(nrow(data)), group_key)) {
    part <- data[index, ]
    part <- part[order(part$duration_years), ]
    if (length(unique(part$population)) != 1L)
      stop("Cumulative durations must use the same population denominator.", call. = FALSE)
    if (any(diff(part$prevalent_cases) < -1e-8))
      stop("Longer cumulative durations must contain the shorter durations.", call. = FALSE)
    if (has_asr && any(diff(part$asr_european2013_per100000) < -1e-8))
      stop("Cumulative standardised rates must increase with duration under the same standard.", call. = FALSE)
  }
  data
}

duration_group_fields <- function() c("source_family", "source_version", "iso3",
  "country", "sex", "age_group", "index_date", "case_definition",
  "prevalence_definition", "coverage", "population_basis")

duration_key <- function(data, fields) do.call(paste, c(data[fields], sep = "\r"))

# ## Recover disjoint diagnosis-duration windows
# Ten-year prevalence already includes five-year prevalence. Their difference
# measures people diagnosed beyond five years and within ten years who were
# alive at the index date. The ten-year count is the denominator for their share.
# Example: windows <- duration_prevalence_windows(checked, c(1, 3, 5, 10)).
# It returns four disjoint windows per country, sex and date. Source confidence
# limits describe cumulative counts. A difference interval also needs their
# covariance, so this function reports descriptive differences and shares.
duration_prevalence_windows <- function(data, durations = c(1, 3, 5, 10)) {
  data <- validate_duration_prevalence(data)
  if (!is.numeric(durations) || !length(durations) || any(!is.finite(durations)) ||
      any(durations <= 0 | durations != floor(durations)) || anyDuplicated(durations))
    stop("Choose distinct positive whole-year durations.", call. = FALSE)
  durations <- sort(durations)
  groups <- split(seq_len(nrow(data)), duration_key(data, duration_group_fields()))
  result <- lapply(groups, function(index) {
    part <- data[index, ]
    part <- part[match(durations, part$duration_years), ]
    if (anyNA(part$duration_years))
      stop("Every country and date needs all requested cumulative durations.", call. = FALSE)
    counts <- diff(c(0, part$prevalent_cases))
    out <- part[duration_group_fields()]
    out$duration_start_years <- c(0, head(durations, -1))
    out$duration_end_years <- durations
    out$duration_window <- paste0(out$duration_start_years, "-", durations, " years since diagnosis")
    out$prevalent_cases <- counts
    out$population <- part$population
    out$crude_rate_per_100000 <- 1e5 * counts / part$population
    # Direct age standardisation is a weighted sum of age-specific rates.
    # Subtracting two cumulative rates using the same European2013 weights
    # therefore gives the standardised rate for their disjoint duration window.
    if ("asr_european2013_per100000" %in% names(part)) {
      out$asr_european2013_per100000 <- diff(c(0, part$asr_european2013_per100000))
      out$age_standardisation <- "European2013"
    }
    out$denominator_duration_years <- max(durations)
    out$denominator_prevalent_cases <- tail(part$prevalent_cases, 1)
    out$share_of_denominator_percent <- if (tail(part$prevalent_cases, 1) > 0)
      100 * counts / tail(part$prevalent_cases, 1) else NA_real_
    out$uncertainty_scope <- "Descriptive source counts. Difference intervals require joint source uncertainty"
    out
  })
  out <- do.call(rbind, result)
  rownames(out) <- NULL
  out
}

# ## Match the same populations at two dates
# This keeps source release, cancer definition, age, sex and national coverage
# fixed before computing a change. Source revisions can revise historical counts.
# Using one release for both dates keeps this temporal comparison coherent.
# Example: changes <- compare_duration_dates(windows, "2000-12-31", "2022-12-31").
# Counts describe the size of the prevalent population. Crude rates account for
# population size. Changes in the age structure still contribute to both.
compare_duration_dates <- function(windows, first_date, last_date) {
  dates <- suppressWarnings(as.Date(c(first_date, last_date)))
  if (length(first_date) != 1L || length(last_date) != 1L || anyNA(dates) || dates[1] >= dates[2])
    stop("Choose an earlier and a later index date.", call. = FALSE)
  fields <- setdiff(duration_group_fields(), "index_date")
  fields <- c(fields, "duration_start_years", "duration_end_years", "duration_window", "denominator_duration_years")
  if ("asr_european2013_per100000" %in% names(windows)) {
    if (!"age_standardisation" %in% names(windows) || anyNA(windows$age_standardisation) ||
        any(windows$age_standardisation != "European2013"))
      stop("These standardised rates require the European2013 age standard at both dates.", call. = FALSE)
    fields <- c(fields, "age_standardisation")
  }
  needed <- c(fields, "index_date", "prevalent_cases", "crude_rate_per_100000", "share_of_denominator_percent")
  if (!all(needed %in% names(windows))) stop("Provide the duration-window output table.", call. = FALSE)
  early <- windows[windows$index_date == first_date, ]
  late <- windows[windows$index_date == last_date, ]
  if (!nrow(early) || !nrow(late) || anyDuplicated(duration_key(early, fields)) ||
      anyDuplicated(duration_key(late, fields)) || !setequal(duration_key(early, fields), duration_key(late, fields)))
    stop("The two dates need matching countries, source versions, definitions, ages, sexes and duration windows.", call. = FALSE)
  late <- late[match(duration_key(early, fields), duration_key(late, fields)), ]
  out <- early[fields]
  out$first_date <- first_date
  out$last_date <- last_date
  out$first_prevalent_cases <- early$prevalent_cases
  out$last_prevalent_cases <- late$prevalent_cases
  out$absolute_change_cases <- late$prevalent_cases - early$prevalent_cases
  out$percent_change_cases <- ifelse(early$prevalent_cases > 0,
    100 * (late$prevalent_cases / early$prevalent_cases - 1), NA_real_)
  out$first_crude_rate_per_100000 <- early$crude_rate_per_100000
  out$last_crude_rate_per_100000 <- late$crude_rate_per_100000
  out$percent_change_crude_rate <- ifelse(early$crude_rate_per_100000 > 0,
    100 * (late$crude_rate_per_100000 / early$crude_rate_per_100000 - 1), NA_real_)
  if ("asr_european2013_per100000" %in% names(windows)) {
    out$first_asr_european2013_per100000 <- early$asr_european2013_per100000
    out$last_asr_european2013_per100000 <- late$asr_european2013_per100000
    out$percent_change_asr_european2013 <- ifelse(early$asr_european2013_per100000 > 0,
      100 * (late$asr_european2013_per100000 / early$asr_european2013_per100000 - 1), NA_real_)
  }
  out$first_share_percent <- early$share_of_denominator_percent
  out$last_share_percent <- late$share_of_denominator_percent
  out$share_change_percentage_points <- late$share_of_denominator_percent - early$share_of_denominator_percent
  rownames(out) <- NULL
  out
}

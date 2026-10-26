# # Reconcile the raw source exports
# The combined GBD file omits Romania. A separate myeloma export contains it,
# while the combined file retains Bosnia and Herzegovina. The imports therefore
# use both files after comparing every shared estimate and uncertainty bound.
# Only missing country rows are added. Existing observations are retained.
#
# ECIS supplies four disjoint UK nations. Their cases and populations can be
# summed to calculate a UK crude prevalence rate. A national age-standardised
# rate needs age-specific data, so it remains unavailable in this aggregation.
#
# Example: reconcile_gbd_exports(primary, supplement, c("France", "Romania"))
# Returns reconciled data and a summary of shared rows and restored countries.
reconcile_gbd_exports <- function(primary, supplement, countries, tolerance = 1e-10) {
  fields <- c("population_group_id", "location_id", "sex_id", "age_id", "cause_id", "metric_id", "measure_id", "year")
  required <- c(fields, "location_name", "cause_name", "age_name", "metric_name", "val", "lower", "upper")
  require_columns(primary, required, "primary GBD export")
  require_columns(supplement, required, "supplementary GBD export")
  select <- function(x) {
    x <- x[x$cause_name == "Multiple myeloma" & x$age_name == "Age-standardized" &
      x$metric_name == "Rate" & x$year %in% 2000:2022 &
      standardise_country_names(x$location_name) %in% countries, ]
    check_keys(x, fields, "selected GBD export")
    x
  }
  first <- select(primary); second <- select(supplement)
  key <- function(x) do.call(paste, c(x[fields], sep = "|"))
  match_first <- match(key(second), key(first)); overlap <- !is.na(match_first)
  if (!any(overlap)) stop("The two GBD exports need shared rows to establish consistency.", call. = FALSE)
  differences <- vapply(c("val", "lower", "upper"), function(field) {
    a <- parse_source_number(first[[field]][match_first[overlap]], field)
    b <- parse_source_number(second[[field]][overlap], field)
    if (anyNA(a) || anyNA(b)) stop("Shared GBD estimates and bounds must be complete.", call. = FALSE)
    max(abs(a - b))
  }, numeric(1))
  if (any(differences > tolerance))
    stop("Shared GBD estimates differ between exports. Resolve the source settings before combining them.", call. = FALSE)
  missing <- setdiff(countries, standardise_country_names(first$location_name))
  added <- second[standardise_country_names(second$location_name) %in% missing, ]
  restored <- unique(standardise_country_names(added$location_name))
  remaining <- setdiff(countries, c(standardise_country_names(first$location_name), restored))
  if (length(remaining)) stop("The raw GBD exports still lack: ", paste(remaining, collapse = ", "), call. = FALSE)
  list(data = dplyr::bind_rows(primary, added),
    summary = data.frame(shared_rows = sum(overlap), added_rows = nrow(added),
      restored_countries = paste(restored, collapse = "; "),
      max_value_difference = differences["val"], max_lower_difference = differences["lower"],
      max_upper_difference = differences["upper"], row.names = NULL))
}

# ## Read the ECIS data table separately from its footer
# The summary has two descriptive lines before the header and source notes after
# the last data row. Reading only the table prevents footer text becoming a
# country or a numerical estimate. Commas in quoted counts are thousands marks.
read_ecis_summary <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  footer <- grep("^Source:", lines)
  if (length(lines) < 4L || length(footer) != 1L || footer < 4L)
    stop("ECIS summary needs a data table and one source footer.", call. = FALSE)
  preamble <- lines[2]
  if (!grepl("Both sexes", preamble, fixed = TRUE) ||
      !grepl("Multiple myeloma", preamble, fixed = TRUE) ||
      !grepl("All years from diagnosis", preamble, fixed = TRUE) ||
      !grepl("2020", preamble, fixed = TRUE))
    stop("Review the ECIS sex, disease, prevalence duration and index year in the export.", call. = FALSE)
  raw <- readr::read_csv(I(paste(lines[3:(footer - 1L)], collapse = "\n")),
    col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
  janitor::clean_names(raw)
}

# ## Combine UK counts only when all four constituent nations are present
# Each nation must appear exactly once. Partial coverage stays separate, and a
# national UK row cannot be combined with constituent rows. These checks prevent
# double counting or a partial-country total being labelled as national coverage.
aggregate_ecis_uk <- function(raw, national, dictionary) {
  nations <- c("UK, England", "UK, Northern Ireland", "UK, Scotland", "UK, Wales")
  rows <- raw[raw$country %in% nations, ]
  if (!nrow(rows)) return(list(data = national, components = rows))
  if (anyDuplicated(rows$country)) stop("Repeated UK nation in ECIS export.", call. = FALSE)
  if (!setequal(rows$country, nations)) return(list(data = national, components = rows))
  if ("GBR" %in% national$iso3) stop("ECIS contains a UK national row and four constituent rows. Select one basis.", call. = FALSE)
  number <- function(x) parse_source_number(gsub(",", "", x, fixed = TRUE), "ECIS UK count")
  cases <- number(rows$cumulative_number_of_prevalent_cases)
  population <- number(rows$population)
  if (anyNA(cases) || anyNA(population) || any(cases < 0) || any(population <= 0))
    stop("The four UK nations need complete nonnegative cases and positive populations.", call. = FALSE)
  uk <- dictionary[dictionary$iso3 == "GBR", c("iso3", "country", "region")]
  if (nrow(uk) != 1L) stop("Country definitions need one UK row.", call. = FALSE)
  uk$sex <- "Both"; uk$year <- 2020L
  uk$prevalence_cases <- sum(cases); uk$population <- sum(population)
  uk$prevalence_per_100000 <- 1e5 * sum(cases) / sum(population)
  uk$prevalence_asr <- NA_real_
  uk$source <- "ECIS 2020; UK cases and population summed across four nations"
  list(data = dplyr::bind_rows(national, uk), components = rows)
}

# ## Require every planned country, sex, year and primary measure
# Checking the full Cartesian panel catches an omitted country even when all
# remaining countries have complete time series. The message identifies the
# first missing observation, so a new export can be checked before modelling.
check_planned_gbd_panel <- function(data, iso3, years = 2000:2022) {
  rates <- data[data$metric == "rate" & data$age_group == "Age-standardized", ]
  expected <- expand.grid(iso3 = iso3, sex = c("Both", "Male", "Female"),
    year = years, measure = c("incidence", "prevalence", "deaths", "dalys", "yll", "yld"),
    stringsAsFactors = FALSE)
  check_keys(rates, c("iso3", "sex", "year", "measure"), "primary GBD rate panel")
  missing <- dplyr::anti_join(expected, rates, by = c("iso3", "sex", "year", "measure"))
  if (nrow(missing)) stop("Primary GBD panel has ", nrow(missing),
    " missing planned observations. First: ", paste(missing[1, ], collapse = ", "), call. = FALSE)
  invisible(TRUE)
}

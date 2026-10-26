# # Helpers for supplementary burden analyses
# These functions calculate ECIS count summaries, weighting comparisons and
# descriptive changes across study periods.
# They help assess the survivorship interpretation with explicit denominators.
#
# ## Inputs, outputs and use
# Inputs are normalized data frames in the units described beside each function.
# Functions return summary tables. summarise_ecis_counts() returns country checks
# and totals together in a list. The calling scripts save the results. These
# helpers describe burden patterns and make their denominators explicit.
# Source R/quality_checks.R first. Scripts 06, 08 and 09 use these helpers.

# ### Absolute prevalence in the available ECIS countries
# This sums the ECIS case counts and populations for countries with complete
# values. Dividing those totals gives their pooled crude proportion. Each result
# states the number of countries included. The prevalence definition remains
# provisional until the original ECIS export settings have been confirmed.
# The reported crude proportions allow rounding of 0.05 per 100,000 because
# the ECIS export rounds them to one decimal place. The allowance also
# includes half a case and half a population unit for their displayed integers.
# An inconsistent row stops the calculation. Missing rows stay in the coverage table.
# Example: summarise_ecis_counts(comparison_2020, primary_dictionary) returns
# country checks, partial-cohort regional totals and an overall total.
summarise_ecis_counts <- function(data, dictionary) {
  required <- c("iso3", "sex", "year", "ecis_prevalence_cases",
                "ecis_population", "ecis_prevalence_per_100000")
  require_columns(data, required, "ECIS count comparison")
  require_columns(dictionary, c("iso3", "country", "region"), "ECIS target countries")
  check_keys(dictionary, "iso3", "ECIS target countries")
  check_keys(data, c("iso3", "sex", "year"), "ECIS count comparison")
  if (any(data$sex != "Both" | data$year != 2020))
    stop("ECIS counts require Both sexes at the 2020 index date.", call. = FALSE)
  if (any(!data$iso3 %in% dictionary$iso3))
    stop("ECIS comparison contains countries outside the declared target cohort.", call. = FALSE)
  fields <- required[4:6]
  # read.csv can give an entirely missing column a logical type. Treat only
  # that all-NA case as missing numeric data so unavailable populations remain
  # documented. Other nonnumeric fields still need correction at the source.
  for (field in fields) {
    if (is.logical(data[[field]]) && all(is.na(data[[field]])))
      data[[field]] <- as.numeric(data[[field]])
  }
  if (!all(vapply(data[fields], is.numeric, logical(1))))
    stop("ECIS counts, population and crude proportions must be numeric.", call. = FALSE)
  for (field in fields) {
    x <- data[[field]]
    if (any(!is.na(x) & (!is.finite(x) | x < 0)) ||
        (field == "ecis_population" && any(x < 1, na.rm = TRUE)))
      stop("ECIS has invalid values in ", field, ".", call. = FALSE)
  }
  # ### Check the source count arithmetic
  # A usable row needs cases, population and its reported crude proportion.
  # Recalculate that proportion and allow the documented display rounding.
  # This check helps identify mixed units or columns before any country totals.
  available <- complete.cases(data[fields])
  calculated <- 1e5 * data$ecis_prevalence_cases / data$ecis_population
  difference <- calculated - data$ecis_prevalence_per_100000
  upper <- 1e5 * (data$ecis_prevalence_cases + .5) / (data$ecis_population - .5)
  lower <- 1e5 * pmax(data$ecis_prevalence_cases - .5, 0) / (data$ecis_population + .5)
  tolerance <- .0500001 + pmax(upper - calculated, calculated - lower)
  if (any(abs(difference[available]) > tolerance[available]))
    stop("ECIS cases and population disagree with the rounded crude proportions.", call. = FALSE)
  # ### Keep the target denominator visible
  # A left join retains target countries without ECIS values. Regional and
  # overall totals use only complete tuples and state how many countries enter.
  # A group with no complete records receives NA for its total.
  country <- merge(dictionary, data[required], by = "iso3", all.x = TRUE, sort = FALSE)
  country$count_summary_available <- complete.cases(country[fields])
  country$crude_proportion_recalculated <- 1e5 * country$ecis_prevalence_cases / country$ecis_population
  country$crude_proportion_difference <- country$crude_proportion_recalculated - country$ecis_prevalence_per_100000
  country$rounding_allowance_per_100000 <- tolerance[match(country$iso3, data$iso3)]
  summaries <- lapply(c("All available target countries", unique(dictionary$region)), function(group) {
    selected <- if (group == "All available target countries") country else country[country$region == group, ]
    x <- selected[selected$count_summary_available, ]
    cases <- if (nrow(x)) sum(x$ecis_prevalence_cases) else NA_real_
    population <- if (nrow(x)) sum(x$ecis_population) else NA_real_
    data.frame(group = group, year = 2020, sex = "Both", n_available_countries = nrow(x),
      n_target_countries = nrow(selected), target_cohort_complete = nrow(x) == nrow(selected),
      prevalent_cases = cases, population = population,
      pooled_crude_proportion_per_100000 = 1e5 * cases / population,
      definition_status = "Provisional. Original ECIS prevalence duration and export settings unconfirmed",
      interpretation = "Number of people living with myeloma at one index date in the available countries. Trends require counts at additional dates. Care use requires service data")
  })
  list(country = country, summary = do.call(rbind, summaries))
}

# ### Compare weighting and aggregation separately
# Added means of country ratios and ratios of mean component rates under three
# weighting schemes. The fixed baseline weights show whether changing country
# populations contribute to the weighted trend. All schemes use the same complete
# both-sex country panel. The outputs describe averages of country rates, with
# each country retaining its own age-standardised rate.
# Example: summarise_burden_aggregation(both_sex_master) returns one row per
# year and scheme, with component rates, both ratio definitions and both shares.
summarise_burden_aggregation <- function(data, reference_year = 2000L,
                                       years = 2000:2022) {
  require_columns(data, c("iso3", "year", "yll_rate", "yld_rate", "population_wb"),
                  "burden aggregation")
  if ("sex" %in% names(data) && any(is.na(data$sex) | data$sex != "Both"))
    stop("Burden aggregation needs both-sex observations only.", call. = FALSE)
  check_complete_panel(data, keys = "iso3", years = years, label = "burden aggregation")
  check_numeric(data, "yll_rate", "burden aggregation")
  check_numeric(data, c("yld_rate", "population_wb"), "burden aggregation", positive = TRUE)
  if (length(reference_year) != 1L || is.na(reference_year) || !reference_year %in% years)
    stop("The reference year must be one of the analysis years.", call. = FALSE)
  # ### Define the three weighting schemes
  # Equal weights describe the average country. Current population weights
  # give more weight to larger countries. Baseline weights stay fixed across
  # years. Matching weights by ISO3 keeps them attached to the correct country.
  reference <- data[data$year == reference_year, c("iso3", "population_wb")]
  schemes <- c("Equal-country mean", "Population-weighted", "Fixed baseline population weights")
  rows <- list()
  for (year in sort(unique(data$year))) {
    current <- data[data$year == year, ]
    for (scheme in schemes) {
      weights <- switch(scheme,
        "Equal-country mean" = rep(1, nrow(current)),
        "Population-weighted" = current$population_wb,
        "Fixed baseline population weights" = reference$population_wb[match(current$iso3, reference$iso3)])
      # ### Keep aggregation distinct from weighting
      # Averaging country ratios differs from dividing their mean component
      # rates. Export both quantities under the same weights, along with shares.
      # Both summaries describe the component rates of the included countries. A
      # pooled European age-standardised rate requires age-specific counts and populations.
      yll <- stats::weighted.mean(current$yll_rate, weights)
      yld <- stats::weighted.mean(current$yld_rate, weights)
      rows[[length(rows) + 1L]] <- data.frame(
        year = year, estimand = scheme, n_countries = nrow(current),
        reference_year = if (scheme == "Fixed baseline population weights") reference_year else NA_integer_,
        yll_rate = yll, yld_rate = yld,
        mean_country_yll_yld_ratio = stats::weighted.mean(current$yll_rate / current$yld_rate, weights),
        aggregate_yll_yld_ratio = yll / yld,
        mean_country_yld_share = stats::weighted.mean(current$yld_rate / (current$yll_rate + current$yld_rate), weights),
        aggregate_yld_share = yld / (yll + yld))
    }
  }
  do.call(rbind, rows)
}

# ### Endpoint sensitivity across periods
# Added full-period and shorter-period comparisons on a fixed country panel.
# This shows how the choice of endpoints affects the descriptive change.
period_comparisons <- function(data, metrics, weighted = FALSE) {
  check_complete_panel(data, keys = "iso3", label = "both-sex endpoint panel")
  check_numeric(data, metrics, "endpoint panel")
  if (weighted) check_weighted_panel(data)
  if (weighted) data <- data[!is.na(data$population_wb), , drop = FALSE]
  # ### Compare full and shorter periods
  # The 2019 split shows whether recent endpoints differ from the preceding
  # trend. The annualised change is the constant yearly change connecting the
  # endpoints. It describes change between two dates. A fitted annual trend or a
  # pandemic effect would require a different analysis.
  pairs <- list(c(2000, 2022), c(2000, 2019), c(2019, 2022))
  rows <- list()
  for (pair in pairs) for (metric in metrics) {
    start <- data[data$year == pair[1], ]; end <- data[data$year == pair[2], ]
    if (!identical(sort(start$iso3), sort(end$iso3))) stop("Endpoint country sets differ.", call. = FALSE)
    average <- function(x) if (weighted) stats::weighted.mean(x[[metric]], x$population_wb) else mean(x[[metric]])
    a <- average(start); b <- average(end)
    rows[[length(rows) + 1L]] <- data.frame(
      start_year = pair[1], end_year = pair[2], metric = metric,
      estimand = if (weighted) "Population-weighted mean of country rates" else "Equal-country mean",
      n_countries = nrow(start), start_value = a, end_value = b,
      absolute_change = b - a, percent_change = if (a > 0) 100 * (b / a - 1) else NA_real_,
      annualised_percent_change = if (a > 0 && b > 0) 100 * ((b / a)^(1 / diff(pair)) - 1) else NA_real_,
      uncertainty = "Descriptive endpoint changes calculated from source point estimates")
  }
  do.call(rbind, rows)
}

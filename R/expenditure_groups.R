# # Fixed expenditure groups for descriptive burden trajectories
# The manuscript describes expenditure tertiles across 2000–2022. Each country
# is assigned once using its mean observed PPP expenditure across all 23 years.
# Requiring the same years avoids comparing countries with different exposure
# windows. Missing observations are recorded, and imputed expenditure is unused.
#
# Example: expenditure_groups(master)$assignment gives the eligible country
# groups. $coverage includes all countries. $trajectories gives annual arithmetic
# means of incidence, YLL and YLD, with the number of countries in each group.
# These summaries describe groups defined using the full observation period.
# They do not estimate treatment or expenditure effects.
# ## Keep baseline and full-period definitions separate
# The full manuscript defines the main groups using observed expenditure in
# 2000. Baseline groups therefore require that year's expenditure only. Later
# missing expenditure does not remove a country whose burden series is complete.
# Full-period mean groups remain a separate descriptive sensitivity.
expenditure_groups <- function(data, years = 2000:2022,
                               grouping = c("full_period", "baseline")) {
  grouping <- match.arg(grouping)
  require_columns(data, c("iso3", "country", "sex", "year", "health_exp_pc_ppp_observed",
    "incidence_rate", "yll_rate", "yld_rate"), "expenditure group data")
  data <- data[data$sex == "Both" & data$year %in% years, ]
  check_keys(data, c("iso3", "year"), "expenditure group panel")
  check_complete_panel(data, keys = "iso3", years = years, label = "expenditure group panel")
  x <- data$health_exp_pc_ppp_observed
  if (any(!is.na(x) & (!is.finite(x) | x <= 0)))
    stop("Observed PPP expenditure must be positive and finite when available.", call. = FALSE)
  coverage <- data %>% dplyr::group_by(iso3, country) %>% dplyr::summarise(
    observed_years = sum(!is.na(health_exp_pc_ppp_observed)),
    required_years = length(years),
    baseline_observed_ppp = health_exp_pc_ppp_observed[year == min(years)],
    eligible = if (grouping == "baseline") !is.na(baseline_observed_ppp) else observed_years == required_years,
    mean_observed_ppp = if (all(!is.na(health_exp_pc_ppp_observed))) mean(health_exp_pc_ppp_observed) else NA_real_,
    .groups = "drop")
  assignment <- coverage %>% dplyr::filter(eligible) %>%
    dplyr::mutate(grouping_value = if (grouping == "baseline") baseline_observed_ppp else mean_observed_ppp,
      grouping_definition = if (grouping == "baseline") paste("Observed PPP expenditure in", min(years)) else "Mean observed PPP expenditure over the full period") %>%
    dplyr::arrange(grouping_value, iso3) %>% dplyr::mutate(
      tertile = dplyr::ntile(dplyr::row_number(), 3L),
      group = c("Lower expenditure", "Middle expenditure", "Higher expenditure")[tertile])
  if (nrow(assignment) < 3L) stop("At least three countries with the required expenditure values are needed.", call. = FALSE)
  selected <- dplyr::inner_join(data, assignment %>% dplyr::select(iso3, group), by = "iso3")
  outcomes <- c("incidence_rate", "yll_rate", "yld_rate")
  if (any(!is.finite(as.matrix(selected[outcomes]))))
    stop("Eligible countries need complete finite burden rates.", call. = FALSE)
  trajectories <- selected %>% tidyr::pivot_longer(dplyr::all_of(outcomes), names_to = "outcome", values_to = "rate") %>%
    dplyr::group_by(group, year, outcome) %>% dplyr::summarise(
      n_countries = dplyr::n_distinct(iso3), mean_rate = mean(rate),
      sd_rate = stats::sd(rate), iqr_rate = stats::IQR(rate), .groups = "drop")
  list(coverage = coverage, assignment = assignment, trajectories = trajectories)
}

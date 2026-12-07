# Publication analysis integration, prepared 2026-12-06.
#
# The six companion modules in this directory are unmodified copies of supplied
# source files, confirmed by the user as Dor D. Abelman's contributions. This file
# supplies an explicit, validated entry point and export contracts. Original work
# by Max Mendez-Lopez and collaborator contributions remain separately preserved
# in the archive and provenance records. Numeric exports retain unrounded values.

publication_require_packages <- function(run_clustered = TRUE) {
  needed <- c("dplyr", "tidyr", "sandwich", if (run_clustered) "clubSandwich")
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing analysis packages: ", paste(absent, collapse = ", "),
                           ". Use the documented environment setup.", call. = FALSE)
  invisible(needed)
}

publication_assert_countries <- function(observed, expected, label) {
  if (!setequal(as.character(observed), as.character(expected))) {
    stop(label, " has an unexpected country panel. Missing: ",
         paste(setdiff(expected, observed), collapse = ", "), "; unexpected: ",
         paste(setdiff(observed, expected), collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

publication_assert_close <- function(a, b, label, tolerance = 1e-7) {
  if (length(a) != length(b) || any(!is.finite(a) | !is.finite(b)) ||
      any(abs(a - b) > tolerance * pmax(1, abs(a), abs(b))))
    stop(label, " differs between supplied fields or panels.", call. = FALSE)
  invisible(TRUE)
}

publication_pattern <- function(yll_change, yld_change, short = FALSE) {
  out <- rep("Unchanged component", length(yll_change))
  out[yll_change < 0 & yld_change > 0] <- "YLL decreased; YLD increased"
  out[yll_change > 0 & yld_change < 0] <- "YLL increased; YLD decreased"
  out[yll_change > 0 & yld_change > 0] <- if (short) "Both increased" else "YLL and YLD increased"
  out[yll_change < 0 & yld_change < 0] <- if (short) "Both decreased" else "YLL and YLD decreased"
  out
}

publication_prepare_master <- function(master, dictionary) {
  require_columns(dictionary, c("iso3", "country", "region"), "country dictionary")
  check_keys(dictionary, "iso3", "country dictionary")
  if (nrow(dictionary) != 39L || anyNA(dictionary[c("iso3", "country", "region")]))
    stop("The publication dictionary must contain 39 fully identified countries.", call. = FALSE)
  counts <- table(factor(dictionary$region, levels = c("Eastern Europe", "Northern Europe",
                                                      "Southern Europe", "Western Europe")))
  if (any(!dictionary$region %in% names(counts)) || !identical(as.integer(counts), c(9L, 10L, 13L, 7L)))
    stop("The publication regions require country counts 9, 10, 13 and 7.", call. = FALSE)
  require_columns(master, c("country", "region", "population_wb", "health_exp_pc_ppp_observed",
    "health_exp_pc_nominal_observed", "health_exp_pc_nominal_sensitivity", "gdp_pc_ppp_constant"),
    "publication master")
  publication_assert_countries(unique(master$iso3), dictionary$iso3, "Primary GBD analysis")
  if (!setequal(unique(master$sex), c("Both", "Female", "Male")) ||
      !setequal(unique(master$year), 2000:2022))
    stop("The publication master requires only Both/Female/Male and years 2000-2022.", call. = FALSE)
  if (anyNA(master[c("country", "region", "sex", "year")]))
    stop("Country, region, sex and year identifiers cannot be missing.", call. = FALSE)
  dictionary_rows <- dictionary[match(master$iso3, dictionary$iso3), ]
  if (any(master$country != dictionary_rows$country | master$region != dictionary_rows$region))
    stop("Master country names or regions differ from the declared dictionary.", call. = FALSE)
  check_rate_panel(master, years = 2000:2022, expected_sexes = c("Both", "Female", "Male"))
  if (nrow(master) != 39L * 3L * 23L)
    stop("Expected 2691 country-sex-year observations in the complete master.", call. = FALSE)
  check_numeric(master, c("prevalence_rate", "yll_rate", "yld_rate", "population_wb"),
                "publication master", positive = TRUE)
  context <- c("population_wb", "health_exp_pc_ppp_observed", "health_exp_pc_nominal_observed",
               "health_exp_pc_nominal_sensitivity", "gdp_pc_ppp_constant")
  check_numeric(master, context, "national context", allow_missing = TRUE, positive = TRUE)
  # Context is national, not sex-specific: all three rows must carry the same
  # observed value (including the same missingness) for a country and year.
  context_groups <- split(master[context], interaction(master$iso3, master$year, drop = TRUE))
  if (any(vapply(context_groups, function(x)
      any(vapply(x, function(z) length(unique(z)) != 1L, logical(1))), logical(1))))
    stop("National context values differ between sex rows for the same country-year.", call. = FALSE)
  nominal_2022 <- master[master$sex == "Both" & master$year == 2022, ]
  publication_assert_countries(nominal_2022$iso3[is.na(nominal_2022$health_exp_pc_nominal_observed)],
                               "UKR", "Missing observed nominal expenditure in 2022")
  ukr_2021 <- master$health_exp_pc_nominal_observed[master$iso3 == "UKR" & master$sex == "Both" & master$year == 2021]
  ukr_2022 <- nominal_2022$health_exp_pc_nominal_sensitivity[nominal_2022$iso3 == "UKR"]
  publication_assert_close(ukr_2021, ukr_2022, "Ukraine nominal 2021-to-2022 carry-forward")
  master$yll_yld_ratio <- master$yll_rate / master$yld_rate
  master$yld_share_dalys <- master$yld_rate / (master$yll_rate + master$yld_rate)
  master$yll_share_dalys <- 1 - master$yld_share_dalys
  master[order(master$iso3, master$sex, master$year), , drop = FALSE]
}

publication_annual_summaries <- function(master) {
  metrics <- c("incidence_rate", "prevalence_rate", "deaths_rate", "dalys_rate",
               "yll_rate", "yld_rate", "yll_yld_ratio", "yld_share_dalys")
  annual <- function(data) {
    data %>% dplyr::group_by(region, sex, year) %>% dplyr::summarise(
      n_countries = dplyr::n_distinct(iso3),
      dplyr::across(dplyr::all_of(metrics), mean), .groups = "drop")
  }
  europe <- master
  europe$region <- "Europe"
  annual <- dplyr::bind_rows(annual(europe), annual(master))
  dispersion <- master %>% dplyr::filter(sex == "Both") %>%
    tidyr::pivot_longer(dplyr::all_of(c("yll_rate", "yld_rate", "yll_yld_ratio")),
                        names_to = "metric", values_to = "value") %>%
    dplyr::group_by(year, metric) %>% dplyr::summarise(
      sd = stats::sd(value), iqr = stats::IQR(value), n_countries = dplyr::n_distinct(iso3),
      .groups = "drop")
  list(annual = as.data.frame(annual), dispersion = as.data.frame(dispersion))
}

publication_country_endpoints <- function(both) {
  metrics <- c("incidence_rate", "prevalence_rate", "deaths_rate", "dalys_rate", "yll_rate",
               "yld_rate", "yld_share_dalys", "yll_yld_ratio", "population_wb")
  out <- both %>% dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::select(iso3, country, region, year, dplyr::all_of(metrics)) %>%
    tidyr::pivot_wider(names_from = year, values_from = dplyr::all_of(metrics))
  out <- out %>% dplyr::mutate(
    yll_absolute_change = yll_rate_2022 - yll_rate_2000,
    yll_percent_change = 100 * (yll_rate_2022 / yll_rate_2000 - 1),
    yld_absolute_change = yld_rate_2022 - yld_rate_2000,
    yld_percent_change = 100 * (yld_rate_2022 / yld_rate_2000 - 1),
    ratio_absolute_change = yll_yld_ratio_2022 - yll_yld_ratio_2000,
    ratio_percent_change = 100 * (yll_yld_ratio_2022 / yll_yld_ratio_2000 - 1),
    yld_share_absolute_change = yld_share_dalys_2022 - yld_share_dalys_2000,
    component_pattern = publication_pattern(yll_absolute_change, yld_absolute_change))
  as.data.frame(out)
}

publication_europe_endpoints <- function(both) {
  fields <- c("incidence_rate", "prevalence_rate", "deaths_rate", "dalys_rate", "yll_rate", "yld_rate")
  labels <- c("Age-standardised incidence rate", "Age-standardised prevalence rate",
              "Age-standardised mortality rate", "Age-standardised DALY rate",
              "Age-standardised YLL rate", "Age-standardised YLD rate")
  rows <- list()
  for (scheme in c("Equal-country mean", "Population-weighted")) {
    endpoint <- lapply(c(2000, 2022), function(year) {
      d <- both[both$year == year, ]
      w <- if (scheme == "Equal-country mean") rep(1, nrow(d)) else d$population_wb
      rates <- vapply(d[fields], stats::weighted.mean, numeric(1), w = w)
      composition <- if (scheme == "Equal-country mean") {
        c(mean(d$yld_share_dalys), mean(d$yll_yld_ratio))
      } else c(rates[["yld_rate"]] / (rates[["yll_rate"]] + rates[["yld_rate"]]),
               rates[["yll_rate"]] / rates[["yld_rate"]])
      c(rates, composition)
    })
    composition_labels <- if (scheme == "Equal-country mean")
      c("Mean country-level YLD share of DALYs", "Mean country-level YLL:YLD ratio") else
      c("Aggregate YLD share of DALYs", "Ratio of population-weighted mean country rates")
    a <- endpoint[[1]]; b <- endpoint[[2]]
    rows[[scheme]] <- data.frame(estimand = scheme, measure = c(labels, composition_labels),
      value_2000 = unname(a), value_2022 = unname(b), absolute_change = unname(b - a),
      percent_change = unname(100 * (b / a - 1)))
  }
  dplyr::bind_rows(rows)
}

publication_regional_endpoints <- function(annual) {
  fields <- c("n_countries", "incidence_rate", "prevalence_rate", "deaths_rate", "yll_rate", "yld_rate",
              "mean_country_yld_share", "mean_country_yll_yld_ratio")
  out <- annual %>% dplyr::filter(region != "Europe", sex == "Both", year %in% c(2000, 2022)) %>%
    dplyr::rename(mean_country_yld_share = yld_share_dalys, mean_country_yll_yld_ratio = yll_yld_ratio) %>%
    dplyr::select(region, year, dplyr::all_of(fields)) %>%
    tidyr::pivot_wider(names_from = year, values_from = dplyr::all_of(fields)) %>%
    dplyr::mutate(
      yll_absolute_change = yll_rate_2022 - yll_rate_2000,
      yll_percent_change = 100 * (yll_rate_2022 / yll_rate_2000 - 1),
      yld_absolute_change = yld_rate_2022 - yld_rate_2000,
      yld_percent_change = 100 * (yld_rate_2022 / yld_rate_2000 - 1),
      yld_share_absolute_change = mean_country_yld_share_2022 - mean_country_yld_share_2000,
      ratio_absolute_change = mean_country_yll_yld_ratio_2022 - mean_country_yll_yld_ratio_2000,
      ratio_percent_change = 100 * (mean_country_yll_yld_ratio_2022 / mean_country_yll_yld_ratio_2000 - 1))
  as.data.frame(out)
}

publication_group_outputs <- function(master, expected_iso3) {
  baseline <- expenditure_groups(master, grouping = "baseline")
  full <- expenditure_groups(master, grouping = "full_period")
  publication_assert_countries(baseline$assignment$iso3, setdiff(expected_iso3, "MNE"),
                               "Baseline observed PPP groups")
  publication_assert_countries(full$assignment$iso3, setdiff(expected_iso3, c("MNE", "UKR")),
                               "Complete-period observed PPP groups")
  if (!identical(as.integer(table(baseline$assignment$tertile)), c(13L, 13L, 12L)))
    stop("Baseline expenditure group sizes are not 13, 13 and 12.", call. = FALSE)
  endpoint <- baseline$trajectories %>% dplyr::filter(year %in% c(2000, 2022)) %>%
    dplyr::select(group, outcome, n_countries, year, mean_rate) %>%
    tidyr::pivot_wider(names_from = year, values_from = mean_rate, names_prefix = "rate_") %>%
    dplyr::mutate(percent_change = 100 * (rate_2022 / rate_2000 - 1))
  patterns <- master %>% dplyr::filter(sex == "Both", year %in% c(2000, 2022)) %>%
    dplyr::inner_join(baseline$assignment %>% dplyr::select(iso3, group), by = "iso3") %>%
    dplyr::select(iso3, group, year, yll_rate, yld_rate) %>%
    tidyr::pivot_wider(names_from = year, values_from = c(yll_rate, yld_rate)) %>%
    dplyr::mutate(pattern = publication_pattern(yll_rate_2022 - yll_rate_2000,
                                                yld_rate_2022 - yld_rate_2000, short = TRUE))
  counts <- patterns %>% dplyr::count(group, pattern, name = "n_countries")
  list(
    expenditure_baseline_tertile_coverage = baseline$coverage,
    expenditure_baseline_tertile_assignment = baseline$assignment,
    expenditure_baseline_tertile_trajectories = baseline$trajectories,
    expenditure_baseline_tertile_endpoint_changes = endpoint,
    expenditure_baseline_country_patterns = patterns,
    expenditure_baseline_tertile_pattern_counts = counts,
    expenditure_tertile_coverage = full$coverage,
    expenditure_tertile_assignment = full$assignment,
    expenditure_tertile_trajectories = full$trajectories)
}

publication_hc3_tidy <- function(fit, model = NULL) {
  if (fit$rank != length(stats::coef(fit)) || any(!is.finite(stats::coef(fit))))
    stop("Regression design is not full rank.", call. = FALSE)
  V <- sandwich::vcovHC(fit, type = "HC3")
  se <- sqrt(diag(V)); b <- stats::coef(fit); df <- stats::df.residual(fit)
  if (df <= 0 || any(!is.finite(se) | se <= 0))
    stop("Regression has invalid HC3 variances or residual degrees of freedom.", call. = FALSE)
  t <- b / se; critical <- stats::qt(.975, df = df)
  out <- data.frame(term = names(b), estimate = unname(b), std_error = unname(se),
    statistic = unname(t), p_value = 2 * stats::pt(-abs(unname(t)), df = df),
    conf_low = unname(b - critical * se), conf_high = unname(b + critical * se),
    row.names = NULL)
  if (!is.null(model)) out$model <- model
  out
}

publication_expenditure_models <- function(both, dictionary) {
  d <- both[both$year == 2022 & !is.na(both$health_exp_pc_ppp_observed), ]
  publication_assert_countries(d$iso3, setdiff(dictionary$iso3, "UKR"), "2022 observed PPP analysis")
  d$region <- factor(d$region, levels = c("Eastern Europe", "Northern Europe", "Southern Europe", "Western Europe"))
  d$health_exp_pc_ppp <- d$health_exp_pc_ppp_observed
  d$log_health_exp_pc_ppp <- log(d$health_exp_pc_ppp)
  d$log_yll_yld_ratio <- log(d$yll_yld_ratio)
  forms <- list(
    "Unadjusted ratio model" = yll_yld_ratio ~ log_health_exp_pc_ppp,
    "Region-adjusted ratio model" = yll_yld_ratio ~ log_health_exp_pc_ppp + region,
    "Region-adjusted log-ratio model" = log_yll_yld_ratio ~ log_health_exp_pc_ppp + region)
  fits <- lapply(forms, function(f) stats::lm(f, data = d, na.action = stats::na.fail))
  regression <- dplyr::bind_rows(lapply(names(fits), function(name) publication_hc3_tidy(fits[[name]], name)))
  fit_summary <- dplyr::bind_rows(lapply(names(fits), function(name) {
    s <- summary(fits[[name]])
    data.frame(model = name, n_countries = nrow(d), r_squared = s$r.squared,
               adjusted_r_squared = s$adj.r.squared)
  }))
  correlations <- data.frame(n_countries = nrow(d),
    pearson_r = stats::cor(d$log_health_exp_pc_ppp, d$yll_yld_ratio),
    spearman_rho = stats::cor(d$health_exp_pc_ppp, d$yll_yld_ratio, method = "spearman"))
  adjusted <- fits[["Region-adjusted ratio model"]]
  influence <- d[c("iso3", "country", "region", "health_exp_pc_ppp", "log_health_exp_pc_ppp", "yll_yld_ratio")]
  influence$fitted <- stats::fitted(adjusted)
  influence$residual <- stats::residuals(adjusted)
  influence$standardised_residual <- stats::rstandard(adjusted)
  influence$leverage <- stats::hatvalues(adjusted)
  influence$cooks_distance <- stats::cooks.distance(adjusted)
  influence <- influence[order(-influence$cooks_distance), ]
  deletion <- dplyr::bind_rows(lapply(seq_len(nrow(d)), function(i) {
    fit <- stats::lm(forms[["Region-adjusted ratio model"]], data = d[-i, ], na.action = stats::na.fail)
    out <- publication_hc3_tidy(fit)
    out <- out[out$term == "log_health_exp_pc_ppp", ]
    out$dropped_iso3 <- d$iso3[i]; out$dropped_country <- d$country[i]; out$n_countries <- nrow(d) - 1L
    out
  }))
  component <- dplyr::bind_rows(lapply(c("yll_rate", "yld_rate", "incidence_rate", "prevalence_rate", "yll_yld_ratio"),
    function(outcome) {
      check_numeric(d, outcome, "log-outcome model", positive = TRUE)
      fit <- stats::lm(stats::as.formula(paste0("log(", outcome, ") ~ log_health_exp_pc_ppp + region")),
                       data = d, na.action = stats::na.fail)
      a <- publication_hc3_tidy(fit)
      a <- a[a$term == "log_health_exp_pc_ppp", ]
      data.frame(outcome = outcome, n_countries = nrow(d), estimate = a$estimate,
                 conf_low = a$conf_low, conf_high = a$conf_high,
                 scope = "Region-adjusted log-outcome model; HC3 t interval conditional on GBD point estimates")
    }))
  publication_assert_close(component$estimate[component$outcome == "yll_yld_ratio"],
    component$estimate[component$outcome == "yll_rate"] - component$estimate[component$outcome == "yld_rate"],
    "Log-ratio coefficient and the difference of matched component coefficients")
  # Figure ribbon is a confidence interval for the fitted mean from the same
  # unadjusted model and HC3 covariance, not an individual-country prediction interval.
  unadjusted <- fits[["Unadjusted ratio model"]]
  prediction <- data.frame(expenditure_ppp = exp(seq(min(d$log_health_exp_pc_ppp),
                                                     max(d$log_health_exp_pc_ppp), length.out = 200)))
  X <- cbind(1, log(prediction$expenditure_ppp))
  V <- sandwich::vcovHC(unadjusted, type = "HC3")
  prediction$fitted <- as.numeric(X %*% stats::coef(unadjusted))
  se <- sqrt(rowSums((X %*% V) * X)); q <- stats::qt(.975, stats::df.residual(unadjusted))
  prediction$conf_low <- prediction$fitted - q * se
  prediction$conf_high <- prediction$fitted + q * se
  economic <- both[both$year == 2022, ]
  economic$region <- factor(economic$region, levels = levels(d$region))
  check_numeric(economic, c("health_exp_pc_nominal_sensitivity", "gdp_pc_ppp_constant"),
                "2022 alternative economic exposures", positive = TRUE)
  economic$log_health_exp_pc_nominal_sensitivity <- log(economic$health_exp_pc_nominal_sensitivity)
  economic$log_gdp_pc_ppp <- log(economic$gdp_pc_ppp_constant)
  nominal <- publication_hc3_tidy(stats::lm(yll_yld_ratio ~ log_health_exp_pc_nominal_sensitivity + region,
    data = economic, na.action = stats::na.fail), "Region-adjusted nominal expenditure sensitivity")
  gdp <- publication_hc3_tidy(stats::lm(yll_yld_ratio ~ log_gdp_pc_ppp + region,
    data = economic, na.action = stats::na.fail), "Region-adjusted GDP PPP sensitivity")
  nominal$n_countries <- nrow(economic); nominal$status <- "Estimated"
  gdp$n_countries <- nrow(economic); gdp$status <- "Estimated"
  # Export a clearly labelled transformed table; original natural-log coefficient
  # tables are retained unchanged for compatibility and audit.
  transformed <- component
  transformed$percent_difference_per_doubling <- 100 * expm1(transformed$estimate * log(2))
  transformed$conf_low_percent_per_doubling <- 100 * expm1(transformed$conf_low * log(2))
  transformed$conf_high_percent_per_doubling <- 100 * expm1(transformed$conf_high * log(2))
  list(
    table_s6_health_expenditure_correlations_2022 = correlations,
    table_s7_health_expenditure_regression_results_2022 = regression,
    table_s8_health_expenditure_model_fit = fit_summary,
    table_s9_health_expenditure_influence_diagnostics = influence,
    table_s10_health_expenditure_leave_one_country_out = deletion,
    table_s11_nominal_health_expenditure_sensitivity = nominal,
    table_s12_gdp_per_capita_ppp_sensitivity = gdp,
    expenditure_component_associations = component,
    expenditure_component_per_doubling = transformed,
    expenditure_ratio_prediction = prediction)
}

publication_sensitivities <- function(master, annual) {
  both <- master[master$sex == "Both", ]
  aggregation <- summarise_burden_aggregation(both)
  estimand <- aggregation[c("year", "estimand", "n_countries", "reference_year", "yll_rate", "yld_rate",
                           "mean_country_yld_share", "mean_country_yll_yld_ratio")]
  names(estimand)[7:8] <- c("yld_share_dalys", "yll_yld_ratio")
  estimand$estimand[estimand$estimand == "Fixed baseline population weights"] <- "Fixed 2000 population weights"
  fields <- c("n_countries", "yll_rate", "yld_rate", "yld_share_dalys", "yll_yld_ratio")
  sex <- annual %>% dplyr::filter(region == "Europe", sex != "Both", year %in% c(2000, 2022)) %>%
    dplyr::select(sex, year, dplyr::all_of(fields)) %>%
    tidyr::pivot_wider(names_from = year, values_from = dplyr::all_of(fields)) %>%
    dplyr::mutate(yll_percent_change = 100 * (yll_rate_2022 / yll_rate_2000 - 1),
      yld_percent_change = 100 * (yld_rate_2022 / yld_rate_2000 - 1),
      ratio_percent_change = 100 * (yll_yld_ratio_2022 / yll_yld_ratio_2000 - 1))
  paired <- paired_country_endpoints(master,
    c("prevalence_rate", "yll_rate", "yld_rate", "yld_share_dalys", "yll_yld_ratio"))
  paired$summary$absolute_change_percentage_points <- ifelse(
    paired$summary$metric == "yld_share_dalys", 100 * paired$summary$absolute_change, NA_real_)
  # Preserve each deletion estimate in addition to the ranges reported in the
  # retained summary. The omitted country is removed from both endpoint means.
  deletions <- dplyr::bind_rows(lapply(split(paired$country,
      interaction(paired$country$metric, paired$country$sex, drop = TRUE)), function(d) {
    dplyr::bind_rows(lapply(c("All included countries", sort(unique(d$region))), function(group) {
      a <- if (group == "All included countries") d else d[d$region == group, ]
      data.frame(metric = a$metric[1], sex = a$sex[1], group = group,
        dropped_iso3 = a$iso3, dropped_country = a$country, n_countries = nrow(a) - 1L,
        percent_change = vapply(seq_len(nrow(a)), function(i)
          100 * (mean(a$value_last[-i]) / mean(a$value_first[-i]) - 1), numeric(1)))
    }))
  }))
  period_metrics <- c("incidence_rate", "prevalence_rate", "deaths_rate", "yll_rate", "yld_rate",
                      "yll_yld_ratio", "yld_share_dalys")
  periods <- dplyr::bind_rows(period_comparisons(both, period_metrics, weighted = FALSE),
                              period_comparisons(both, period_metrics, weighted = TRUE))
  list(table_burden_aggregation_sensitivity = aggregation,
       table_estimand_sensitivity_trajectories = estimand,
       table_s13_sex_specific_component_summary_2000_2022 = sex,
       paired_country_endpoint_changes = paired$country,
       fixed_panel_endpoint_summary = paired$summary,
       country_deletion_endpoint_changes = deletions,
       period_comparisons = periods)
}

publication_clustered_models <- function(master) {
  specifications <- data.frame(spline_df = c(2L, 3L, 4L, 3L), sex_specific = c(FALSE, FALSE, FALSE, TRUE))
  rows <- series <- patterns <- list()
  for (outcome in c("yll_rate", "yld_rate", "yll_yld_ratio")) {
    for (i in seq_len(nrow(specifications))) {
      model <- fit_country_fixed_spline(master, outcome, specifications$spline_df[i], specifications$sex_specific[i])
      rows[[length(rows) + 1L]] <- country_clustered_changes(model)
      diagnostic <- country_spline_diagnostics(model)
      for (type in c("series", "year_patterns")) {
        diagnostic[[type]]$outcome <- outcome
        diagnostic[[type]]$spline_df <- specifications$spline_df[i]
        diagnostic[[type]]$trend_assumption <- if (specifications$sex_specific[i])
          "Separate region-sex trends" else "Common sex trend within region"
      }
      series[[length(series) + 1L]] <- diagnostic$series
      patterns[[length(patterns) + 1L]] <- diagnostic$year_patterns
    }
  }
  list(country_clustered_endpoint_changes = dplyr::bind_rows(rows),
       country_clustered_series_diagnostics = dplyr::bind_rows(series),
       country_clustered_residual_year_patterns = dplyr::bind_rows(patterns))
}

publication_comparators <- function(comparators, master, dictionary) {
  require_columns(comparators, c("iso3", "country", "region", "sex", "year", "cause", "yll_rate", "yld_rate"),
                  "comparator panel")
  comparators <- comparators[comparators$sex == "Both", ]
  expected <- setdiff(dictionary$iso3, "ROU")
  mm <- master[master$sex == "Both" & master$iso3 %in% expected,
               c("iso3", "country", "region", "sex", "year", "yll_rate", "yld_rate")]
  mm$cause <- "Multiple myeloma"
  if (!"Multiple myeloma" %in% comparators$cause) comparators <- dplyr::bind_rows(comparators, mm)
  causes <- c("Chronic myeloid leukaemia", "Multiple myeloma", "Pancreatic cancer")
  if (!setequal(unique(comparators$cause), causes))
    stop("Comparator causes must be the three documented diseases.", call. = FALSE)
  for (cause in causes) {
    d <- comparators[comparators$cause == cause, ]
    publication_assert_countries(d$iso3, expected, paste(cause, "common comparator panel"))
    check_complete_panel(d, keys = "iso3", years = 2000:2022, label = paste(cause, "comparator"))
    check_numeric(d, c("yll_rate", "yld_rate"), paste(cause, "comparator"), positive = TRUE)
    j <- match(d$iso3, dictionary$iso3)
    if (anyNA(d[c("country", "region")]) || any(d$country != dictionary$country[j] | d$region != dictionary$region[j]))
      stop("Comparator country names or regions differ from the dictionary.", call. = FALSE)
  }
  provided <- comparators[comparators$cause == "Multiple myeloma", ]
  j <- match(paste(mm$iso3, mm$year), paste(provided$iso3, provided$year))
  publication_assert_close(mm$yll_rate, provided$yll_rate[j], "Common-panel MM YLL")
  publication_assert_close(mm$yld_rate, provided$yld_rate[j], "Common-panel MM YLD")
  comparators$yll_yld_ratio <- comparators$yll_rate / comparators$yld_rate
  comparators$yld_share_dalys <- comparators$yld_rate / (comparators$yll_rate + comparators$yld_rate)
  annual <- comparators %>% dplyr::group_by(cause, year) %>% dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3), dplyr::across(dplyr::all_of(c("yll_rate", "yld_rate", "yll_yld_ratio", "yld_share_dalys")), mean),
    .groups = "drop")
  out <- annual %>% dplyr::filter(year %in% c(2000, 2022)) %>%
    tidyr::pivot_wider(names_from = year, values_from = c(n_countries, yll_rate, yld_rate, yll_yld_ratio, yld_share_dalys)) %>%
    dplyr::mutate(yll_percent_change = 100 * (yll_rate_2022 / yll_rate_2000 - 1),
      yld_percent_change = 100 * (yld_rate_2022 / yld_rate_2000 - 1),
      ratio_percent_change = 100 * (yll_yld_ratio_2022 / yll_yld_ratio_2000 - 1),
      yld_share_absolute_change = yld_share_dalys_2022 - yld_share_dalys_2000)
  list(table_s5_comparator_disease_burden_summary_2000_2022 = out, annual_comparator_summary = annual)
}

publication_nordic <- function(nordic) {
  nordic <- validate_duration_prevalence(nordic)
  require_columns(nordic, "asr_european2013_per100000", "Nordic publication panel")
  publication_assert_countries(nordic$iso3, c("DNK", "FIN", "ISL", "NOR", "SWE"), "Nordic analysis")
  expected_dates <- paste0(2000:2022, "-12-31")
  if (nrow(nordic) != 5L * 3L * 23L * 4L ||
      any(nordic$source_family != "NORDCAN" | as.character(nordic$source_version) != "9.6" |
          nordic$case_definition != "ICD-10 C90" | nordic$age_group != "All ages" |
          nordic$coverage != "National" | nordic$population_basis != "Resident population") ||
      !setequal(nordic$index_date, expected_dates) ||
      !setequal(nordic$duration_years, c(1, 3, 5, 10)))
    stop("Nordic data do not match the documented release, population, durations or 2000-2022 panel.", call. = FALSE)
  check_keys(nordic, c("iso3", "sex", "index_date", "duration_years"), "Nordic publication panel")
  for (iso in unique(nordic$iso3)) for (sex in c("Both", "Female", "Male")) {
    d <- nordic[nordic$iso3 == iso & nordic$sex == sex, ]
    if (nrow(d) != 23L * 4L || !setequal(d$index_date, expected_dates))
      stop("Nordic country-sex series is incomplete: ", iso, " ", sex, call. = FALSE)
  }
  windows <- duration_prevalence_windows(nordic)
  changes <- compare_duration_dates(windows, "2000-12-31", "2022-12-31")
  selected <- changes[changes$sex == "Both" & changes$duration_start_years == 5 & changes$duration_end_years == 10, ]
  list(source_duration_counts = nordic, annual_disjoint_duration_windows = windows,
       matched_2000_2022_changes = changes, five_to_ten_year_both_sex_changes = selected)
}

publication_external <- function(external, master, dictionary) {
  require_columns(external, c("source_pair", "metric", "iso3", "country", "region", "year", "gbd_value", "external_value"),
                  "external source comparisons")
  check_keys(external, c("source_pair", "metric", "iso3", "year"), "external source comparisons")
  check_numeric(external, c("gbd_value", "external_value"), "external rates", positive = TRUE)
  specifications <- data.frame(
    source_pair = c("GBD 2022 and GLOBOCAN 2022", "GBD 2022 and GLOBOCAN 2022", "GBD 2020 and ECIS 2020"),
    metric = c("Incidence", "Mortality", "Prevalence"), year = c(2022, 2022, 2020),
    n_countries = c(39L, 39L, 30L), master_field = c("incidence_rate", "deaths_rate", "prevalence_rate"))
  expected_groups <- paste(specifications$source_pair, specifications$metric, specifications$year)
  if (!setequal(unique(paste(external$source_pair, external$metric, external$year)), expected_groups))
    stop("External comparisons require exactly the documented three source-measure-year groups.", call. = FALSE)
  rows <- lapply(seq_len(nrow(specifications)), function(i) {
    s <- specifications[i, ]; d <- external[external$source_pair == s$source_pair & external$metric == s$metric & external$year == s$year, ]
    if (nrow(d) != s$n_countries || any(!d$iso3 %in% dictionary$iso3))
      stop("Unexpected paired sample for ", s$metric, ".", call. = FALSE)
    if (s$n_countries == 39L) publication_assert_countries(d$iso3, dictionary$iso3, s$source_pair)
    if (s$metric == "Prevalence" && "GBR" %in% d$iso3)
      stop("A UK national ECIS age-standardised rate is not available in the retained comparison.", call. = FALSE)
    m <- master[master$sex == "Both" & master$year == s$year, ]
    j <- match(d$iso3, m$iso3)
    publication_assert_close(d$gbd_value, m[[s$master_field]][j], paste(s$metric, "external matched GBD values"))
    if (anyNA(d[c("country", "region")]) || any(d$country != m$country[j] | d$region != m$region[j]))
      stop("External comparison identifiers differ from the primary dictionary.", call. = FALSE)
    data.frame(source_pair = s$source_pair, metric = s$metric, agreement_assessed = FALSE,
      comparison_note = "Cross-country association of source-specific estimates; agreement in absolute values was not assessed",
      n_countries = nrow(d), pearson_r = stats::cor(d$gbd_value, d$external_value),
      spearman_rho = stats::cor(d$gbd_value, d$external_value, method = "spearman"),
      mean_difference = NA_real_, median_absolute_difference = NA_real_, median_ratio = NA_real_,
      regression_intercept = NA_real_, regression_slope = NA_real_)
  })
  pairs <- external
  pairs$source_pair <- ifelse(pairs$metric == "Prevalence", "GBD vs ECIS", "GBD vs GLOBOCAN")
  names(pairs)[names(pairs) == "gbd_value"] <- "gbd_rate"
  names(pairs)[names(pairs) == "external_value"] <- "external_rate"
  predictions <- dplyr::bind_rows(lapply(split(pairs, pairs$metric), function(d) {
    fit <- stats::lm(external_rate ~ gbd_rate, data = d, na.action = stats::na.fail)
    out <- data.frame(metric = d$metric[1], source_pair = d$source_pair[1],
      gbd_rate = seq(min(d$gbd_rate), max(d$gbd_rate), length.out = 200))
    out$fitted <- as.numeric(stats::predict(fit, newdata = out))
    out
  }))
  list(table_s17_cross_source_comparison_statistics = dplyr::bind_rows(rows),
       external_comparison_pairs = pairs, external_comparison_prediction = predictions)
}

publication_coverage <- function(both, dictionary, external, source_coverage = NULL) {
  yes_no <- function(x) ifelse(is.na(x), NA_character_, ifelse(x, "Yes", "No"))
  rows <- lapply(seq_len(nrow(dictionary)), function(i) {
    d <- both[both$iso3 == dictionary$iso3[i], ]; d <- d[order(d$year), ]
    endpoint <- d[d$year == 2022, ]; baseline <- d[d$year == 2000, ]
    available <- function(field) any(!is.na(d[[field]]))
    complete <- function(field) all(!is.na(d[[field]]))
    source_available <- function(metric) any(external$iso3 == dictionary$iso3[i] & external$metric == metric)
    imputed <- is.na(d$health_exp_pc_nominal_observed) & !is.na(d$health_exp_pc_nominal_sensitivity)
    changed <- !is.na(d$health_exp_pc_nominal_observed) & !is.na(d$health_exp_pc_nominal_sensitivity) &
      d$health_exp_pc_nominal_observed != d$health_exp_pc_nominal_sensitivity
    if (any(changed)) stop("Nominal sensitivity values overwrite observed data for ", dictionary$iso3[i], call. = FALSE)
    data.frame(country = dictionary$country[i], iso3 = dictionary$iso3[i], region = dictionary$region[i],
      gbd_first_year = min(d$year), gbd_last_year = max(d$year), gbd_n_years = nrow(d),
      gbd_complete_2000_2022 = "Yes", included_in_primary_gbd_analysis = "Yes",
      globocan_2022_available = yes_no(source_available("Incidence") & source_available("Mortality")),
      globocan_incidence_2022_available = yes_no(source_available("Incidence")),
      globocan_mortality_2022_available = yes_no(source_available("Mortality")),
      ecis_prevalence_2020_available = if (source_available("Prevalence")) "Yes" else NA_character_,
      ecis_prevalence_asr_2020_available = yes_no(source_available("Prevalence")),
      ecis_historical_large_available = NA_character_, ecis_historical_large_first_year = NA_integer_,
      ecis_historical_large_last_year = NA_integer_, ecis_age_specific_available = NA_character_,
      ecis_age_specific_first_year = NA_integer_, ecis_age_specific_last_year = NA_integer_,
      health_exp_ppp_available = yes_no(available("health_exp_pc_ppp_observed")),
      health_exp_ppp_complete_2000_2022 = yes_no(complete("health_exp_pc_ppp_observed")),
      health_exp_nominal_available = yes_no(available("health_exp_pc_nominal_observed")),
      health_exp_nominal_complete_2000_2022 = yes_no(complete("health_exp_pc_nominal_observed")),
      health_exp_nominal_sensitivity_complete_2000_2022 = yes_no(complete("health_exp_pc_nominal_sensitivity")),
      population_available = yes_no(available("population_wb")), population_complete_2000_2022 = yes_no(complete("population_wb")),
      gdp_available = yes_no(available("gdp_pc_ppp_constant")), gdp_complete_2000_2022 = yes_no(complete("gdp_pc_ppp_constant")),
      health_exp_pc_ppp_2022 = endpoint$health_exp_pc_ppp_observed,
      health_exp_pc_nominal_2022 = endpoint$health_exp_pc_nominal_observed,
      health_exp_pc_nominal_sensitivity_2022 = endpoint$health_exp_pc_nominal_sensitivity,
      gdp_pc_ppp_constant_2022 = endpoint$gdp_pc_ppp_constant, population_2022 = endpoint$population_wb,
      any_nominal_health_exp_imputation = yes_no(any(imputed)),
      notes = if (dictionary$iso3[i] == "MNE") "Excluded from baseline PPP groups: observed 2000 value unavailable" else
        if (dictionary$iso3[i] == "UKR") "Excluded from 2022 PPP model: observed 2022 value unavailable" else "",
      health_exp_pc_ppp_2000 = baseline$health_exp_pc_ppp_observed,
      baseline_ppp_eligible = !is.na(baseline$health_exp_pc_ppp_observed),
      cross_sectional_ppp_2022_eligible = !is.na(endpoint$health_exp_pc_ppp_observed),
      complete_period_ppp_eligible = complete("health_exp_pc_ppp_observed"))
  })
  out <- dplyr::bind_rows(rows)
  # The original source-coverage record can include archival inputs that are
  # not necessary for the final analysis and have not been recovered in full.
  # Keep its historical availability separate from availability in this build.
  coverage_fields <- c("ecis_prevalence_2020_available", "ecis_prevalence_asr_2020_available",
    "ecis_historical_large_available", "ecis_historical_large_first_year", "ecis_historical_large_last_year",
    "ecis_age_specific_available", "ecis_age_specific_first_year", "ecis_age_specific_last_year",
    "health_exp_ppp_available", "health_exp_ppp_complete_2000_2022", "health_exp_nominal_available",
    "health_exp_nominal_complete_2000_2022", "health_exp_nominal_sensitivity_complete_2000_2022",
    "population_available", "population_complete_2000_2022", "gdp_available", "gdp_complete_2000_2022",
    "any_nominal_health_exp_imputation")
  for (field in coverage_fields) out[[paste0("recovered_", field)]] <- out[[field]]
  out$availability_scope <- "Availability in the normalized inputs for this build"
  if (!is.null(source_coverage)) {
    check_keys(source_coverage, "iso3", "retained source coverage")
    publication_assert_countries(source_coverage$iso3, dictionary$iso3, "Retained source coverage")
    j <- match(out$iso3, source_coverage$iso3)
    # Any retained national endpoint value must agree with the recovered input
    # before the metadata is allowed to supply its original coverage fields.
    numeric_fields <- intersect(c("health_exp_pc_ppp_2022", "health_exp_pc_nominal_2022",
      "health_exp_pc_nominal_sensitivity_2022", "gdp_pc_ppp_constant_2022", "population_2022"),
      names(source_coverage))
    for (field in numeric_fields) {
      a <- out[[field]]; b <- source_coverage[[field]][j]
      if (!identical(is.na(a), is.na(b))) stop("Retained and recovered missingness differs for ", field, call. = FALSE)
      valid <- !is.na(a)
      publication_assert_close(a[valid], b[valid], paste("Retained coverage", field))
    }
    for (field in intersect(coverage_fields, names(source_coverage))) out[[field]] <- source_coverage[[field]][j]
    out$availability_scope <- "Original coverage from retained record; recovered_* fields describe this build"
  }
  out
}

publication_write_results <- function(results, output_dir, run_clustered) {
  if (!is.character(output_dir) || length(output_dir) != 1L || !nzchar(output_dir))
    stop("Supply one output directory.", call. = FALSE)
  if (anyDuplicated(names(results))) stop("Duplicated result export names.", call. = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  # Complete all numerical computations before touching the output directory.
  # Each CSV is staged beside its target and then renamed. A final completion
  # manifest identifies exactly this run's products; it is not a publication ID map.
  manifest <- lapply(names(results), function(name) {
    out <- as.data.frame(results[[name]])
    target <- file.path(output_dir, paste0(name, ".csv"))
    temp <- tempfile(pattern = paste0(".", name, "_"), tmpdir = output_dir)
    utils::write.csv(out, temp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    if (!file.rename(temp, target)) {
      if (!file.copy(temp, target, overwrite = TRUE)) stop("Could not export ", target, call. = FALSE)
      unlink(temp)
    }
    data.frame(file = basename(target), rows = nrow(out), columns = ncol(out),
      md5 = unname(tools::md5sum(target)), analysis_scope = if (run_clustered) "Complete publication analysis" else
        "Partial validation run: clustered models omitted")
  })
  utils::write.csv(dplyr::bind_rows(manifest), file.path(output_dir, "analysis_output_manifest.csv"),
                   row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(results)
}

# Complete publication analysis. All four data inputs are required; NULL defaults
# produce a useful error instead of silently presenting an incomplete reproduction.
# Supply normalized data frames; no downloads, imputation or file discovery occur here.
analyse_publication <- function(master, dictionary, comparators = NULL, nordic = NULL,
                                external = NULL, output_dir = "outputs/analysis", run_clustered = TRUE,
                                source_coverage = NULL) {
  if (length(run_clustered) != 1L || !is.logical(run_clustered) || is.na(run_clustered))
    stop("run_clustered must be TRUE or FALSE.", call. = FALSE)
  packages <- publication_require_packages(run_clustered)
  for (name in c("comparators", "nordic", "external")) {
    if (is.null(get(name))) stop("The complete publication analysis requires the ", name, " input.", call. = FALSE)
  }
  # Archived modules use %>%; bind it in their source environment without
  # attaching packages or changing package search order.
  assign("%>%", getExportedValue("dplyr", "%>%"), envir = environment(analyse_publication))
  master <- publication_prepare_master(master, dictionary)
  both <- master[master$sex == "Both", ]
  annual <- publication_annual_summaries(master)
  country <- publication_country_endpoints(both)
  counts <- country %>% dplyr::count(component_pattern, name = "n_countries") %>%
    dplyr::mutate(percent_countries = 100 * n_countries / nrow(country)) %>% dplyr::arrange(dplyr::desc(n_countries))
  external_results <- publication_external(external, master, dictionary)
  result <- list(
    table_s1_country_inclusion_source_availability = publication_coverage(both, dictionary, external, source_coverage),
    table_s2_european_burden_estimates_2000_2022 = publication_europe_endpoints(both),
    table_s3_regional_yll_yld_summary_2000_2022 = publication_regional_endpoints(annual$annual),
    table_s4_country_component_changes_2000_2022 = country,
    table_country_component_pattern_counts = counts,
    annual_burden_summary = annual$annual,
    annual_dispersion = annual$dispersion)
  result <- c(result, publication_group_outputs(master, dictionary$iso3),
              publication_expenditure_models(both, dictionary), publication_sensitivities(master, annual$annual),
              publication_comparators(comparators, master, dictionary), publication_nordic(nordic), external_results)
  if (run_clustered) result <- c(result, publication_clustered_models(master))
  result$analysis_run_metadata <- data.frame(
    item = c("R", packages, "run_time_utc", "clustered_models_executed", "source_uncertainty_propagated"),
    value = c(as.character(getRversion()), vapply(packages, function(x) as.character(utils::packageVersion(x)), character(1)),
              format(Sys.time(), tz = "UTC", usetz = TRUE), as.character(run_clustered), "FALSE"))
  publication_write_results(result, output_dir, run_clustered)
  invisible(result)
}

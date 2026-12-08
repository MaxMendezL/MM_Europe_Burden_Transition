# Publication table data and presentation mappings.
# Numerical inputs are completed analysis CSVs; these functions do not fit models.
# Supplementary displays follow the user-supplied Supplementary Material.pdf.
# Full numerical records are kept even when the displayed table is a subset.

.pub_tm <- c(incidence_rate = "Incidence", prevalence_rate = "Prevalence",
  deaths_rate = "Mortality", dalys_rate = "DALYs", yll_rate = "YLL",
  yld_rate = "YLD", yll_yld_ratio = "YLL:YLD ratio", yld_share_dalys = "YLD share (%)")
.pub_tgroups <- c("Lower expenditure", "Middle expenditure", "Higher expenditure")
.pub_tweights <- c("Equal-country mean", "Population-weighted", "Fixed baseline population weights")
.pub_tweight_labels <- c("Equal-country", "Annual population", "Population fixed at 2000")
.pub_tnordics <- c("Denmark", "Finland", "Iceland", "Norway", "Sweden")
.pub_td <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
.pub_tlabel <- function(x, mapping = .pub_tm) {
  out <- unname(mapping[as.character(x)])
  if (anyNA(out)) stop("Unknown publication table label: ", paste(unique(x[is.na(out)]), collapse = ", "))
  out
}
.pub_tf <- function(x, digits = 2L, signed = FALSE, grouped = FALSE, missing = "") {
  vapply(x, function(z) {
    if (is.na(z)) return(missing)
    out <- if (grouped) formatC(z, format = "f", digits = digits,
      big.mark = " ", decimal.mark = "\u00b7") else pub_num(z, digits)
    if (round(z, digits) == 0) out <- sub("^-", "", out)
    if (signed && z >= 0) out <- paste0("+", out)
    out
  }, character(1), USE.NAMES = FALSE)
}
.pub_tci <- function(value, low, high, digits = 1L, signed = FALSE, sign_limits = FALSE) {
  paste0(.pub_tf(value, digits, signed), " (", .pub_tf(low, digits, sign_limits),
    " to ", .pub_tf(high, digits, sign_limits), ")")
}
.pub_typ <- function(x) vapply(x, pub_yesno, character(1), USE.NAMES = FALSE)
.pub_tp <- function(x) ifelse(is.na(x), "NR", ifelse(x < 0.001, "<0\u00b7001", .pub_tf(x, 3)))
.pub_tchange <- function(first, last) {
  if (any(!is.finite(first) | !is.finite(last) | first == 0)) stop("Undefined endpoint percentage change")
  100 * (last / first - 1)
}
.pub_tone <- function(d, keep, label) {
  q <- d[which(keep), , drop = FALSE]
  if (nrow(q) != 1L) stop(label, ": expected exactly one source row")
  q
}
.pub_tunique <- function(d, key, label) {
  if (anyNA(d[[key]]) || anyDuplicated(d[[key]])) stop(label, ": missing or duplicated ", key)
}
.pub_tsort <- function(d, ...) d[do.call(order, c(list(...), list(method = "radix"))), , drop = FALSE]
.pub_tnew <- function(id, numeric, display, landscape = FALSE, fontsize = 9) {
  rownames(numeric) <- rownames(display) <- NULL
  meta <- .pub_table_captions[[id]]
  if (is.null(meta)) stop("Missing table caption: ", id)
  list(identifier = id, title = meta$title, legend = meta$legend,
    numeric = numeric, display = display, landscape = landscape, fontsize = fontsize)
}

pub_table_1 <- function(ctx) {
  d <- pub_read(ctx, "expenditure_baseline_tertile_endpoint_changes.csv",
    c("group", "outcome", "n_countries", "rate_2000", "rate_2022", "percent_change"))
  d <- .pub_tsort(d, match(d$group, .pub_tgroups), match(d$outcome, c("incidence_rate", "yll_rate", "yld_rate")))
  sizes <- vapply(.pub_tgroups, function(g) unique(d$n_countries[d$group == g]), numeric(1))
  if (!identical(unname(sizes), c(13, 13, 12)) || nrow(d) != 9L) stop("Baseline tertile table is not the expected 13/13/12 panel")
  v <- .pub_td("Expenditure group" = paste0(sub(" expenditure", "", d$group, fixed = TRUE), " (n=", d$n_countries, ")"),
    "Outcome" = paste0(.pub_tlabel(d$outcome), " rate"), "Mean rate 2000" = .pub_tf(d$rate_2000),
    "Mean rate 2022" = .pub_tf(d$rate_2022), "Relative change" = paste0(.pub_tf(d$percent_change, 1, TRUE), "%"))
  .pub_tnew("Table_1", d, v)
}

pub_table_s1 <- function(ctx) {
  d <- pub_read(ctx, "table_s1_country_inclusion_source_availability.csv",
    c("iso3", "country", "region", "ecis_prevalence_2020_available", "ecis_prevalence_asr_2020_available",
      "health_exp_pc_ppp_2022", "health_exp_pc_nominal_2022"))
  d <- .pub_tsort(d, d$region, d$country)
  pub_need_n(d, 39, "Country coverage", "iso3")
  .pub_tunique(d, "iso3", "Country coverage")
  base <- pub_read(ctx, "expenditure_baseline_tertile_assignment.csv", "iso3")
  full <- pub_read(ctx, "expenditure_tertile_assignment.csv", "iso3")
  nordic <- pub_read(ctx, "source_duration_counts.csv", c("iso3", "country"))
  if (!setequal(unique(nordic$country), .pub_tnordics)) stop("Nordic coverage does not contain the five reference countries")
  d$baseline_ppp_included <- d$iso3 %in% base$iso3
  d$full_period_ppp_included <- d$iso3 %in% full$iso3
  d$cross_sectional_ppp_included <- !is.na(d$health_exp_pc_ppp_2022) & d$health_exp_pc_ppp_2022 > 0
  d$nordcan_2000_2022_included <- d$iso3 %in% nordic$iso3
  d$nominal_che_2022_observed <- !is.na(d$health_exp_pc_nominal_2022) & d$health_exp_pc_nominal_2022 > 0
  if (!identical(c(sum(d$baseline_ppp_included), sum(d$cross_sectional_ppp_included), sum(d$full_period_ppp_included)), c(38L, 38L, 37L))) stop("Coverage panel sizes disagree")
  ecis_count <- .pub_typ(d$ecis_prevalence_2020_available)
  ecis_count[d$iso3 == "GBR" & ecis_count == "Yes"] <- "Yes*"
  v <- .pub_td("Region" = d$region, "Country" = d$country, "ISO3" = d$iso3,
    "ECIS 2020 count" = ecis_count, "ECIS 2020 ASR" = .pub_typ(d$ecis_prevalence_asr_2020_available),
    "NORDCAN 2000-2022" = .pub_typ(d$nordcan_2000_2022_included),
    "PPP 2000" = .pub_typ(d$baseline_ppp_included), "PPP 2022" = .pub_typ(d$cross_sectional_ppp_included),
    "PPP all 23 years" = .pub_typ(d$full_period_ppp_included),
    "Nominal CHE 2022 observed" = .pub_typ(d$nominal_che_2022_observed))
  .pub_tnew("Table_S1", d, v, TRUE, 8)
}

pub_table_s2 <- function(ctx) {
  e <- pub_read(ctx, "table_s2_european_burden_estimates_2000_2022.csv",
    c("estimand", "measure", "value_2000", "value_2022", "absolute_change", "percent_change"))
  r <- pub_read(ctx, "table_s3_regional_yll_yld_summary_2000_2022.csv", c("region", "n_countries_2000"))
  e$summary <- .pub_tlabel(e$estimand, c("Equal-country mean" = "Europe: equal-country", "Population-weighted" = "Europe: annual-population weighted"))
  e$n_countries <- 39L
  e$outcome <- sub(" rate$", "", sub("Age-standardised ", "", e$measure, fixed = TRUE))
  share <- grepl("share", e$measure, ignore.case = TRUE)
  e[share, c("value_2000", "value_2022", "absolute_change")] <- 100 * e[share, c("value_2000", "value_2022", "absolute_change")]
  e$outcome[share] <- paste0(e$outcome[share], " (%)")
  e$absolute_change_unit <- ifelse(share, "percentage points", ifelse(grepl("ratio", e$measure, ignore.case = TRUE), "ratio points", "per 100 000"))
  cols <- c("summary", "outcome", "n_countries", "value_2000", "value_2022", "absolute_change", "percent_change", "absolute_change_unit")
  records <- list(e[cols])
  metrics <- c("YLL" = "yll_rate", "YLD" = "yld_rate", "Mean country YLD share (%)" = "mean_country_yld_share", "Mean country YLL:YLD ratio" = "mean_country_yll_yld_ratio")
  for (region in PUB_REGIONS) {
    q <- .pub_tone(r, r$region == region, "Regional endpoints")
    for (label in names(metrics)) {
      m <- metrics[[label]]; mult <- if (grepl("share", m)) 100 else 1
      a <- q[[paste0(m, "_2000")]] * mult; b <- q[[paste0(m, "_2022")]] * mult
      records[[length(records) + 1L]] <- .pub_td(summary = paste0(region, ": equal-country"), outcome = label,
        n_countries = q$n_countries_2000, value_2000 = a, value_2022 = b, absolute_change = b - a,
        percent_change = .pub_tchange(a, b), absolute_change_unit = if (grepl("share", m)) "percentage points" else if (grepl("ratio", m)) "ratio points" else "per 100 000")
    }
  }
  d <- do.call(rbind, records)
  # The final supplement omits regional-share rows; the numerical file retains them.
  q <- d[!(grepl("Europe: equal-country$", d$summary) & d$summary != "Europe: equal-country" & grepl("share", d$outcome)), , drop = FALSE]
  region_row <- !startsWith(q$summary, "Europe:")
  summary <- q$summary
  summary[q$summary == "Europe: annual-population weighted"] <- "Europe: annual population weights"
  summary[region_row] <- paste0(sub(": equal-country", "", q$summary[region_row], fixed = TRUE), " (n=", q$n_countries[region_row], ")")
  outcome <- q$outcome
  substring(outcome, 1, 1) <- toupper(substring(outcome, 1, 1))
  rate_labels <- c(Incidence = "Incidence rate", Prevalence = "Prevalence rate", Mortality = "Mortality rate", DALY = "DALY rate", DALYs = "DALY rate", YLL = "YLL rate", YLD = "YLD rate")
  hit <- outcome %in% names(rate_labels); outcome[hit] <- unname(rate_labels[outcome[hit]])
  outcome[outcome == "Mean country YLL:YLD ratio"] <- "Mean country-level YLL:YLD ratio"
  weighted <- q$summary == "Europe: annual-population weighted"
  outcome[weighted & grepl("share", q$outcome, ignore.case = TRUE)] <- "YLD share from weighted component rates (%)"
  outcome[weighted & grepl("ratio", q$outcome, ignore.case = TRUE)] <- "YLL:YLD ratio from weighted component rates"
  absolute <- .pub_tf(q$absolute_change, 2, TRUE)
  absolute[q$absolute_change_unit == "percentage points"] <- paste0(absolute[q$absolute_change_unit == "percentage points"], " pp")
  v <- .pub_td("Summary or region" = summary, "Measure" = outcome, "2000" = .pub_tf(q$value_2000),
    "2022" = .pub_tf(q$value_2022), "Absolute change" = absolute, "Relative change (%)" = .pub_tf(q$percent_change, 1, TRUE))
  if (nrow(d) != 32L || nrow(v) != 28L) stop("Table S2 row coverage differs from the reference")
  .pub_tnew("Table_S2", d, v, FALSE, 8)
}

pub_table_s3 <- function(ctx) {
  d <- pub_read(ctx, "table_s4_country_component_changes_2000_2022.csv", c("iso3", "country", "region", "component_pattern"))
  d <- .pub_tsort(d, d$region, d$country)
  pub_need_n(d, 39, "Country endpoints", "iso3")
  v <- .pub_td("Country" = d$country, "Reg." = substr(d$region, 1, 1))
  metrics <- c("YLL rate" = "yll_rate", "YLD rate" = "yld_rate", "YLD share of DALYs (%)" = "yld_share_dalys", "YLL:YLD ratio" = "yll_yld_ratio")
  for (label in names(metrics)) {
    m <- metrics[[label]]; mult <- if (grepl("share", m)) 100 else 1
    v[[paste(label, "2000")]] <- .pub_tf(mult * d[[paste0(m, "_2000")]])
    v[[paste(label, "2022")]] <- .pub_tf(mult * d[[paste0(m, "_2022")]])
    if (m == "yld_share_dalys") v[[paste(label, "absolute change (pp)")]] <- .pub_tf(100 * d$yld_share_absolute_change, 2, TRUE) else {
      prefix <- c(yll_rate = "yll", yld_rate = "yld", yll_yld_ratio = "ratio")[[m]]
      v[[paste(label, "absolute change")]] <- .pub_tf(d[[paste0(prefix, "_absolute_change")]], 2, TRUE)
      v[[paste(label, "relative change (%)")]] <- .pub_tf(d[[paste0(prefix, "_percent_change")]], 1, TRUE)
    }
  }
  v$Code <- .pub_tlabel(d$component_pattern, c("YLL decreased; YLD increased" = "1", "YLL and YLD increased" = "2", "YLL and YLD decreased" = "3"))
  .pub_tnew("Table_S3", d, v, TRUE, 7)
}

pub_table_s4 <- function(ctx) {
  src <- pub_read(ctx, "table_s5_comparator_disease_burden_summary_2000_2022.csv", c("cause", "n_countries_2000", "n_countries_2022"))
  records <- list()
  for (cause in c("Chronic myeloid leukaemia", "Multiple myeloma", "Pancreatic cancer")) {
    r <- .pub_tone(src, src$cause == cause, "Comparator endpoints")
    if (r$n_countries_2000 != 38 || r$n_countries_2022 != 38) stop("Comparator panel is not 38 countries")
    for (m in c("yll_rate", "yld_rate", "yld_share_dalys", "yll_yld_ratio")) {
      mult <- if (grepl("share", m)) 100 else 1
      a <- r[[paste0(m, "_2000")]] * mult; b <- r[[paste0(m, "_2022")]] * mult
      records[[length(records) + 1L]] <- .pub_td(disease = cause, outcome = .pub_tlabel(m), n_countries = 38L,
        value_2000 = a, value_2022 = b, absolute_change = b - a, percent_change = .pub_tchange(a, b))
    }
  }
  d <- do.call(rbind, records)
  measure <- .pub_tlabel(d$outcome, c(YLL = "YLL rate", YLD = "YLD rate", "YLD share (%)" = "Mean country-level YLD share of DALYs (%)", "YLL:YLD ratio" = "Mean country-level YLL:YLD ratio"))
  absolute <- .pub_tf(d$absolute_change, 2, TRUE)
  absolute[d$outcome == "YLD share (%)"] <- paste0(absolute[d$outcome == "YLD share (%)"], " pp")
  v <- .pub_td("Disease" = d$disease, "Measure" = measure, "2000" = .pub_tf(d$value_2000), "2022" = .pub_tf(d$value_2022),
    "Absolute change" = absolute, "Relative change (%)" = .pub_tf(d$percent_change, 1, TRUE))
  .pub_tnew("Table_S4", d, v)
}

pub_table_s5 <- function(ctx) {
  d <- pub_read(ctx, "expenditure_baseline_tertile_coverage.csv", c("iso3", "country", "observed_years", "baseline_observed_ppp"))
  d <- d[c("iso3", "country", "observed_years", "baseline_observed_ppp")]
  base <- pub_read(ctx, "expenditure_baseline_tertile_assignment.csv", c("iso3", "group"))
  full <- pub_read(ctx, "expenditure_tertile_assignment.csv", c("iso3", "mean_observed_ppp", "group"))
  patterns <- pub_read(ctx, "expenditure_baseline_country_patterns.csv", c("iso3", "pattern"))
  for (q in list(d, base, full, patterns)) .pub_tunique(q, "iso3", "Expenditure membership")
  d$baseline_group <- base$group[match(d$iso3, base$iso3)]
  d$mean_observed_ppp <- full$mean_observed_ppp[match(d$iso3, full$iso3)]
  d$full_period_group <- full$group[match(d$iso3, full$iso3)]
  d$pattern <- patterns$pattern[match(d$iso3, patterns$iso3)]
  d <- .pub_tsort(d, d$country)
  baseline <- sub(" expenditure", "", d$baseline_group, fixed = TRUE); baseline[is.na(baseline)] <- "Excluded"
  complete <- sub(" expenditure", "", d$full_period_group, fixed = TRUE); complete[is.na(complete)] <- "Excluded"
  codes <- unname(c("YLL decreased; YLD increased" = "1", "Both increased" = "2", "Both decreased" = "3")[d$pattern]); codes[is.na(codes)] <- "NA"
  v <- .pub_td("Country" = d$country, "Observed years" = paste0(d$observed_years, "/23"),
    "Expenditure in 2000" = .pub_tf(d$baseline_observed_ppp, 2, grouped = TRUE, missing = "NA"), "Baseline tertile" = baseline,
    "Mean expenditure 2000-2022" = .pub_tf(d$mean_observed_ppp, 2, grouped = TRUE, missing = "NA"),
    "Full-period tertile" = complete, "YLL/YLD pattern code" = codes)
  out <- .pub_tnew("Table_S5", d, v, FALSE, 8)
  changed <- which(baseline != complete & baseline != "Excluded" & complete != "Excluded")
  out$bold_cells <- .pub_td(row = rep(changed, 2), column = rep(c("Baseline tertile", "Full-period tertile"), each = length(changed)))
  out
}

.pub_tmodel_rows <- function(ctx) {
  reg <- pub_read(ctx, "table_s7_health_expenditure_regression_results_2022.csv", c("model", "term", "estimate", "conf_low", "conf_high", "p_value"))
  fit <- pub_read(ctx, "table_s8_health_expenditure_model_fit.csv", c("model", "n_countries", "r_squared", "adjusted_r_squared"))
  comp <- pub_read(ctx, "expenditure_component_associations.csv", c("outcome", "n_countries", "estimate", "conf_low", "conf_high"))
  cor <- pub_read(ctx, "table_s6_health_expenditure_correlations_2022.csv", c("n_countries", "pearson_r", "spearman_rho"))
  if (nrow(cor) != 1L) stop("Correlation source needs one row")
  records <- list()
  make <- function(analysis, outcome, n, effect, scale, lo = NA_real_, hi = NA_real_, coef = NA_real_, coef_lo = NA_real_, coef_hi = NA_real_, df = NA_real_, r2 = NA_real_, adjr2 = NA_real_, p = NA_real_) {
    .pub_td(analysis = analysis, outcome = outcome, n_countries = n, effect = effect, effect_scale = scale,
      conf_low = lo, conf_high = hi, coefficient = coef, coefficient_low = coef_lo, coefficient_high = coef_hi,
      residual_df = df, r_squared = r2, adjusted_r_squared = adjr2, p_value = p)
  }
  records[[1L]] <- make("Pearson correlation", "YLL:YLD ratio", cor$n_countries, cor$pearson_r, "Correlation")
  records[[2L]] <- make("Spearman correlation", "YLL:YLD ratio", cor$n_countries, cor$spearman_rho, "Correlation")
  for (model in c("Unadjusted ratio model", "Region-adjusted ratio model")) {
    r <- .pub_tone(reg, reg$model == model & reg$term == "log_health_exp_pc_ppp", "Ratio coefficient")
    f <- .pub_tone(fit, fit$model == model, "Ratio fit")
    records[[length(records) + 1L]] <- make(model, "YLL:YLD ratio", f$n_countries, r$estimate * log(2), "Ratio points per doubling",
      r$conf_low * log(2), r$conf_high * log(2), r$estimate, r$conf_low, r$conf_high,
      f$n_countries - if (startsWith(model, "Unadjusted")) 2 else 5, f$r_squared, f$adjusted_r_squared, r$p_value)
  }
  for (i in seq_len(nrow(comp))) {
    r <- comp[i, , drop = FALSE]; r2 <- adjr2 <- NA_real_
    if (r$outcome == "yll_yld_ratio") {
      f <- .pub_tone(fit, fit$model == "Region-adjusted log-ratio model", "Log-ratio fit")
      r2 <- f$r_squared; adjr2 <- f$adjusted_r_squared
    }
    records[[length(records) + 1L]] <- make("Region-adjusted log-outcome model", .pub_tlabel(r$outcome), r$n_countries,
      100 * expm1(r$estimate * log(2)), "Percentage difference per doubling", 100 * expm1(r$conf_low * log(2)),
      100 * expm1(r$conf_high * log(2)), r$estimate, r$conf_low, r$conf_high, r$n_countries - 5, r2, adjr2)
  }
  do.call(rbind, records)
}

pub_table_s6 <- function(ctx) {
  d <- .pub_tmodel_rows(ctx)
  linear <- d[d$analysis %in% c("Unadjusted ratio model", "Region-adjusted ratio model"), , drop = FALSE]
  logmodels <- d[d$analysis == "Region-adjusted log-outcome model", , drop = FALSE]
  logmodels <- logmodels[match(c("YLL", "YLD", "YLL:YLD ratio", "Incidence", "Prevalence"), logmodels$outcome), , drop = FALSE]
  q <- rbind(linear, logmodels)
  if (nrow(q) != 7L || anyNA(q$outcome)) stop("Table S6 requires two ratio models and five log-outcome models")
  outcome <- c(rep("YLL:YLD ratio (original scale)", 2), "YLL rate (log scale)", "YLD rate (log scale)", "YLL:YLD ratio (log scale)", "Incidence rate (log scale)", "Prevalence rate (log scale)")
  v <- .pub_td("Outcome" = outcome, "Adjustment" = c("Unadjusted", rep("Region-adjusted", 6)),
    "Log-outcome coefficient (95% CI)" = c(rep("NA", 2), .pub_tci(logmodels$coefficient, logmodels$coefficient_low, logmodels$coefficient_high, 3)),
    "Difference per doubling (95% CI)" = c(.pub_tci(linear$effect, linear$conf_low, linear$conf_high, 2), .pub_tci(logmodels$effect, logmodels$conf_low, logmodels$conf_high, 1, TRUE, TRUE)),
    "Difference unit" = c(rep("Ratio points", 2), rep("%", 5)), "p value" = c(.pub_tp(linear$p_value), rep("NR", 5)),
    "R\u00b2" = c(.pub_tf(linear$r_squared, 3), rep("NR", 5)), "Adjusted R\u00b2" = c(.pub_tf(linear$adjusted_r_squared, 3), rep("NR", 5)),
    "Residual df" = q$residual_df)
  .pub_tnew("Table_S6", d, v, TRUE, 8)
}

pub_table_s7 <- function(ctx) {
  reg <- pub_read(ctx, "table_s7_health_expenditure_regression_results_2022.csv", c("model", "term", "estimate", "conf_low", "conf_high", "p_value"))
  loo <- pub_read(ctx, "table_s10_health_expenditure_leave_one_country_out.csv", c("dropped_country", "n_countries", "estimate", "conf_low", "conf_high", "p_value"))
  r <- .pub_tone(reg, reg$model == "Region-adjusted ratio model" & reg$term == "log_health_exp_pc_ppp", "PPP full sample")
  record <- function(r, label, omitted, n) .pub_td(analysis = label, omitted_country = omitted, n_countries = n,
    estimate = r$estimate, conf_low = r$conf_low, conf_high = r$conf_high, p_value = r$p_value)
  records <- list(record(r, "PPP expenditure: full sample", "None", 38L))
  files <- c("table_s11_nominal_health_expenditure_sensitivity.csv", "table_s12_gdp_per_capita_ppp_sensitivity.csv")
  labels <- c("Nominal health expenditure", "GDP per capita, PPP")
  terms <- c("log_health_exp_pc_nominal_sensitivity", "log_gdp_pc_ppp")
  for (i in seq_along(files)) {
    src <- pub_read(ctx, files[i], c("term", "n_countries", "estimate", "conf_low", "conf_high", "p_value"))
    r <- .pub_tone(src, src$term == terms[i], labels[i])
    records[[length(records) + 1L]] <- record(r, labels[i], "None", r$n_countries)
  }
  loo <- .pub_tsort(loo, loo$dropped_country)
  for (i in seq_len(nrow(loo))) records[[length(records) + 1L]] <- record(loo[i, ], "PPP expenditure: country deletion", loo$dropped_country[i], loo$n_countries[i])
  d <- do.call(rbind, records)
  d$ratio_difference_per_doubling <- d$estimate * log(2); d$low_per_doubling <- d$conf_low * log(2); d$high_per_doubling <- d$conf_high * log(2)
  d$residual_df <- d$n_countries - 5
  exposure <- .pub_tlabel(d$analysis, c("PPP expenditure: full sample" = "PPP CHE", "PPP expenditure: country deletion" = "PPP CHE", "Nominal health expenditure" = "Nominal CHE", "GDP per capita, PPP" = "PPP GDP"))
  v <- .pub_td("Economic measure (per capita)" = exposure, "Additional country omitted" = d$omitted_country,
    "Countries (n)" = d$n_countries, "Ratio-point difference per doubling (95% CI)" = .pub_tci(d$ratio_difference_per_doubling, d$low_per_doubling, d$high_per_doubling, 2),
    "p value" = .pub_tp(d$p_value), "Residual df" = d$residual_df)
  .pub_tnew("Table_S7", d, v, FALSE, 8)
}

pub_table_s8 <- function(ctx) {
  d <- pub_read(ctx, "table_s9_health_expenditure_influence_diagnostics.csv", c("iso3", "country", "region", "health_exp_pc_ppp", "yll_yld_ratio", "fitted", "residual", "standardised_residual", "leverage", "cooks_distance"))
  d <- .pub_tsort(d, -d$cooks_distance, d$country)
  pub_need_n(d, 38, "PPP influence", "iso3")
  v <- .pub_td("Country" = d$country, "Region" = substr(d$region, 1, 1),
    "PPP expenditure" = .pub_tf(d$health_exp_pc_ppp, 2, grouped = TRUE), "GBD ratio" = .pub_tf(d$yll_yld_ratio),
    "Fitted ratio" = .pub_tf(d$fitted), "Residual" = .pub_tf(d$residual), "Standardised residual" = .pub_tf(d$standardised_residual, 3),
    "Leverage" = .pub_tf(d$leverage, 3), "Cook's distance" = .pub_tf(d$cooks_distance, 6))
  .pub_tnew("Table_S8", d, v, FALSE, 8)
}

pub_table_s9 <- function(ctx) {
  src <- pub_read(ctx, "five_to_ten_year_both_sex_changes.csv", "country")
  pub_need_n(src, 5, "Nordic endpoints", "country")
  fields <- c("People alive" = "prevalent_cases", "Age-standardised rate" = "asr_european2013_per100000", "Share of ten-year prevalence" = "share_percent")
  records <- list()
  for (country in .pub_tnordics) {
    r <- .pub_tone(src, src$country == country, "Nordic endpoints")
    for (label in names(fields)) {
      m <- fields[[label]]; a <- r[[paste0("first_", m)]]; b <- r[[paste0("last_", m)]]
      records[[length(records) + 1L]] <- .pub_td(country = country, measure = label, value_2000 = a, value_2022 = b,
        absolute_change = b - a, absolute_change_unit = if (m == "prevalent_cases") "people" else if (m == "share_percent") "percentage points" else "per 100 000", percent_change = .pub_tchange(a, b))
    }
  }
  d <- do.call(rbind, records); share <- d$measure == "Share of ten-year prevalence"; count <- d$measure == "People alive"
  first <- .pub_tf(d$value_2000); last <- .pub_tf(d$value_2022)
  count_format <- function(x) vapply(x, function(z) .pub_tf(z, if (abs(z - round(z)) < 1e-8) 0 else 1, grouped = TRUE), character(1))
  first[count] <- count_format(d$value_2000[count]); last[count] <- count_format(d$value_2022[count])
  change <- .pub_tf(d$percent_change, 1, TRUE); change[share] <- .pub_tf(d$absolute_change[share], 2, TRUE)
  v <- .pub_td("Country" = d$country, "Measure" = .pub_tlabel(d$measure, c("People alive" = "Count (n)", "Age-standardised rate" = "Age-standardised rate per 100 000", "Share of ten-year prevalence" = "Share of ten-year prevalence (%)")),
    "2000" = first, "2022" = last, "Change" = change, "Change scale" = ifelse(share, "Absolute (pp)", "Relative (%)"))
  .pub_tnew("Table_S9", d, v)
}

pub_table_s10 <- function(ctx) {
  src <- pub_read(ctx, "table_burden_aggregation_sensitivity.csv", c("estimand", "year"))
  metrics <- c("YLL rate" = "yll_rate", "YLD rate" = "yld_rate", "Mean country ratio" = "mean_country_yll_yld_ratio", "Ratio from mean components" = "aggregate_yll_yld_ratio", "Mean country YLD share (%)" = "mean_country_yld_share", "Share from mean components (%)" = "aggregate_yld_share")
  records <- list()
  for (i in seq_along(.pub_tweights)) {
    q <- src[src$estimand == .pub_tweights[i], , drop = FALSE]
    first <- .pub_tone(q, q$year == 2000, "Weighting 2000"); last <- .pub_tone(q, q$year == 2022, "Weighting 2022")
    for (label in names(metrics)) {
      m <- metrics[[label]]; mult <- if (grepl("share", m)) 100 else 1
      a <- first[[m]] * mult; b <- last[[m]] * mult
      records[[length(records) + 1L]] <- .pub_td(weighting = .pub_tweight_labels[i], outcome = label, value_2000 = a, value_2022 = b, absolute_change = b - a, percent_change = .pub_tchange(a, b))
    }
  }
  d <- do.call(rbind, records)
  display_order <- c("YLL rate", "YLD rate", "Mean country ratio", "Mean country YLD share (%)", "Ratio from mean components", "Share from mean components (%)")
  q <- .pub_tsort(d, match(d$outcome, display_order), match(d$weighting, .pub_tweight_labels))
  labels <- c("YLL rate" = "Age-standardised YLL rate per 100 000", "YLD rate" = "Age-standardised YLD rate per 100 000", "Mean country ratio" = "Mean country YLL:YLD ratio", "Mean country YLD share (%)" = "Mean country YLD share (%)", "Ratio from mean components" = "YLL:YLD ratio calculated from mean component rates", "Share from mean components (%)" = "YLD share calculated from mean component rates (%)")
  share <- grepl("share", q$outcome, ignore.case = TRUE)
  change <- paste0(.pub_tf(q$percent_change, 1, TRUE), "%"); change[share] <- paste0(.pub_tf(q$absolute_change[share], 2, TRUE), " pp")
  v <- .pub_td("Outcome" = .pub_tlabel(q$outcome, labels), "Weighting method" = sub("Population fixed at 2000", "Fixed 2000 population", q$weighting, fixed = TRUE),
    "2000" = .pub_tf(q$value_2000), "2022" = .pub_tf(q$value_2022), "Change" = change)
  .pub_tnew("Table_S10", d, v, FALSE, 8)
}

pub_table_s11 <- function(ctx) {
  src <- pub_read(ctx, "table_s13_sex_specific_component_summary_2000_2022.csv", c("sex", "n_countries_2000"))
  records <- list()
  for (sex in c("Female", "Male")) {
    r <- .pub_tone(src, src$sex == sex, "Sex-specific endpoints")
    for (m in c("yll_rate", "yld_rate", "yld_share_dalys", "yll_yld_ratio")) {
      mult <- if (grepl("share", m)) 100 else 1
      a <- r[[paste0(m, "_2000")]] * mult; b <- r[[paste0(m, "_2022")]] * mult
      records[[length(records) + 1L]] <- .pub_td(sex = sex, outcome = .pub_tlabel(m), n_countries = r$n_countries_2000,
        value_2000 = a, value_2022 = b, absolute_change = b - a, percent_change = .pub_tchange(a, b))
    }
  }
  d <- do.call(rbind, records)
  q <- .pub_tsort(d, match(d$outcome, c("YLL", "YLD", "YLD share (%)", "YLL:YLD ratio")), match(d$sex, c("Female", "Male")))
  labels <- c(YLL = "Age-standardised YLL rate per 100 000", YLD = "Age-standardised YLD rate per 100 000", "YLD share (%)" = "Mean country YLD share of DALYs (%)", "YLL:YLD ratio" = "Mean country YLL:YLD ratio")
  absolute <- .pub_tf(q$absolute_change, 2, TRUE); share <- q$outcome == "YLD share (%)"; absolute[share] <- paste0(absolute[share], " pp")
  v <- .pub_td("Outcome" = .pub_tlabel(q$outcome, labels), "Sex" = q$sex, "2000" = .pub_tf(q$value_2000), "2022" = .pub_tf(q$value_2022),
    "Absolute change" = absolute, "Relative change (%)" = .pub_tf(q$percent_change, 1, TRUE))
  .pub_tnew("Table_S11", d, v)
}

pub_table_s12 <- function(ctx) {
  d <- pub_read(ctx, "fixed_panel_endpoint_summary.csv", c("sex", "group", "metric", "n_countries", "percent_change_mean_values", "mean_country_percent_change", "median_country_percent_change", "geometric_mean_percent_change", "deletion_min_percent_change", "deletion_max_percent_change"))
  q <- d[d$sex == "Both", , drop = FALSE]
  metrics <- c("yll_rate", "yld_rate", "prevalence_rate", "yld_share_dalys", "yll_yld_ratio")
  q <- .pub_tsort(q, match(q$metric, metrics), match(q$group, c("All included countries", PUB_REGIONS)))
  labels <- c(yll_rate = "YLL rate", yld_rate = "YLD rate", prevalence_rate = "Prevalence rate", yld_share_dalys = "Mean country YLD share of DALYs", yll_yld_ratio = "Mean country YLL:YLD ratio")
  group <- sub("All included countries", "All countries", q$group, fixed = TRUE)
  v <- .pub_td("Outcome" = .pub_tlabel(q$metric, labels), "Group (countries, n)" = paste0(group, " (", q$n_countries, ")"),
    "Mean change (%)" = .pub_tf(q$percent_change_mean_values, 1, TRUE), "Mean country change (%)" = .pub_tf(q$mean_country_percent_change, 1, TRUE),
    "Median country change (%)" = .pub_tf(q$median_country_percent_change, 1, TRUE), "Geometric change (%)" = .pub_tf(q$geometric_mean_percent_change, 1, TRUE),
    "Country-omission range (%)" = paste0(.pub_tf(q$deletion_min_percent_change, 1, TRUE), " to ", .pub_tf(q$deletion_max_percent_change, 1, TRUE)))
  if (nrow(d) != 75L || nrow(v) != 25L) stop("Table S12 must retain 75 numerical records and display 25 both-sex rows")
  .pub_tnew("Table_S12", d, v, TRUE, 8)
}

pub_table_s13 <- function(ctx) {
  d <- pub_read(ctx, "period_comparisons.csv", c("start_year", "end_year", "metric", "estimand", "start_value", "end_value", "absolute_change", "percent_change", "annualised_percent_change"))
  metrics <- c("incidence_rate", "prevalence_rate", "deaths_rate", "yll_rate", "yld_rate", "yll_yld_ratio", "yld_share_dalys")
  periods <- paste(d$start_year, d$end_year, sep = "-")
  q <- .pub_tsort(d, match(periods, c("2000-2022", "2000-2019", "2019-2022")), match(d$estimand, c("Equal-country mean", "Population-weighted mean of country rates")), match(d$metric, metrics))
  share <- grepl("share", q$metric); mult <- ifelse(share, 100, 1)
  labels <- c(incidence_rate = "Incidence rate", prevalence_rate = "Prevalence rate", deaths_rate = "Mortality rate", yll_rate = "YLL rate", yld_rate = "YLD rate", yll_yld_ratio = "Mean country YLL:YLD ratio", yld_share_dalys = "Mean country YLD share (%)")
  absolute <- .pub_tf(q$absolute_change * mult, 2, TRUE); absolute[share] <- paste0(absolute[share], " pp")
  v <- .pub_td("Study period" = paste(q$start_year, q$end_year, sep = "-"), "Outcome" = .pub_tlabel(q$metric, labels),
    "Weighting" = .pub_tlabel(q$estimand, c("Equal-country mean" = "Equal country", "Population-weighted mean of country rates" = "Annual population")),
    "Start value" = .pub_tf(q$start_value * mult), "End value" = .pub_tf(q$end_value * mult), "Absolute change" = absolute,
    "Total change (%)" = .pub_tf(q$percent_change, 1, TRUE), "Annualised change (%)" = .pub_tf(q$annualised_percent_change, 2, TRUE))
  .pub_tnew("Table_S13", d, v, TRUE, 8)
}

.pub_tparts <- function(d, fields) {
  key <- do.call(paste, c(unname(d[fields]), sep = "\r"))
  split(seq_len(nrow(d)), factor(key, levels = unique(key)))
}
.pub_tclose <- function(x, reference, atol = 1e-10, rtol = 1e-8) {
  all(is.finite(x) & is.finite(reference) & abs(x - reference) <= atol + rtol * abs(reference))
}

pub_table_s14 <- function(ctx) {
  d <- pub_read(ctx, "country_clustered_endpoint_changes.csv", c("region", "sex", "outcome", "spline_df", "trend_assumption", "n_countries", "log_change", "se_log", "df_satterthwaite", "percent_change", "conf_low", "conf_high", "low_effective_df_review"))
  records <- list()
  for (idx in .pub_tparts(d, c("region", "outcome", "spline_df", "trend_assumption"))) {
    g <- d[idx, , drop = FALSE]
    if (g$trend_assumption[1] == "Common sex trend within region") {
      for (field in c("log_change", "se_log", "df_satterthwaite", "percent_change", "conf_low", "conf_high")) {
        if (!.pub_tclose(g[[field]], g[[field]][1])) stop("Shared-sex model contrasts differ unexpectedly: ", field)
      }
      r <- g[1, , drop = FALSE]; r$sex <- "Shared"
      records[[length(records) + 1L]] <- r
    } else records[[length(records) + 1L]] <- g
  }
  q <- do.call(rbind, records)
  q <- .pub_tsort(q, match(q$trend_assumption, c("Common sex trend within region", "Separate region-sex trends")), q$spline_df,
    match(q$region, PUB_REGIONS), q$outcome, q$sex)
  display <- list()
  for (idx in .pub_tparts(q, c("spline_df", "trend_assumption", "region", "sex"))) {
    g <- q[idx, , drop = FALSE]
    if (nrow(g) != 3L || !setequal(g$outcome, c("yll_rate", "yld_rate", "yll_yld_ratio"))) stop("Table S14 requires all three outcomes per contrast")
    if (!.pub_tclose(g$df_satterthwaite, g$df_satterthwaite[1], atol = 1e-8)) stop("Effective degrees of freedom differ across outcomes; adapt Table S14 display")
    if (length(unique(g$n_countries)) != 1L) stop("Table S14 outcome samples differ")
    a <- g[1, , drop = FALSE]
    low_df <- tolower(as.character(a$low_effective_df_review)) %in% c("true", "1", "1.0", "yes")
    row <- .pub_td("Sex-trend specification" = if (a$trend_assumption == "Common sex trend within region") "Shared" else "Separate",
      "Spline df" = a$spline_df, "Region" = a$region, "Sex" = if (a$sex == "Shared") "Female and male" else a$sex,
      "Countries (n)" = a$n_countries, "Effective df" = paste0(.pub_tf(a$df_satterthwaite, 1), if (low_df) "*" else ""))
    labels <- c(yll_rate = "YLL change, % (95% CI)", yld_rate = "YLD change, % (95% CI)", yll_yld_ratio = "YLL:YLD ratio change, % (95% CI)")
    for (metric in names(labels)) {
      b <- .pub_tone(g, g$outcome == metric, "Regional model contrast")
      row[[labels[[metric]]]] <- .pub_tci(b$percent_change, b$conf_low, b$conf_high, 1, TRUE)
    }
    display[[length(display) + 1L]] <- row
  }
  v <- do.call(rbind, display)
  if (nrow(d) != 96L || nrow(v) != 20L) stop("Table S14 must retain 96 numerical records and display 20 contrasts")
  .pub_tnew("Table_S14", d, v, TRUE, 8)
}

pub_table_s15 <- function(ctx) {
  d <- pub_read(ctx, "table_s17_cross_source_comparison_statistics.csv", c("source_pair", "metric", "n_countries", "pearson_r", "spearman_rho"))
  d$comparison_year <- ifelse(d$metric == "Prevalence", 2020L, 2022L)
  d$gbd_standard <- "GBD world"
  d$external_standard <- ifelse(d$metric == "Prevalence", "European 2013", "Segi-Doll world (1966)")
  d$prevalence_duration <- ifelse(d$metric == "Prevalence", "GBD ten-year; ECIS complete prevalence", "Not applicable")
  d$gbd_published_case_mapping <- "Published MM mapping includes ICD-10 C88 and C90 codes"
  d$external_case_definition <- ifelse(d$metric == "Prevalence", "ICD-O-3 morphologies 9731-9734", "ICD-10 C90")
  q <- .pub_tsort(d, match(d$metric, c("Incidence", "Mortality", "Prevalence")))
  v <- .pub_td("Outcome" = q$metric, "Year" = q$comparison_year,
    "Comparison source" = ifelse(q$metric == "Prevalence", "ECIS/EUROCARE-6", "GLOBOCAN"),
    "Countries, n" = q$n_countries, "Pearson r" = .pub_tf(q$pearson_r, 3), "Spearman rho" = .pub_tf(q$spearman_rho, 3))
  .pub_tnew("Table_S15", d, v)
}

# Captions below are transcribed from the supplied final table references.

.pub_table_captions <- list(
  Table_1 = list(title = "Age-standardised multiple myeloma incidence and burden by health-expenditure group, 2000 and 2022",
    legend = "Equal-country means of GBD 2023 age-standardised rates for both sexes combined per 100 000 population. Groups are based on observed PPP-adjusted current health expenditure per capita in 2000 and remained fixed through 2022. Montenegro was excluded due to missing baseline expenditure. Percentage changes compare the unrounded group means in 2000 and 2022. Expenditure data from the World Bank. GBD= Global Burden of Diseases; PPP= Purchasing Power Parity; YLL= Years of Life Lost; YLD=Years Lived with Disability"),
  Table_S1 = list(title = "Country inclusion, regional classification and data availability",
    legend = "The primary GBD panel includes 39 European countries with annual estimates for both sexes combined, females and males during 2000-2022. Country-level availability is shown for ECIS 2020, NORDCAN 2000-2022 and observed health-expenditure data. For NORDCAN, \"No\" identifies countries outside the five-country analysis. The regions comprise Eastern Europe (n=9), Northern Europe (n=10), Southern Europe (n=13) and Western Europe (n=7). * UK counts and crude rates combine the four nations; a national age-standardised prevalence rate was not derived. Analysis-specific coverage and World Bank indicator definitions are provided in Supplementary Methods S1."),
  Table_S2 = list(title = "European multiple myeloma burden under equal-country and population-weighted summaries, 2000 and 2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 European countries. European summaries use equal-country weights or annual national population weights; regional summaries use equal-country weights. For equal-country summaries, country-level ratios and shares were calculated before averaging. In the population-weighted European summaries, ratios (YLL/YLD) and shares (100 × YLD/(YLL+YLD)) were calculated from weighted mean component rates. All rate summaries are averages of national age-standardised rates, expressed per 100 000 population. Absolute changes are 2022 minus 2000 values and are expressed as rate differences, percentage points for shares, or ratio points. Relative changes equal 100 × (2022 value/2000 value - 1), using unrounded estimates. Regional country counts are shown in parentheses. pp=percentage points."),
  Table_S3 = list(title = "Country-level changes in YLL, YLD and burden composition, 2000 and 2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 European countries. Rates are age-standardised and expressed per 100 000 population. Absolute changes are 2022 minus 2000 values, expressed as rate differences, percentage points for YLD shares, or ratio points. Relative changes equal 100 × (2022 value/2000 value - 1). Pattern codes describe the direction of change in the unrounded component estimates: 1, YLL decreased and YLD increased (20 countries; 51·3%); 2, both increased (16; 41·0%); 3, both decreased (three; 7·7%). E=Eastern; N=Northern; S=Southern; W=Western Europe; pp=percentage points."),
  Table_S4 = list(title = "Burden estimates for multiple myeloma, chronic myeloid leukaemia and pancreatic cancer, 2000-2022",
    legend = "GBD 2023 estimates for both sexes combined in the same 38 European countries in 2000 and 2022. Romania was excluded because comparator estimates were unavailable. Rate summaries are equal-country means of national age-standardised rates, expressed per 100 000 population. Country-level YLL:YLD ratios and YLD shares of DALYs are calculated before averaging. Absolute changes are 2022 minus 2000 values, expressed as rate differences, percentage points for shares, or ratio points. Relative changes equal 100 × (2022 value/2000 value - 1)."),
  Table_S5 = list(title = "Health expenditure-groups and country level YLL and YLD patterns, 2000-2022",
    legend = "World Bank PPP-adjusted current health expenditure and GBD 2023 age-standardised estimates for both sexes combined. Baseline tertiles use observed 2000 expenditure (n=38; lower 13, middle 13, higher 12). Full-period tertiles use the mean of all 23 observed annual values (n=37; 13, 12 and 12, respectively). Montenegro is excluded from both groupings and Ukraine from full-period groups. Expenditure per capita in current international dollars. Grouping remained fixed; bold labels indicate different tertile assignments between groupings. Pattern codes use YLL and YLD endpoint changes 1: YLL decreased and YLD increased; 2: both increased; 3: both decreased."),
  Table_S6 = list(title = "Health-expenditure and multiple myeloma burden, 2022",
    legend = "GBD 2023 age-standardised estimates for both sexes combined and World Bank current health expenditure data for 38 European countries in 2022; Ukraine was excluded. PPP-adjusted expenditure is per capita in current international dollars. The correlation between ln(expenditure) and the original-scale YLL:YLD ratio was Pearson r=-0·764; the rank correlation was Spearman ρ=-0·813. Original-scale ratio models report ratio-point differences per doubling of expenditure. Log-outcome models report coefficients per unit increase in ln(expenditure) and percentage differences in fitted geometric means per doubling. Two-sided 95% CIs use HC3 covariance and t distributions, conditional on GBD point estimates. R² and adjusted R² describe the complete fitted model. NA=not applicable; NR=not reported in the retained coefficient table."),
  Table_S7 = list(title = "Alternative economic measures and country-exclusion sensitivity",
    legend = "Region-adjusted regressions of the original-scale YLL:YLD ratio using GBD 2023 age-standardised estimates for both sexes combined. World Bank exposures are per capita and natural-log transformed: PPP-adjusted health expenditure in current international dollars, nominal health expenditure in current US dollars, and PPP-adjusted GDP in constant international dollars. PPP health-expenditure models exclude Ukraine because its 2022 value was unavailable. The alternative-exposure models include all 39 countries; Ukraine's nominal health expenditure uses its 2021 value. The country-omission rows exclude one additional country from the 38-country PPP sample. Estimates are ratio-point differences per doubling of the exposure. Two-sided 95% CIs use HC3 covariance and t distributions, conditional on GBD point estimates. CHE=current health expenditure; PPP=purchasing power parity."),
  Table_S8 = list(title = "Country-level diagnostics for the 2022 health-expenditure model",
    legend = "Diagnostics for the region-adjusted regression of the original-scale multiple myeloma YLL:YLD ratio on natural-log PPP-adjusted current health expenditure. Analyses include 38 countries with observed expenditure, excluding Ukraine. Ratios use both-sex age-standardised GBD 2023 estimates; expenditure is per capita in current international dollars. Residuals are observed minus fitted ratios. Standardised residuals account for residual standard error and leverage. Countries are ordered by decreasing Cook's distance. E=Eastern; N=Northern; S=Southern; W=Western Europe."),
  Table_S9 = list(title = "Prevalence 5-10 years after diagnosis in five Nordic countries, 2000 and 2022",
    legend = "NORDCAN release 9.6 estimates for ICD-10 C90 in Denmark, Finland, Iceland, Norway and Sweden, for all ages and both sexes combined. Counts describe people alive five to ten years after diagnosis. Prevalence rates are per 100 000 population and are standardised to the European 2013 standard population. Five-to-ten-year counts and rates equal cumulative ten-year minus cumulative five-year prevalence; shares equal 100 × the five-to-ten-year count divided by the ten-year count. Changes are relative percentages for counts and rates and absolute percentage-point differences for shares, calculated using unrounded estimates. The fractional Finnish count reflects the source confidentiality procedure. pp=percentage points."),
  Table_S10 = list(title = "Multiple myeloma burden under alternative weighting and aggregation methods",
    legend = "Global Burden of Disease 2023 estimates for both sexes combined in 39 countries. Summaries use equal-country weights, annual national populations or populations fixed at their 2000 values. Population estimates are from the World Bank. YLL and YLD rates are expressed as age-standardised per 100 000 population. Composition calculated from mean component rates is shown separately: mean YLL/mean YLD for the ratio and 100 × mean YLD/(mean YLL+mean YLD) for the share. Rate and ratio changes are relative percentages; share changes are percentage points. Changes use unrounded estimates. Annual and fixed-population weights coincide in 2000."),
  Table_S11 = list(title = "Sex-specific multiple myeloma burden estimates, 2000 and 2022",
    legend = "Equal-country means of Global Burden of Disease 2023 estimates for females and males separately in 39 countries. YLL and YLD rates are expressed as age-standardised per 100 000 population. Country-level YLD shares of DALYs and YLL:YLD ratios were calculated before averaging. Absolute changes are rate differences, percentage points for shares or ratio points. Relative changes compare the unrounded 2000 and 2022 means and are expressed as percentages, including changes in YLD share."),
  Table_S12 = list(title = "Alternative summaries of multiple myeloma burden changes and country-exclusion sensitivity, 2000-2022",
    legend = "Global Burden of Disease 2023 estimates for both sexes combined, with countries paired across endpoints. All entries are relative percentage changes, including changes in YLD share. Change in mean compares equal-country arithmetic means in 2000 and 2022. The mean and median columns summarise country-specific percentage changes; the geometric summary is 100 × (exp(mean ln(2022 value/2000 value)) -1). Country ratios and shares are calculated before aggregation. The country-omission range gives the minimum and maximum change in the group mean after omitting each country in turn; these are sensitivity ranges, not confidence intervals. Underlying rates are age-standardised."),
  Table_S13 = list(title = "Multiple myeloma burden changes over alternative study periods",
    legend = "GBD 2023 estimates for both sexes combined in 39 European countries, summarised using equal-country weights or annual World Bank national population weights. Rates are age-standardised and expressed per 100 000 population. Country YLL:YLD ratios and YLD shares of DALYs were calculated before averaging. Start and end values refer to the first and last years of each period. Absolute changes are rate differences, ratio points or percentage points for shares. Total changes compare endpoint means; total and annualised changes are relative percentages, including changes in YLD share. Annualised changes are the constant compound annual changes corresponding to the endpoint change over 22 years for 2000-2022, 19 years for 2000-2019 and three years for 2019-2022. pp=percentage points."),
  Table_S14 = list(title = "Regional changes in multiple myeloma burden from country-clustered longitudinal models, 2000-2022",
    legend = "Percentage changes in age-standardised YLL and YLD rates and YLL:YLD ratios, using female and male GBD 2023 series from 39 countries. Models of log age-standardised YLL and YLD rates and log YLL:YLD ratios include country-sex fixed intercepts and regional natural cubic splines. Shared-trend models specify the same regional time trend for female and male series, using two, three or four spline degrees of freedom. Separate-trend models allow female and male regional trends to differ and use three spline degrees of freedom. Percentage changes equal 100 × [exp(log-scale endpoint contrast) - 1] and describe fitted trajectories. Pointwise 95% CIs use country-clustered CR2 covariance and Satterthwaite degrees of freedom, conditional on the working model, GBD point estimates and independent country clusters. Female and male series from one country form one cluster. Within each row, the displayed effective degrees of freedom apply to all three outcomes. An asterisk denotes effective degrees of freedom below 10. CI=confidence interval; df=degrees of freedom; CR2=small-sample cluster-robust covariance correction."),
  Table_S15 = list(title = "Cross-source correlations of multiple myeloma incidence, mortality and prevalence estimates.",
    legend = "Pearson and Spearman correlations between paired national age-standardised rates for both sexes combined. Incidence and mortality comparisons use GBD and GLOBOCAN estimates for 2022 in 39 countries. Prevalence compares GBD ten-year prevalence for 2020 with ECIS/EUROCARE-6 complete prevalence at 1 January 2020 in 30 countries with source-reported national rates. GBD, GLOBOCAN and ECIS rates use the GBD world, 1966 Segi-Doll world and European 2013 standard populations, respectively. The published GBD MM mapping includes ICD-10 C88 as well as C90 codes; GLOBOCAN uses C90, and ECIS uses ICD-O-3 morphologies 9731-9734. The UK is excluded from the prevalence comparison because aggregation of its four nations provided national counts and a crude rate, but no national age-standardised rate. Correlations describe cross-country associations between differently defined measures; agreement in absolute values was not assessed.")
)

# # Statistical review of the country-level burden trends
# These helpers distinguish a fixed-country descriptive result from a model
# interval. Country-sex fixed intercepts absorb persistent level differences.
# Country-clustered inference allows the residuals within a country to be related
# across years and sexes. The intervals describe uncertainty under the fitted
# model. Propagating uncertainty in the GBD estimates requires matched GBD draws.
#
# ## Inputs, outputs and use
# Source R/quality_checks.R first. Input tables need country, region, sex, year
# and positive outcome values. Functions return data frames or fitted models.
# scripts/11_model_inference_review.R fits the models and saves their outputs.
# The model intervals use clubSandwich's CR2 adjustment and Satterthwaite degrees

# ## Summarise the observed endpoint changes on a fixed country panel
# The main estimand is the percentage change in arithmetic mean country values.
# A mean country percentage change and a geometric mean change are also returned
# because they answer different questions. All countries have equal weight.
# The endpoint summary describes the complete set of included countries.
# Country-deletion ranges show how strongly individual countries affect it.
paired_country_endpoints <- function(data, metrics, years = c(2000, 2022)) {
  require_columns(data, c("iso3", "region", "sex", "year", metrics), "endpoint data")
  if (length(years) != 2L || any(!is.finite(years)) || years[1] >= years[2])
    stop("Supply two ordered endpoint years.", call. = FALSE)
  if (!length(metrics) || anyDuplicated(metrics))
    stop("Supply a nonempty set of distinct endpoint metrics.", call. = FALSE)
  check_keys(data, c("iso3", "sex", "year"), "endpoint data")
  check_keys(unique(data[c("iso3", "region")]), "iso3", "country-region assignment")
  check_numeric(data, metrics, "endpoint data", positive = TRUE)
  require_columns(data, "country", "endpoint data")
  x <- data[data$year %in% years, ]
  check_complete_panel(x, years = years, label = "paired endpoints")
  check_keys(unique(x[c("iso3", "country")]), "iso3", "country names")
  keys <- c("iso3", "country", "region", "sex")
  first <- x[x$year == years[1], c(keys, metrics)]
  last <- x[x$year == years[2], c(keys, metrics)]
  paired <- merge(first, last, by = keys, suffixes = c("_first", "_last"))
  if (nrow(paired) != nrow(first)) stop("Endpoint country identifiers do not match.", call. = FALSE)

  # ### Keep each country's paired observations together
  # The ratio of the two means uses the same countries at both dates. A country
  # deletion removes both observations before recalculating the entire summary.
  # The deletion range shows how the estimate changes when each country is removed.
  rows <- lapply(metrics, function(metric) {
    data.frame(paired[keys], metric = metric,
      value_first = paired[[paste0(metric, "_first")]],
      value_last = paired[[paste0(metric, "_last")]])
  })
  country <- do.call(rbind, rows)
  country$percent_change <- 100 * (country$value_last / country$value_first - 1)
  country$log_change <- log(country$value_last) - log(country$value_first)
  grouped <- split(country, interaction(country$metric, country$sex, drop = TRUE))
  summaries <- lapply(grouped, function(d) {
    do.call(rbind, lapply(c("All included countries", sort(unique(d$region))), function(group) {
      a <- if (group == "All included countries") d else d[d$region == group, ]
      n <- nrow(a)
      if (n < 3L) stop("Endpoint influence review needs at least three countries per group.", call. = FALSE)
      changes <- vapply(seq_len(n), function(i) {
        100 * (mean(a$value_last[-i]) / mean(a$value_first[-i]) - 1)
      }, numeric(1))
      data.frame(metric = a$metric[1], sex = a$sex[1], group = group, n_countries = n,
        first_year = years[1], last_year = years[2], mean_first = mean(a$value_first),
        mean_last = mean(a$value_last), absolute_change = mean(a$value_last) - mean(a$value_first),
        percent_change_mean_values = 100 * (mean(a$value_last) / mean(a$value_first) - 1),
        mean_country_percent_change = mean(a$percent_change),
        geometric_mean_percent_change = 100 * expm1(mean(a$log_change)),
        median_country_percent_change = stats::median(a$percent_change),
        n_countries_increasing = sum(a$percent_change > 0),
        deletion_min_percent_change = min(changes), deletion_max_percent_change = max(changes),
        most_downward_deletion = a$iso3[which.min(changes)],
        most_upward_deletion = a$iso3[which.max(changes)],
        uncertainty_scope = "Fixed-country description. Deletion ranges show how the result changes when each country is omitted")
    }))
  })
  list(country = country, summary = do.call(rbind, summaries))
}

# ## Fit a transparent working model for within-country change
# Each country-sex series has its own intercept. Natural splines describe regional
# time patterns. Three spline degrees of freedom match the original choice.
# Two and four check sensitivity to the flexibility of the time curve. These
# choices are specified in advance and reviewed together.
# The common-sex model retains the original shared proportional trend. The other
# model gives each region-sex group its own curve to assess that constraint.
fit_country_fixed_spline <- function(data, outcome, spline_df = 3L, sex_specific = FALSE) {
  require_columns(data, c("iso3", "region", "sex", "year", outcome), "spline data")
  if (length(outcome) != 1L || !is.character(outcome) || !outcome %in% names(data))
    stop("Supply one outcome column name.", call. = FALSE)
  if (length(spline_df) != 1L || !spline_df %in% 2:4)
    stop("Spline degrees of freedom must be 2, 3 or 4.", call. = FALSE)
  if (length(sex_specific) != 1L || !is.logical(sex_specific) || is.na(sex_specific))
    stop("sex_specific must be TRUE or FALSE.", call. = FALSE)
  d <- data[data$sex %in% c("Male", "Female"), ]
  check_complete_panel(d, years = 2000:2022, expected_sexes = c("Male", "Female"), label = "spline panel")
  check_keys(unique(d[c("iso3", "region")]), "iso3", "spline country-region assignment")
  check_numeric(d, outcome, "spline outcome", positive = TRUE)
  counts <- table(unique(d[c("iso3", "region")])$region)
  if (any(counts < 3L)) stop("Each region needs at least three countries for the model review.", call. = FALSE)
  d <- d[order(d$iso3, d$sex, d$year), ]
  d$year_c <- d$year - 2000
  d$region <- factor(d$region)
  d$sex <- factor(d$sex, levels = c("Male", "Female"))
  d$series_id <- factor(interaction(d$iso3, d$sex, drop = TRUE, lex.order = TRUE))
  d$curve_group <- if (sex_specific) interaction(d$region, d$sex, drop = TRUE) else d$region
  d$response <- log(d[[outcome]])
  formula <- stats::as.formula(paste0("response ~ 0 + series_id + splines::ns(year_c, df = ",
                                     spline_df, "):curve_group"))
  fit <- stats::lm(formula, data = d, na.action = stats::na.fail, x = TRUE, y = TRUE)
  if (fit$rank != ncol(fit$x) || any(!is.finite(stats::coef(fit))))
    stop("The fixed-effect spline design is not identifiable.", call. = FALSE)
  list(fit = fit, data = d, outcome = outcome, spline_df = spline_df, sex_specific = sex_specific)
}

# ## Use the fitted spline basis for paired endpoint contrasts
# Averaging design rows over the same countries cancels their fixed intercepts.
# terms(fit) retains the fitted spline knots when evaluating the endpoints.
# Manual predictions are checked against lm to confirm the same design is used.
country_spline_contrasts <- function(model) {
  fit <- model$fit
  d <- model$data
  groups <- unique(d[c("region", "sex")])
  design <- function(x) stats::model.matrix(stats::delete.response(stats::terms(fit)),
    data = x, contrasts.arg = fit$contrasts, xlev = fit$xlevels)
  contrasts <- lapply(seq_len(nrow(groups)), function(i) {
    a <- d[d$year == 2000 & d$region == groups$region[i] & d$sex == groups$sex[i], ]
    b <- a
    b$year <- 2022
    b$year_c <- 22
    X_first <- design(a)
    X_last <- design(b)
    discrepancy <- max(abs(as.numeric(X_last %*% stats::coef(fit)) - stats::predict(fit, newdata = b)))
    if (!is.finite(discrepancy) || discrepancy > 1e-9)
      stop("Manual and native lm predictions disagree.", call. = FALSE)
    colMeans(X_last - X_first)
  })
  list(matrix = do.call(rbind, contrasts), groups = groups)
}

# ## Form country-clustered, small-sample conditional intervals
# CR2 allows arbitrary residual dependence within an ISO3 country, including
# between sexes. Countries are assumed independent conditional on the design.
# Satterthwaite degrees of freedom are contrast-specific because only the region's
# countries inform its change. Each interval describes one contrast under the
# fitted model. GBD draw uncertainty requires a separate analysis. A low-df flag
# highlights contrasts supported by few effective degrees of freedom for review.
country_clustered_changes <- function(model) {
  if (!requireNamespace("clubSandwich", quietly = TRUE))
    stop("The inference review needs clubSandwich. See README.md.", call. = FALSE)
  contrast <- country_spline_contrasts(model)
  V <- clubSandwich::vcovCR(model$fit, cluster = model$data$iso3, type = "CR2")
  result <- clubSandwich::linear_contrast(model$fit, vcov = V, contrasts = contrast$matrix,
                                         test = "Satterthwaite", p_values = FALSE)
  expected <- c("Est", "SE", "df", "CI_L", "CI_U")
  require_columns(result, expected, "clubSandwich contrasts")
  # An independent matrix calculation checks that each reported SE uses the
  # complete covariance. The ratio uses its fitted log-ratio response, preserving
  # the relationship between YLL and YLD in that model.
  manual_se <- sqrt(diag(contrast$matrix %*% V %*% t(contrast$matrix)))
  if (max(abs(result$SE - manual_se)) > 1e-9 || any(!is.finite(as.matrix(result[expected]))) || any(result$df <= 0))
    stop("The clustered endpoint intervals failed numerical checks.", call. = FALSE)
  n_country <- vapply(as.character(contrast$groups$region), function(region) {
    length(unique(model$data$iso3[model$data$region == region]))
  }, integer(1))
  data.frame(contrast$groups, outcome = model$outcome, spline_df = model$spline_df,
    trend_assumption = if (model$sex_specific) "Separate region-sex trends" else "Common sex trend within region",
    n_countries = n_country, n_total_country_clusters = length(unique(model$data$iso3)),
    log_change = result$Est, se_log = result$SE, df_satterthwaite = result$df,
    percent_change = 100 * expm1(result$Est),
    conf_low = 100 * expm1(result$CI_L), conf_high = 100 * expm1(result$CI_U),
    low_effective_df_review = result$df < 10,
    uncertainty_scope = "Pointwise country-clustered working-model interval conditional on GBD point estimates and independent countries",
    prediction_estimand = "Smoothed within-country log change, exponentiated. Not change in arithmetic mean rates",
    check.names = FALSE)
}

# ## Inspect the working mean structure without an AR1 whitening assumption
# Residual correlations and systematic year patterns can reveal a poor smooth
# mean. CR2 allows correlated residuals within a country. The adequacy of the
# fitted mean and the assumption of independent countries need separate review.
country_spline_diagnostics <- function(model) {
  d <- model$data
  d$residual <- as.numeric(stats::residuals(model$fit))
  series <- split(d, d$series_id)
  serial <- do.call(rbind, lapply(series, function(a) {
    a <- a[order(a$year), ]
    r <- a$residual
    data.frame(iso3 = a$iso3[1], region = a$region[1], sex = a$sex[1],
      residual_sd_log = stats::sd(r),
      lag1_residual_correlation = if (stats::sd(r[-1]) > 0 && stats::sd(r[-length(r)]) > 0)
        stats::cor(r[-1], r[-length(r)]) else NA_real_)
  }))
  patterns <- stats::aggregate(residual ~ region + sex + year, d, mean)
  list(series = serial, year_patterns = patterns)
}

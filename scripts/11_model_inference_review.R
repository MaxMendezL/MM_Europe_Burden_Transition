# # A statistical review of the burden trends
# This produces fixed-panel descriptive endpoints and country-clustered working
# model intervals in a separate folder beside the primary results. The review
# assesses sensitivity to the original AR1 covariance assumptions. Each interval
# carries a description of its assumptions.
# Run from the project root: Rscript scripts/11_model_inference_review.R.
#
# ## Inputs, outputs and prerequisites
# Input is the processed analysis master and tracked country dictionary. The review
# uses clubSandwich, installed separately from the original pipeline packages.
# CSVs, a figure, session information and input/code
# checksums go to outputs/inference/<run>. Missing or malformed data stop the run.
source("R/quality_checks.R")
source("R/model_inference.R")
for (p in c("clubSandwich", "ggplot2")) if (!requireNamespace(p, quietly = TRUE))
  stop("The inference review needs ", p, ". See the additional-analysis instructions in README.md.", call. = FALSE)
paths <- c("data_clean/analysis_master_mm_europe_2000_2022.csv", "data_clean/country_definitions.csv")
if (!all(file.exists(paths))) stop("The inference review needs the analysis master and country dictionary.")
master <- read.csv(paths[1], check.names = FALSE)
dictionary <- read.csv(paths[2], check.names = FALSE)
check_rate_panel(master)
check_cohort_dictionary(master, dictionary)
run_id <- paste0(format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"), "-", Sys.getpid())
out <- file.path("outputs", "inference", run_id)
dir.create(out, recursive = TRUE)
writeLines("Running", file.path(out, "RUN_STATUS.txt"))
write_result <- function(x, name) write.csv(x, file.path(out, paste0(name, ".csv")), row.names = FALSE, na = "NA")
code <- c("scripts/11_model_inference_review.R", "R/model_inference.R", "R/quality_checks.R")
# The existing nlme change table is an optional comparison input. Record its
# current bytes when present. Its original run provenance remains in that run's
# manifest. The new checksum identifies the comparison file read by this run.
previous <- "outputs/tables/table_s14_longitudinal_model_based_changes.csv"
manifest_paths <- c(paths, code, if (file.exists(previous)) previous else character())
write_result(data.frame(path = manifest_paths, md5 = unname(tools::md5sum(manifest_paths))), "input_and_code_manifest")

# ## Describe the included countries before modeling
# Include Both, Male and Female in separate descriptive summaries. The models
# use Male and Female rows, with dependence handled within countries. Prevalence and component rates
# retain their units. Share changes are also exported as percentage points.
metrics <- c("yll_rate", "yld_rate", "prevalence_rate", "yll_yld_ratio", "yld_share_dalys")
endpoints <- paired_country_endpoints(master, metrics)
endpoints$summary$absolute_change_percentage_points <- ifelse(
  endpoints$summary$metric == "yld_share_dalys", 100 * endpoints$summary$absolute_change, NA_real_)
write_result(endpoints$country, "paired_country_endpoint_changes")
write_result(endpoints$summary, "fixed_panel_endpoint_summary")

# ## Compare a bounded set of working mean structures
# Three spline degrees of freedom are the reference. Two and four assess shape
# sensitivity for the common-sex model. The separate-sex candidate assesses the
# original constraint at three degrees of freedom. All four specifications are
# reported as planned checks of the assumed mean trajectory.
specifications <- data.frame(spline_df = c(3L, 3L, 2L, 4L), sex_specific = c(FALSE, TRUE, FALSE, FALSE))
models <- changes <- serial <- patterns <- list()
for (outcome in c("yll_rate", "yld_rate", "yll_yld_ratio")) {
  for (i in seq_len(nrow(specifications))) {
    message("Reviewing ", outcome, ", spline df ", specifications$spline_df[i],
            ", separate sex trends: ", specifications$sex_specific[i])
    model <- fit_country_fixed_spline(master, outcome, specifications$spline_df[i], specifications$sex_specific[i])
    key <- paste(outcome, specifications$spline_df[i], specifications$sex_specific[i], sep = "-")
    models[[key]] <- model
    changes[[key]] <- country_clustered_changes(model)
    diagnostic <- country_spline_diagnostics(model)
    add_labels <- function(x) transform(x, outcome = outcome, spline_df = model$spline_df,
                                        sex_specific = model$sex_specific)
    serial[[key]] <- add_labels(diagnostic$series)
    patterns[[key]] <- add_labels(diagnostic$year_patterns)
  }
}
changes <- do.call(rbind, changes)
write_result(changes, "country_clustered_endpoint_changes")
write_result(do.call(rbind, serial), "unwhitened_residual_series_diagnostics")
write_result(do.call(rbind, patterns), "mean_residual_by_year")

# ## Check the algebra linking the ratio and its components
# On the same linear design, log(YLL/YLD) equals log(YLL) minus log(YLD). Their
# fitted contrasts must obey this identity too. This prevents treating the ratio
# as independent confirmation. Its SE comes from the directly fitted ratio
# response and country-clustered residuals. YLL and YLD retain their shared
# information through the directly fitted log-ratio response.
identity <- do.call(rbind, lapply(seq_len(nrow(specifications)), function(i) {
  key <- function(outcome) paste(outcome, specifications$spline_df[i], specifications$sex_specific[i], sep = "-")
  difference <- stats::coef(models[[key("yll_rate")]]$fit) - stats::coef(models[[key("yld_rate")]]$fit) -
    stats::coef(models[[key("yll_yld_ratio")]]$fit)
  maximum <- max(abs(difference))
  if (!is.finite(maximum) || maximum > 1e-9) stop("The fitted log-ratio identity failed.")
  data.frame(spline_df = specifications$spline_df[i], sex_specific = specifications$sex_specific[i],
             maximum_coefficient_identity_difference = maximum)
}))
write_result(identity, "log_ratio_identity_check")

# ## Compare models only where the estimands are related
# The original nlme log-scale changes and the common-sex FE reference can be
# compared as modeling sensitivities. Both estimate change in fitted log-scale
# trajectories. The primary arithmetic mean endpoint change is reported separately.
# Original interval concerns stay attached to the comparison.
if (file.exists(previous)) {
  old <- read.csv(previous, check.names = FALSE)
  old$outcome <- c("YLL rate" = "yll_rate", "YLD rate" = "yld_rate", "YLL:YLD ratio" = "yll_yld_ratio")[old$outcome]
  require_columns(old, c("outcome", "region", "sex", "percent_change", "covariance_review_required"), "original model changes")
  check_keys(old, c("outcome", "region", "sex"), "original model changes")
  reference <- changes[changes$spline_df == 3 & changes$trend_assumption == "Common sex trend within region", ]
  comparison <- merge(reference, old, by = c("outcome", "region", "sex"), suffixes = c("_cr2", "_original"))
  if (nrow(comparison) != nrow(reference)) stop("Original and sensitivity model rows do not match.")
  write_result(comparison, "original_and_country_clustered_comparison")
}

# ## Display conditional intervals with their scope in the caption
# The common-sex model has identical proportional changes for Male and Female.
# Plot one row per region for that specification, plus the separate-sex candidate.
# The figure contains pointwise conditional intervals, with no significance marks.
plot_data <- changes[changes$spline_df == 3 &
  (changes$trend_assumption == "Separate region-sex trends" | changes$sex == "Male"), ]
plot_data$curve <- ifelse(plot_data$trend_assumption == "Common sex trend within region", "Common sex trend", as.character(plot_data$sex))
# Use readable outcome names and separate panel ranges so the ratio intervals
# remain visible beside the much wider component intervals. The caption states
# that the ranges differ, and the same percentage-change unit is used throughout.
outcome_labels <- c(yll_rate = "YLL rate", yld_rate = "YLD rate", yll_yld_ratio = "YLL:YLD ratio")
plot_data$outcome_label <- factor(outcome_labels[plot_data$outcome], levels = unname(outcome_labels))
p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = region, y = percent_change, colour = curve)) +
  ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "grey55") +
  ggplot2::geom_pointrange(ggplot2::aes(ymin = conf_low, ymax = conf_high), position = ggplot2::position_dodge(width = .5)) +
  ggplot2::facet_wrap(~ outcome_label, scales = "free", nrow = 1) +
  ggplot2::coord_flip() + ggplot2::theme_bw(base_size = 10) +
  ggplot2::labs(x = NULL, y = "Smoothed change, 2000–2022 (%)", colour = NULL,
    caption = "Panel ranges differ. Country-sex fixed intercepts. Country-clustered CR2 / Satterthwaite pointwise 95% intervals.\nConditional on GBD point estimates and independent countries. Source uncertainty requires matched GBD draws.") +
  ggplot2::theme(legend.position = "bottom")
# Cairo preserves the punctuation in the scientific labels. A PNG copy makes
# the saved figure easy to inspect without depending on a PDF viewer.
ggplot2::ggsave(file.path(out, "country_clustered_model_changes.pdf"), p,
                device = grDevices::cairo_pdf, width = 12, height = 5)
ggplot2::ggsave(file.path(out, "country_clustered_model_changes.png"), p, width = 12, height = 5, dpi = 160)

# Save the session and completion record.
capture.output(sessionInfo(), file = file.path(out, "session_info.txt"))
writeLines("Completed", file.path(out, "RUN_STATUS.txt"))
writeLines(out, file.path("outputs", "inference", "LATEST.txt"))
message("Statistical review completed: ", out)

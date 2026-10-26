# The shifting burden of multiple myeloma in Europe
# 08. Descriptive period comparisons

source("scripts/01_project_setup.R")
source(here::here("R", "additional_analyses.R"))
master_path <- here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
if (!file.exists(master_path)) stop("Additional checks need the analysis master. Run script 05 to create the processed inputs in data_clean/.", call. = FALSE)
# ### Establish the primary panel used by the supplementary checks
# Both-sex rows provide one observation per country-year. Adding male, female
# and both-sex counts together would count the same population more than once.
master <- readr::read_csv(master_path, show_col_types = FALSE)
check_rate_panel(master)
check_cohort_dictionary(master, country_dictionary)
both <- as.data.frame(master[master$sex == "Both", ])
# ### Separate supplementary runs
# Added a dated run directory and completion marker for the new analyses.
# This keeps an incomplete attempt distinguishable from a completed output set.
run_dir <- here::here("outputs", "additional", paste0(format(Sys.time(), "%Y%m%dT%H%M%S"), "-", Sys.getpid()))
dir.create(run_dir, recursive = TRUE)
writeLines("RUNNING: use this folder after completion is recorded and manifest.csv has been written.", file.path(run_dir, "RUN_STATUS.txt"))
manifest <- data.frame(module = character(), status = character(), detail = character())
add_status <- function(module, status, detail) {
  manifest <<- rbind(manifest, data.frame(module = module, status = status, detail = detail))
}
write_result <- function(data, filename) readr::write_csv(data, file.path(run_dir, filename))
record_input(master_path, "additional analysis master", output_dir = run_dir)
metrics <- c("incidence_rate", "prevalence_rate", "deaths_rate", "yll_rate", "yld_rate", "yll_yld_ratio", "yld_share_dalys")
# ### Comparisons across study periods
# Added 2000–2019 and 2019–2022 beside the full-period comparison.
# Both country summaries are retained so sensitivity to weighting is visible.
periods <- rbind(period_comparisons(both, metrics), period_comparisons(both, metrics, weighted = TRUE))
write_result(periods, "period_comparisons.csv")
add_status("Period comparisons", "Completed", "2000-2022, 2000-2019 and 2019-2022 on complete country panels; point estimates only")
# ### Show annualised endpoint comparisons
# The plot displays point estimates for prevalence, YLL and YLD by period.
# Facet scales differ because these are different measures. There are no fitted
# treatment effects or uncertainty bands in this descriptive comparison.
plot_data <- periods[periods$metric %in% c("yll_rate", "yld_rate", "prevalence_rate"), ]
plot_data$metric_label <- factor(plot_data$metric, levels = c("prevalence_rate", "yld_rate", "yll_rate"),
                                 labels = c("Prevalence", "Years lived with disability", "Years of life lost"))
plot_data$period <- paste(plot_data$start_year, plot_data$end_year, sep = " to ")
p <- ggplot2::ggplot(plot_data, ggplot2::aes(period, annualised_percent_change, colour = estimand)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey70") + ggplot2::geom_point(size = 2.5, position = ggplot2::position_dodge(width = .3)) +
  ggplot2::facet_wrap(~ metric_label, scales = "free_y") +
  ggplot2::labs(x = NULL, y = "Annualised change (%)", colour = "Summary",
                caption = "Descriptive endpoint changes calculated from source point estimates.") +
  ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(legend.position = "bottom", axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
save_plot_pdf(p, "period_comparisons.pdf", width = 10, height = 5, path = run_dir)

write_result(manifest, "manifest.csv")
writeLines(capture.output(utils::sessionInfo()), file.path(run_dir, "session_info.txt"))
writeLines("COMPLETED", file.path(run_dir, "RUN_STATUS.txt"))
writeLines(run_dir, here::here("outputs", "additional", "LATEST.txt"))

# # Burden trajectories by fixed expenditure group
# Fixed groups use each country's mean observed PPP expenditure in 2000-2022.
# Only complete 23-year exposure series enter the groups. Annual incidence, YLL
# and YLD are equal-country means. Full-period grouping is descriptive, and its
# results should be interpreted as patterns among these countries.
#
# Inputs: the rebuilt analysis master. Outputs: assignments, coverage and annual
# trajectories in outputs/tables, and a figure in outputs/figures. The figure has
# no manuscript number until its placement is agreed. Run from the project root:
# Rscript scripts/23_expenditure_tertile_trajectories.R
source("scripts/01_project_setup.R")
source("R/expenditure_groups.R")
master <- readr::read_csv(here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv"), show_col_types = FALSE)
result <- expenditure_groups(master)
write_table(result$coverage, "expenditure_tertile_coverage.csv")
write_table(result$assignment, "expenditure_tertile_assignment.csv")
write_table(result$trajectories, "expenditure_tertile_trajectories.csv")
plot_data <- result$trajectories %>% dplyr::mutate(
  outcome = factor(outcome, levels = c("incidence_rate", "yll_rate", "yld_rate"), labels = c("Incidence", "YLL", "YLD")),
  group = factor(group, levels = c("Lower expenditure", "Middle expenditure", "Higher expenditure")))
p <- ggplot2::ggplot(plot_data, ggplot2::aes(year, mean_rate, colour = group)) +
  ggplot2::geom_line(linewidth = 0.8) + ggplot2::facet_wrap(~outcome, scales = "free_y") +
  ggplot2::scale_colour_manual(values = c("#2166AC", "#666666", "#B2182B")) +
  ggplot2::labs(x = "Year", y = "Mean age-standardised rate per 100,000", colour = NULL,
    title = "Burden trajectories by fixed expenditure group",
    subtitle = "Groups use mean observed PPP expenditure over 2000-2022",
    caption = paste0(nrow(result$assignment), " countries have complete observed expenditure for all 23 years.\n",
      "Equal-country means. Fixed full-period groups provide descriptive context. Sources: GBD 2023; World Bank SH.XPD.CHEX.PP.CD.")) +
  ggplot2::theme_classic(base_size = 11) + ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(here::here("outputs", "figures", "figure_expenditure_tertile_trajectories.pdf"), p, width = 11, height = 4.6, bg = "white")
message("Expenditure groups: ", nrow(result$assignment), " complete countries. Coverage records retain all ", nrow(result$coverage), " countries.")

# ## Reproduce the baseline grouping used in the manuscript Results
# The full manuscript specifies expenditure in 2000. These outputs keep that
# definition separate from the full-period sensitivity above. Groups stay fixed
# while annual burden rates change. The endpoint and pattern tables provide the
# exact denominators and values needed to replace the Results paragraph.
baseline <- expenditure_groups(master, grouping = "baseline")
write_table(baseline$coverage, "expenditure_baseline_tertile_coverage.csv")
write_table(baseline$assignment, "expenditure_baseline_tertile_assignment.csv")
write_table(baseline$trajectories, "expenditure_baseline_tertile_trajectories.csv")
endpoints <- baseline$trajectories %>% dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(group, outcome, n_countries, year, mean_rate) %>%
  tidyr::pivot_wider(names_from = year, values_from = mean_rate, names_prefix = "rate_") %>%
  dplyr::mutate(percent_change = 100 * (rate_2022 / rate_2000 - 1))
write_table(endpoints, "expenditure_baseline_tertile_endpoint_changes.csv")
patterns <- master %>% dplyr::filter(sex == "Both", year %in% c(2000, 2022)) %>%
  dplyr::inner_join(baseline$assignment %>% dplyr::select(iso3, group), by = "iso3") %>%
  dplyr::select(iso3, group, year, yll_rate, yld_rate) %>%
  tidyr::pivot_wider(names_from = year, values_from = c(yll_rate, yld_rate)) %>%
  dplyr::mutate(pattern = dplyr::case_when(
    yll_rate_2022 > yll_rate_2000 & yld_rate_2022 > yld_rate_2000 ~ "Both increased",
    yll_rate_2022 < yll_rate_2000 & yld_rate_2022 > yld_rate_2000 ~ "YLL decreased; YLD increased",
    yll_rate_2022 < yll_rate_2000 & yld_rate_2022 < yld_rate_2000 ~ "Both decreased",
    TRUE ~ "Other or unchanged"))
write_table(patterns, "expenditure_baseline_country_patterns.csv")
write_table(patterns %>% dplyr::count(group, pattern, name = "n_countries"),
  "expenditure_baseline_tertile_pattern_counts.csv")
baseline_plot <- baseline$trajectories %>% dplyr::mutate(
  outcome = factor(outcome, levels = c("incidence_rate", "yll_rate", "yld_rate"), labels = c("Incidence", "YLL", "YLD")),
  group = factor(group, levels = c("Lower expenditure", "Middle expenditure", "Higher expenditure")))
p_baseline <- p
p_baseline$data <- baseline_plot
p_baseline <- p_baseline + ggplot2::labs(
  title = "Burden trajectories by baseline expenditure group",
  subtitle = "Groups use observed PPP expenditure in 2000",
  caption = paste0(nrow(baseline$assignment), " countries with observed baseline expenditure. Equal-country means.\n",
    "Fixed baseline groups describe subsequent trajectories. Sources: GBD 2023; World Bank SH.XPD.CHEX.PP.CD."))
ggplot2::ggsave(here::here("outputs", "figures", "figure_expenditure_baseline_tertile_trajectories.pdf"),
  p_baseline, width = 11, height = 4.6, bg = "white")
message("Baseline expenditure groups: ", nrow(baseline$assignment), " countries.")

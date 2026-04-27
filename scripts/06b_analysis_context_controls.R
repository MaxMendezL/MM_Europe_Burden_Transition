# ============================================================
# The Shifting burden of MM in Europe
# 06b. Contextual control analysis:
# Multiple myeloma vs CML vs pancreatic cancer
# ============================================================

source("scripts/01_project_setup.R")

# ------------------------------------------------------------
# Input
# ------------------------------------------------------------
path_gbd_controls <- here::here("data_clean", "gbd_controls_master_europe_2000_2022.csv")

if (!file.exists(path_gbd_controls)) {
  stop(
    "Run the control-disease import/cleaning step first. Missing:\n",
    path_gbd_controls,
    call. = FALSE
  )
}

df_controls <- readr::read_csv(path_gbd_controls, show_col_types = FALSE)

# ------------------------------------------------------------
# Shared theme
# ------------------------------------------------------------
theme_mm <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position  = "top",
      plot.title       = ggplot2::element_text(face = "bold"),
      plot.subtitle    = ggplot2::element_text(colour = "grey40"),
      strip.text       = ggplot2::element_text(face = "bold")
    )
}

cause_colours <- c(
  "Multiple myeloma" = "#1b9e77",
  "Chronic myeloid leukemia" = "#7570b3",
  "Pancreatic cancer" = "#d95f02"
)

# ------------------------------------------------------------
# Restrict to both sexes and target diseases
# NOTE: comparator uses age-standardised, both-sexes estimates
# and computes Europe-wide summaries as unweighted country means,
# matching the method used in the main MM analysis (script 06).
# ------------------------------------------------------------
target_causes <- c(
  "Multiple myeloma",
  "Chronic myeloid leukemia",
  "Pancreatic cancer"
)

df_controls_both <- df_controls %>%
  dplyr::filter(
    sex == "Both",
    cause %in% target_causes,
    !is.na(region))

message("Rows in comparator dataset: ", nrow(df_controls_both))
message("Causes included: ", paste(sort(unique(df_controls_both$cause)), collapse = " | "))
if ("age_group" %in% names(df_controls_both)) {
  message("Age groups included: ", paste(sort(unique(df_controls_both$age_group)), collapse = " | "))
}

# ------------------------------------------------------------
# Europe-overall trends: UNWEIGHTED COUNTRY MEAN
# (same method as main analysis in script 06)
# ------------------------------------------------------------
europe_controls <- df_controls_both %>%
  dplyr::group_by(cause, year) %>%
  dplyr::summarise(
    n_countries    = dplyr::n_distinct(iso3),
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate    = mean(deaths_rate, na.rm = TRUE),
    yll_rate       = mean(yll_rate, na.rm = TRUE),
    yld_rate       = mean(yld_rate, na.rm = TRUE),
    dalys_rate     = mean(dalys_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

message("Countries per cause-year (should match main analysis ~38):")
europe_controls %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(cause, year, n_countries) %>%
  print()

# ------------------------------------------------------------
# Summary table
# ------------------------------------------------------------
controls_summary <- europe_controls %>%
  dplyr::group_by(cause) %>%
  dplyr::summarise(
    ratio_2000 = fatal_to_chronic_ratio[year == 2000][1],
    ratio_2022 = fatal_to_chronic_ratio[year == 2022][1],
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    yll_2000 = yll_rate[year == 2000][1],
    yll_2022 = yll_rate[year == 2022][1],
    yld_2000 = yld_rate[year == 2000][1],
    yld_2022 = yld_rate[year == 2022][1],
    yld_share_2000 = yld_share_dalys[year == 2000][1],
    yld_share_2022 = yld_share_dalys[year == 2022][1],
    .groups = "drop"
  ) %>%
  dplyr::arrange(desc(ratio_2022))

# ------------------------------------------------------------
# Figure 1: YLL:YLD ratio trends
# ------------------------------------------------------------
p_context_ratio <- ggplot2::ggplot(
  europe_controls,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio, colour = cause)
) +
  ggplot2::geom_line(linewidth = 1.1) +
  ggplot2::scale_colour_manual(values = cause_colours) +
  ggplot2::labs(
    title = "Contextual comparison of burden composition in Europe",
    subtitle = "All ages, both sexes: multiple myeloma versus chronic myeloid leukemia versus pancreatic cancer",
    x = "Year",
    y = "YLL:YLD ratio",
    colour = NULL
  ) +
  theme_mm()

# ------------------------------------------------------------
# Figure 2: YLL and YLD trends by cause (log scale)
# ------------------------------------------------------------
context_components <- europe_controls %>%
  dplyr::select(cause, year, yll_rate, yld_rate) %>%
  tidyr::pivot_longer(
    cols = c(yll_rate, yld_rate),
    names_to = "component",
    values_to = "rate"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll_rate = "Years of life lost",
      yld_rate = "Years lived with disability"
    )
  ) %>%
  dplyr::filter(!is.na(rate), rate > 0)

p_context_components_log <- ggplot2::ggplot(
  context_components,
  ggplot2::aes(x = year, y = rate, linetype = component)
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::facet_wrap(~ cause, scales = "free_y", ncol = 1) +
  ggplot2::scale_y_log10() +
  ggplot2::labs(
    title = "YLL and YLD trajectories for comparator cancers",
    subtitle = "All ages, both sexes, Europe (log scale)",
    x = "Year",
    y = "Rate (log scale)",
    linetype = NULL
  ) +
  theme_mm()

# ------------------------------------------------------------
# Figure 3: YLD share of DALYs
# ------------------------------------------------------------
p_context_yld_share <- ggplot2::ggplot(
  europe_controls,
  ggplot2::aes(x = year, y = yld_share_dalys, colour = cause)
) +
  ggplot2::geom_line(linewidth = 1.1) +
  ggplot2::scale_colour_manual(values = cause_colours) +
  ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  ggplot2::labs(
    title = "Relative contribution of non-fatal burden",
    subtitle = "YLD share of DALYs, all ages, both sexes, Europe",
    x = "Year",
    y = "YLD share of DALYs",
    colour = NULL
  ) +
  theme_mm()

# ------------------------------------------------------------
# Save outputs
# ------------------------------------------------------------
readr::write_csv(
  controls_summary,
  here::here("outputs", "tables", "table_s_context_comparator_summary.csv")
)

readr::write_csv(
  europe_controls,
  here::here("outputs", "tables", "context_comparator_trends_europe.csv")
)

save_plot_pdf(
  p_context_ratio,
  "figure_s_context_ratio_trends_three_cancers.pdf",
  width = 8,
  height = 5
)

save_plot_pdf(
  p_context_components_log,
  "figure_s_context_yll_yld_three_cancers_logscale.pdf",
  width = 8,
  height = 8
)

save_plot_pdf(
  p_context_yld_share,
  "figure_s_context_yld_share_dalys_three_cancers.pdf",
  width = 8,
  height = 5
)

message("Contextual comparator analysis saved.")

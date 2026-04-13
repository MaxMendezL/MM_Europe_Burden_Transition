# ============================================================
# Multiple myeloma burden in Europe
# Script 06 of 07: main analysis, figures, tables, and models
#
# Main outputs:
#   outputs/figures/*.png
#   outputs/tables/*.csv
# ============================================================

source("scripts/01_project_setup.R")

path_analysis_master <- here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
path_comparison_both <- here::here("data_clean", "comparison_2022_both_mm_sources.csv")
path_comparison_prev <- here::here("data_clean", "comparison_2020_prevalence_validation.csv")

if (!file.exists(path_analysis_master)) stop("Run script 05_build_master_dataset.R first.", call. = FALSE)
if (!file.exists(path_comparison_both)) stop("Run script 05_build_master_dataset.R first.", call. = FALSE)
if (!file.exists(path_comparison_prev)) stop("Run script 05_build_master_dataset.R first.", call. = FALSE)

df_all <- readr::read_csv(path_analysis_master, show_col_types = FALSE)
comparison_2022 <- readr::read_csv(path_comparison_both, show_col_types = FALSE)
comparison_prev_2020 <- readr::read_csv(path_comparison_prev, show_col_types = FALSE)

theme_mm <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      plot.title = ggplot2::element_text(face = "bold"),
      strip.text = ggplot2::element_text(face = "bold")
    )
}

df_both <- df_all %>%
  dplyr::filter(sex == "Both")

europe_overall <- df_both %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    dalys_rate = mean(dalys_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

regional_trends <- df_both %>%
  dplyr::group_by(region, year) %>%
  dplyr::summarise(
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

sex_region_trends <- df_all %>%
  dplyr::filter(sex %in% c("Male", "Female")) %>%
  dplyr::group_by(sex, region, year) %>%
  dplyr::summarise(
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups = "drop"
  )

region_summary <- df_both %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    ratio_2000 = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(absolute_change)

country_change <- df_both %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(
    iso3, country, region, year,
    fatal_to_chronic_ratio,
    yll_rate, yld_rate,
    deaths_rate, incidence_rate
  ) %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      fatal_to_chronic_ratio,
      yll_rate, yld_rate,
      deaths_rate, incidence_rate
    ),
    names_sep = "_"
  ) %>%
  dplyr::mutate(
    change_fatal_to_chronic_ratio = fatal_to_chronic_ratio_2022 - fatal_to_chronic_ratio_2000,
    change_yll_rate = yll_rate_2022 - yll_rate_2000,
    change_yld_rate = yld_rate_2022 - yld_rate_2000,
    change_deaths_rate = deaths_rate_2022 - deaths_rate_2000,
    change_incidence_rate = incidence_rate_2022 - incidence_rate_2000
  ) %>%
  dplyr::arrange(change_fatal_to_chronic_ratio)

ineq <- df_both %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    sd_ratio = stats::sd(fatal_to_chronic_ratio, na.rm = TRUE),
    iqr_ratio = stats::IQR(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups = "drop"
  )

model_data <- df_all %>%
  dplyr::filter(
    sex %in% c("Male", "Female"),
    !is.na(region),
    !is.na(fatal_to_chronic_ratio)
  ) %>%
  dplyr::mutate(
    year_c = year - 2000,
    sex = factor(sex, levels = c("Male", "Female")),
    region = factor(
      region,
      levels = c("Eastern Europe", "Northern Europe", "Southern Europe", "Western Europe")
    )
  )

mixed_model <- tryCatch(
  lme4::lmer(
    fatal_to_chronic_ratio ~ year_c * region * sex + (1 + year_c | iso3),
    data = model_data,
    REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  ),
  error = function(e) {
    message("Random-slope model did not converge. Falling back to random-intercept model.")
    lme4::lmer(
      fatal_to_chronic_ratio ~ year_c * region * sex + (1 | iso3),
      data = model_data,
      REML = FALSE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    )
  }
)

model_fixed_effects <- broom.mixed::tidy(
  mixed_model,
  effects = "fixed",
  conf.int = TRUE
)

# ---------------------------
# 2020 prevalence validation
# ---------------------------
has_gbd_prevalence <- "prevalence_rate" %in% names(comparison_prev_2020) &&
  sum(!is.na(comparison_prev_2020$prevalence_rate)) > 0

validation_x_name <- if (has_gbd_prevalence) "prevalence_rate" else "yld_rate"
validation_x_label <- if (has_gbd_prevalence) {
  "GBD prevalence rate (age-standardised per 100,000)"
} else {
  "GBD YLD rate (age-standardised per 100,000)"
}

prev_validation <- comparison_prev_2020 %>%
  dplyr::filter(!is.na(prevalence_asr)) %>%
  dplyr::mutate(validation_x = .data[[validation_x_name]]) %>%
  dplyr::select(country, region, iso3, validation_x, prevalence_asr) %>%
  dplyr::filter(!is.na(validation_x))

prev_validation_stats <- prev_validation %>%
  dplyr::summarise(
    n_countries = dplyr::n(),
    pearson_r = stats::cor(validation_x, prevalence_asr, use = "complete.obs", method = "pearson"),
    spearman_rho = stats::cor(validation_x, prevalence_asr, use = "complete.obs", method = "spearman")
  )

# ---------------------------
# 2022 GBD vs GLOBOCAN concordance
# ---------------------------
incidence_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(incidence_asr)) %>%
  dplyr::select(country, region, iso3, incidence_rate, incidence_asr)

mortality_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(mortality_asr)) %>%
  dplyr::select(country, region, iso3, deaths_rate, mortality_asr)

source_concordance_stats <- dplyr::bind_rows(
  tibble::tibble(
    metric = "Incidence",
    n_countries = nrow(incidence_concordance),
    pearson_r = stats::cor(incidence_concordance$incidence_rate, incidence_concordance$incidence_asr, use = "complete.obs"),
    spearman_rho = stats::cor(incidence_concordance$incidence_rate, incidence_concordance$incidence_asr, use = "complete.obs", method = "spearman")
  ),
  tibble::tibble(
    metric = "Mortality",
    n_countries = nrow(mortality_concordance),
    pearson_r = stats::cor(mortality_concordance$deaths_rate, mortality_concordance$mortality_asr, use = "complete.obs"),
    spearman_rho = stats::cor(mortality_concordance$deaths_rate, mortality_concordance$mortality_asr, use = "complete.obs", method = "spearman")
  )
)

europe_joinpoint <- europe_overall %>%
  dplyr::select(year, fatal_to_chronic_ratio)

joinpoint_breaks <- tryCatch({
  fit_lm <- stats::lm(fatal_to_chronic_ratio ~ year, data = europe_joinpoint)
  fit_seg <- segmented::segmented(fit_lm, seg.Z = ~ year, npsi = 2)
  tibble::as_tibble(as.data.frame(fit_seg$psi), rownames = "segment")
}, error = function(e) {
  tibble::tibble(segment = character(), Est. = numeric(), St.Err = numeric(), t.value = numeric())
})

fig1_data <- europe_overall %>%
  dplyr::select(year, yll_rate, yld_rate) %>%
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
  )

p1 <- ggplot2::ggplot(
  fig1_data,
  ggplot2::aes(x = year, y = rate, linetype = component)
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::labs(
    title = "Average-country multiple myeloma burden in Europe",
    subtitle = "Age-standardised YLL and YLD rates, both sexes, 2000-2022",
    x = "Year",
    y = "Rate",
    linetype = NULL
  ) +
  theme_mm()

p2 <- ggplot2::ggplot(
  sex_region_trends,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio, colour = region)
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::facet_wrap(~ sex, ncol = 2) +
  ggplot2::labs(
    title = "Fatal-to-chronic burden ratio by region and sex",
    subtitle = "Lower ratios indicate a shift away from fatal burden",
    x = "Year",
    y = "YLL:YLD ratio",
    colour = "Region"
  ) +
  theme_mm()

p3 <- country_change %>%
  dplyr::mutate(country = forcats::fct_reorder(country, change_fatal_to_chronic_ratio)) %>%
  ggplot2::ggplot(
    ggplot2::aes(x = change_fatal_to_chronic_ratio, y = country)
  ) +
  ggplot2::geom_vline(xintercept = 0, linewidth = 0.4) +
  ggplot2::geom_point(size = 2) +
  ggplot2::labs(
    title = "Change in YLL:YLD ratio from 2000 to 2022",
    subtitle = "Negative values indicate a shift away from fatal burden",
    x = "Change in YLL:YLD ratio",
    y = NULL
  ) +
  theme_mm()

p4 <- ggplot2::ggplot(
  prev_validation,
  ggplot2::aes(x = validation_x, y = prevalence_asr, label = country, colour = region)
) +
  ggplot2::geom_smooth(
    data = prev_validation,
    mapping = ggplot2::aes(x = validation_x, y = prevalence_asr),
    inherit.aes = FALSE,
    method = "lm",
    se = TRUE,
    colour = "grey30",
    fill = "grey70",
    alpha = 0.25
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 20, show.legend = FALSE) +
  ggplot2::labs(
    title = "Cross-source validation of non-fatal burden, 2020",
    subtitle = "ECIS age-standardised prevalence against the GBD non-fatal burden signal",
    x = validation_x_label,
    y = "ECIS prevalence (age-standardised per 100,000)",
    colour = "Region"
  ) +
  theme_mm()

p_s1 <- ggplot2::ggplot(
  incidence_concordance,
  ggplot2::aes(x = incidence_rate, y = incidence_asr, label = country, colour = region)
) +
  ggplot2::geom_smooth(
    data = incidence_concordance,
    mapping = ggplot2::aes(x = incidence_rate, y = incidence_asr),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 15, show.legend = FALSE) +
  ggplot2::labs(
    title = "GBD versus GLOBOCAN incidence, 2022",
    x = "GBD incidence rate",
    y = "GLOBOCAN incidence ASR",
    colour = "Region"
  ) +
  theme_mm()

p_s2 <- ggplot2::ggplot(
  mortality_concordance,
  ggplot2::aes(x = deaths_rate, y = mortality_asr, label = country, colour = region)
) +
  ggplot2::geom_smooth(
    data = mortality_concordance,
    mapping = ggplot2::aes(x = deaths_rate, y = mortality_asr),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(size = 3, max.overlaps = 15, show.legend = FALSE) +
  ggplot2::labs(
    title = "GBD versus GLOBOCAN mortality, 2022",
    x = "GBD mortality rate",
    y = "GLOBOCAN mortality ASR",
    colour = "Region"
  ) +
  theme_mm()

therapy_bands <- tibble::tibble(
  xmin = c(2000, 2005, 2016),
  xmax = c(2004, 2015, 2022),
  label = c(
    "Conventional chemotherapy",
    "Bortezomib / lenalidomide era",
    "Daratumumab era"
  )
)

p_s3 <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio, colour = region)
) +
  ggplot2::geom_rect(
    data = therapy_bands,
    ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = label),
    inherit.aes = FALSE,
    alpha = 0.12,
    show.legend = TRUE
  ) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::labs(
    title = "Regional YLL:YLD ratio with treatment-era context",
    subtitle = "Therapy eras are illustrative and should not be interpreted as causal effects",
    x = "Year",
    y = "YLL:YLD ratio",
    colour = "Region",
    fill = "Illustrative era"
  ) +
  theme_mm()

save_plot_pdf(p1, "figure_1_europe_yll_yld_trends.pdf", width = 8, height = 5)
save_plot_pdf(p2, "figure_2_region_sex_fatal_to_chronic_ratio.pdf", width = 8, height = 5)
save_plot_pdf(p3, "figure_3_country_change_fatal_to_chronic_ratio.pdf", width = 8, height = 5)
save_plot_pdf(p4, "figure_4_prevalence_validation_2020.pdf", width = 8, height = 5)

save_plot_pdf(p_s1, "figure_s1_gbd_globocan_incidence_concordance.pdf", width = 8, height = 5)
save_plot_pdf(p_s2, "figure_s2_gbd_globocan_mortality_concordance.pdf", width = 8, height = 5)
save_plot_pdf(p_s3, "figure_s3_therapy_context_ratio_by_region.pdf", width = 8, height = 5)

readr::write_csv(
  europe_overall,
  here::here("outputs", "tables", "europe_overall_average_country_both.csv")
)

readr::write_csv(
  regional_trends,
  here::here("outputs", "tables", "regional_trends_average_country_both.csv")
)

readr::write_csv(
  sex_region_trends,
  here::here("outputs", "tables", "sex_region_trends_average_country.csv")
)

readr::write_csv(
  region_summary,
  here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv")
)

readr::write_csv(
  country_change,
  here::here("outputs", "tables", "country_change_2000_2022.csv")
)

readr::write_csv(
  ineq,
  here::here("outputs", "tables", "between_country_dispersion_by_year.csv")
)

readr::write_csv(
  model_fixed_effects,
  here::here("outputs", "tables", "table_2_model_fixed_effects.csv")
)

readr::write_csv(
  prev_validation,
  here::here("outputs", "tables", "prevalence_validation_dataset_2020.csv")
)

readr::write_csv(
  prev_validation_stats,
  here::here("outputs", "tables", "prevalence_validation_stats_2020.csv")
)

readr::write_csv(
  source_concordance_stats,
  here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv")
)

readr::write_csv(
  joinpoint_breaks,
  here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv")
)

message("Saved main figures, tables, validation outputs, and model results.")

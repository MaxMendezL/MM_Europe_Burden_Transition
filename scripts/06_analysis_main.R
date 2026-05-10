# ============================================================
# The Shifting burden of MM in Europe
# 06. Main Analysis Script
# ============================================================

source("scripts/01_project_setup.R")

# ============================================================
# 1) Paths
# ============================================================

path_analysis_master <- here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
path_comparison_both <- here::here("data_clean", "comparison_2022_both_mm_sources.csv")

path_comparison_prev <- dplyr::case_when(
  file.exists(here::here("data_clean", "comparison_2020_prevalence_concordance.csv")) ~
    here::here("data_clean", "comparison_2020_prevalence_concordance.csv"),
  file.exists(here::here("data_clean", "comparison_2020_prevalence_validation.csv")) ~
    here::here("data_clean", "comparison_2020_prevalence_validation.csv"),
  TRUE ~ NA_character_
)

path_wb_rankings <- here::here("data_clean", "world_bank_country_rankings.csv")

if (!file.exists(path_analysis_master)) {
  stop("Run script 05_build_master_dataset.R first. Missing: ", path_analysis_master, call. = FALSE)
}

if (!file.exists(path_comparison_both)) {
  stop("Run script 05_build_master_dataset.R first. Missing: ", path_comparison_both, call. = FALSE)
}

if (is.na(path_comparison_prev) || !file.exists(path_comparison_prev)) {
  stop("Run script 05_build_master_dataset.R first. Missing prevalence concordance file.", call. = FALSE)
}

sii_available <- file.exists(path_wb_rankings)

if (!sii_available) {
  message("World Bank / health expenditure ranking file not found. Figure 3 and SII analyses will be skipped.")
}

# ============================================================
# 2) Load data
# ============================================================

df_all <- readr::read_csv(path_analysis_master, show_col_types = FALSE) %>%
  janitor::clean_names()

comparison_2022 <- readr::read_csv(path_comparison_both, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  dplyr::distinct()

comparison_prev_2020 <- readr::read_csv(path_comparison_prev, show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  dplyr::distinct()

assert_unique_keys(
  data = df_all,
  keys = c("iso3", "sex", "year"),
  data_name = "analysis_master"
)

assert_unique_keys(
  data = comparison_2022,
  keys = c("iso3"),
  data_name = "comparison_2022_both"
)

assert_unique_keys(
  data = comparison_prev_2020,
  keys = c("iso3"),
  data_name = "comparison_2020_prevalence_concordance"
)

message("Rows in analysis_master: ", nrow(df_all))

# ============================================================
# 3) Shared style
# ============================================================

if (!exists("theme_mm")) {
  theme_mm <- function(base_size = 10) {
    ggplot2::theme_minimal(base_size = base_size) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        legend.position = "top",
        strip.text = ggplot2::element_text(face = "bold"),
        plot.title = ggplot2::element_blank(),
        plot.subtitle = ggplot2::element_blank()
      )
  }
}

region_colours <- c(
  "Eastern Europe"  = "#d7191c",
  "Northern Europe" = "#2c7bb6",
  "Southern Europe" = "#fdae61",
  "Western Europe"  = "#1a9641"
)

therapy_bands <- tibble::tibble(
  xmin  = c(2000, 2008, 2016),
  xmax  = c(2007, 2015, 2022),
  label = c(
    "First-generation novel agents",
    "Triplet combinations",
    "Monoclonal antibodies and quadruplets"
  )
)

# ============================================================
# 4) Analysis subsets
# ============================================================

df_both <- df_all %>%
  dplyr::filter(sex == "Both", !is.na(region))

df_both_clean <- df_both %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    fatal_to_chronic_ratio, yld_share_dalys, yll_share_dalys,
    dplyr::any_of(c(
      "dalys_rate_lower", "dalys_rate_upper",
      "deaths_rate_lower", "deaths_rate_upper",
      "incidence_rate_lower", "incidence_rate_upper",
      "prevalence_rate_lower", "prevalence_rate_upper",
      "yld_rate_lower", "yld_rate_upper",
      "yll_rate_lower", "yll_rate_upper",
      "fatal_to_chronic_ratio_lower", "fatal_to_chronic_ratio_upper",
      "yld_share_dalys_lower", "yld_share_dalys_upper",
      "yll_share_dalys_lower", "yll_share_dalys_upper"
    ))
  ) %>%
  dplyr::distinct()

df_sex <- df_all %>%
  dplyr::filter(sex %in% c("Male", "Female"), !is.na(region))

df_sex_clean <- df_sex %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    fatal_to_chronic_ratio, yld_share_dalys, yll_share_dalys,
    dplyr::any_of(c(
      "fatal_to_chronic_ratio_lower",
      "fatal_to_chronic_ratio_upper"
    ))
  ) %>%
  dplyr::distinct()

# ============================================================
# 5) Summary tables
# ============================================================

europe_overall <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    dalys_rate = mean(dalys_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    fatal_to_chronic_ratio_aggregate = dplyr::if_else(
      mean(yld_rate, na.rm = TRUE) > 0,
      mean(yll_rate, na.rm = TRUE) / mean(yld_rate, na.rm = TRUE),
      NA_real_
    ),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    yll_share_dalys = mean(yll_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

regional_trends <- df_both_clean %>%
  dplyr::group_by(region, year) %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    incidence_rate = mean(incidence_rate, na.rm = TRUE),
    deaths_rate = mean(deaths_rate, na.rm = TRUE),
    yll_rate = mean(yll_rate, na.rm = TRUE),
    yld_rate = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

sex_region_trends <- df_sex_clean %>%
  dplyr::group_by(sex, region, year) %>%
  dplyr::summarise(
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups = "drop"
  )

region_summary <- df_both_clean %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    ratio_2000 = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(absolute_change)

sex_summary <- df_sex_clean %>%
  dplyr::group_by(sex) %>%
  dplyr::summarise(
    ratio_2000 = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    yll_2000 = mean(yll_rate[year == 2000], na.rm = TRUE),
    yll_2022 = mean(yll_rate[year == 2022], na.rm = TRUE),
    yld_2000 = mean(yld_rate[year == 2000], na.rm = TRUE),
    yld_2022 = mean(yld_rate[year == 2022], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex)

sex_region_summary <- df_sex_clean %>%
  dplyr::group_by(sex, region) %>%
  dplyr::summarise(
    ratio_2000 = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex, region)

sex_gap_summary <- df_sex_clean %>%
  dplyr::filter(region %in% c("Eastern Europe", "Western Europe")) %>%
  dplyr::mutate(
    region_short = dplyr::case_when(
      region == "Eastern Europe" ~ "Eastern",
      region == "Western Europe" ~ "Western",
      TRUE ~ region
    )
  ) %>%
  dplyr::group_by(sex, region_short) %>%
  dplyr::summarise(
    ratio_2000 = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022 = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = region_short,
    values_from = c(ratio_2000, ratio_2022),
    names_glue = "{.value}_{region_short}"
  ) %>%
  dplyr::mutate(
    east_west_gap_2000 = ratio_2000_Eastern - ratio_2000_Western,
    east_west_gap_2022 = ratio_2022_Eastern - ratio_2022_Western
  )

country_change_wide <- df_both_clean %>%
  dplyr::filter(year %in% c(2000, 2022)) %>%
  dplyr::select(
    iso3, country, region, year,
    fatal_to_chronic_ratio,
    yll_rate,
    yld_rate,
    deaths_rate,
    incidence_rate
  ) %>%
  dplyr::distinct() %>%
  tidyr::pivot_wider(
    names_from = year,
    values_from = c(
      fatal_to_chronic_ratio,
      yll_rate,
      yld_rate,
      deaths_rate,
      incidence_rate
    ),
    names_glue = "{.value}_{year}"
  )

assert_unique_keys(
  data = country_change_wide,
  keys = c("iso3"),
  data_name = "country_change_wide"
)

country_change <- country_change_wide %>%
  dplyr::mutate(
    change_fatal_to_chronic_ratio = fatal_to_chronic_ratio_2022 - fatal_to_chronic_ratio_2000,
    change_yll_rate = yll_rate_2022 - yll_rate_2000,
    change_yld_rate = yld_rate_2022 - yld_rate_2000,
    change_deaths_rate = deaths_rate_2022 - deaths_rate_2000,
    change_incidence_rate = incidence_rate_2022 - incidence_rate_2000
  ) %>%
  dplyr::arrange(change_fatal_to_chronic_ratio)

ineq_dispersion <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    sd_ratio = stats::sd(fatal_to_chronic_ratio, na.rm = TRUE),
    iqr_ratio = stats::IQR(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups = "drop"
  )

# ============================================================
# 6) Mixed models
# ============================================================

model_data <- df_all %>%
  dplyr::filter(
    sex %in% c("Male", "Female"),
    !is.na(region),
    !is.na(fatal_to_chronic_ratio)
  ) %>%
  dplyr::mutate(
    year_c = year - 2000,
    sex = factor(sex, levels = c("Male", "Female")),
    region = factor(region, levels = c(
      "Eastern Europe",
      "Northern Europe",
      "Southern Europe",
      "Western Europe"
    ))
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
    message("Random-slope model failed. Fitting random-intercept model.")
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

model_log <- tryCatch(
  lme4::lmer(
    log(fatal_to_chronic_ratio) ~ year_c * region * sex + (1 + year_c | iso3),
    data = model_data,
    REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  ),
  error = function(e) {
    message("Log-scale random-slope model failed. Fitting random-intercept model.")
    lme4::lmer(
      log(fatal_to_chronic_ratio) ~ year_c * region * sex + (1 | iso3),
      data = model_data,
      REML = FALSE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    )
  }
)

model_log_fixed_effects <- broom.mixed::tidy(
  model_log,
  effects = "fixed",
  conf.int = TRUE
) %>%
  dplyr::mutate(
    exp_estimate = exp(estimate),
    exp_conf.low = exp(conf.low),
    exp_conf.high = exp(conf.high)
  )

sex_model_terms <- model_fixed_effects %>%
  dplyr::filter(
    term %in% c(
      "sexFemale",
      "year_c:sexFemale",
      "regionNorthern Europe:sexFemale",
      "regionSouthern Europe:sexFemale",
      "regionWestern Europe:sexFemale",
      "year_c:regionNorthern Europe:sexFemale",
      "year_c:regionSouthern Europe:sexFemale",
      "year_c:regionWestern Europe:sexFemale"
    )
  ) %>%
  dplyr::arrange(term)

# ============================================================
# 7) Therapy era and joinpoint sensitivity
# ============================================================

era_data <- model_data %>%
  dplyr::mutate(
    era = dplyr::case_when(
      year <= 2007 ~ "First-generation novel agents",
      year <= 2015 ~ "Triplet combinations",
      TRUE ~ "Monoclonal antibodies and quadruplets"
    ),
    era = factor(
      era,
      levels = c(
        "First-generation novel agents",
        "Triplet combinations",
        "Monoclonal antibodies and quadruplets"
      )
    )
  )

therapy_era_slopes <- era_data %>%
  dplyr::group_by(era, region) %>%
  dplyr::summarise(
    n_obs = dplyr::n(),
    mean_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    slope_per_year = tryCatch({
      fit <- stats::lm(fatal_to_chronic_ratio ~ year, data = dplyr::cur_data())
      unname(stats::coef(fit)["year"])
    }, error = function(e) NA_real_),
    .groups = "drop"
  ) %>%
  dplyr::arrange(era, region)

joinpoint_breaks <- tryCatch({
  fit_lm <- stats::lm(fatal_to_chronic_ratio ~ year, data = europe_overall)
  fit_seg <- segmented::segmented(fit_lm, seg.Z = ~ year, npsi = 2)
  out <- as.data.frame(fit_seg$psi)
  out$segment <- rownames(out)
  rownames(out) <- NULL
  tibble::as_tibble(out) %>%
    dplyr::select(segment, dplyr::everything())
}, error = function(e) {
  message("Joinpoint failed: ", e$message)
  tibble::tibble(
    segment = character(),
    Est. = numeric(),
    St.Err = numeric()
  )
})

# ============================================================
# 8) External-source concordance
# ============================================================

ecis_asr_col <- dplyr::case_when(
  "ecis_prevalence_asr" %in% names(comparison_prev_2020) ~ "ecis_prevalence_asr",
  "prevalence_asr" %in% names(comparison_prev_2020) ~ "prevalence_asr",
  TRUE ~ NA_character_
)

if (is.na(ecis_asr_col)) {
  stop("No ECIS prevalence ASR column found in comparison_prev_2020.", call. = FALSE)
}

concordance_x_name <- if ("prevalence_rate" %in% names(comparison_prev_2020) &&
                          sum(!is.na(comparison_prev_2020$prevalence_rate)) > 0) {
  "prevalence_rate"
} else {
  "yld_rate"
}

concordance_x_label <- if (concordance_x_name == "prevalence_rate") {
  "GBD prevalence rate, age-standardised per 100,000"
} else {
  "GBD years lived with disability rate, age-standardised per 100,000"
}

prev_concordance <- comparison_prev_2020 %>%
  dplyr::mutate(
    concordance_x = .data[[concordance_x_name]],
    ecis_prevalence_asr_final = .data[[ecis_asr_col]]
  ) %>%
  dplyr::filter(!is.na(concordance_x), !is.na(ecis_prevalence_asr_final)) %>%
  dplyr::select(country, region, iso3, concordance_x, ecis_prevalence_asr_final) %>%
  dplyr::distinct()

prev_concordance_stats <- prev_concordance %>%
  dplyr::summarise(
    n_countries = dplyr::n_distinct(iso3),
    pearson_r = stats::cor(concordance_x, ecis_prevalence_asr_final, use = "complete.obs", method = "pearson"),
    spearman_rho = stats::cor(concordance_x, ecis_prevalence_asr_final, use = "complete.obs", method = "spearman")
  )

incidence_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(incidence_asr)) %>%
  dplyr::select(country, region, iso3, incidence_rate, incidence_asr) %>%
  dplyr::distinct()

mortality_concordance <- comparison_2022 %>%
  dplyr::filter(!is.na(mortality_asr)) %>%
  dplyr::select(country, region, iso3, deaths_rate, mortality_asr) %>%
  dplyr::distinct()

source_concordance_stats <- dplyr::bind_rows(
  tibble::tibble(
    metric = "Incidence",
    n_countries = dplyr::n_distinct(incidence_concordance$iso3),
    pearson_r = stats::cor(
      incidence_concordance$incidence_rate,
      incidence_concordance$incidence_asr,
      use = "complete.obs"
    ),
    spearman_rho = stats::cor(
      incidence_concordance$incidence_rate,
      incidence_concordance$incidence_asr,
      use = "complete.obs",
      method = "spearman"
    )
  ),
  tibble::tibble(
    metric = "Mortality",
    n_countries = dplyr::n_distinct(mortality_concordance$iso3),
    pearson_r = stats::cor(
      mortality_concordance$deaths_rate,
      mortality_concordance$mortality_asr,
      use = "complete.obs"
    ),
    spearman_rho = stats::cor(
      mortality_concordance$deaths_rate,
      mortality_concordance$mortality_asr,
      use = "complete.obs",
      method = "spearman"
    )
  )
)

# ============================================================
# 9) SII / RII and health expenditure
# ============================================================

if (sii_available) {
  wb_rankings <- readr::read_csv(path_wb_rankings, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  if (!all(c("iso3", "year") %in% names(wb_rankings))) {
    message("SII skipped: rankings file missing iso3/year.")
    sii_available <- FALSE
  }
  
  if (sii_available && !("frac_rank" %in% names(wb_rankings))) {
    if ("health_exp_pc" %in% names(wb_rankings)) {
      wb_rankings <- wb_rankings %>%
        dplyr::group_by(year) %>%
        dplyr::mutate(frac_rank = dplyr::percent_rank(health_exp_pc)) %>%
        dplyr::ungroup()
    } else {
      message("SII skipped: no frac_rank or health_exp_pc.")
      sii_available <- FALSE
    }
  }
}

if (sii_available) {
  wb_join_cols <- intersect(
    c("iso3", "year", "health_exp_pc", "frac_rank"),
    names(wb_rankings)
  )
  
  dfSII <- df_both_clean %>%
    dplyr::select(-dplyr::any_of(c("health_exp_pc", "frac_rank"))) %>%
    dplyr::left_join(
      wb_rankings %>% dplyr::select(dplyr::all_of(wb_join_cols)),
      by = c("iso3", "year")
    )
  
  sii_by_year <- dfSII %>%
    dplyr::filter(!is.na(frac_rank), !is.na(fatal_to_chronic_ratio)) %>%
    dplyr::group_by(year) %>%
    dplyr::group_map(~ {
      if (nrow(.x) < 3 || length(unique(.x$frac_rank)) < 2) {
        return(tibble::tibble(
          year = .y$year,
          SII = NA_real_,
          SII_lo = NA_real_,
          SII_hi = NA_real_
        ))
      }
      
      fit <- stats::lm(fatal_to_chronic_ratio ~ frac_rank, data = .x)
      ci <- stats::confint(fit)
      
      tibble::tibble(
        year = .y$year,
        SII = unname(stats::coef(fit)["frac_rank"]),
        SII_lo = ci["frac_rank", 1],
        SII_hi = ci["frac_rank", 2]
      )
    }) %>%
    dplyr::bind_rows()
  
  sii_by_year <- sii_by_year %>%
    dplyr::left_join(
      dfSII %>%
        dplyr::group_by(year) %>%
        dplyr::summarise(
          mean_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
          .groups = "drop"
        ),
      by = "year"
    ) %>%
    dplyr::mutate(RII = SII / mean_ratio)
  
  ineq_full <- ineq_dispersion %>%
    dplyr::left_join(
      sii_by_year %>% dplyr::select(year, SII, SII_lo, SII_hi, RII),
      by = "year"
    )
  
} else {
  dfSII <- tibble::tibble()
  sii_by_year <- tibble::tibble(
    year = integer(),
    SII = numeric(),
    SII_lo = numeric(),
    SII_hi = numeric(),
    mean_ratio = numeric(),
    RII = numeric()
  )
  ineq_full <- ineq_dispersion
}

# ============================================================
# 10) Main figures
# ============================================================

# ------------------------------------------------------------
# Figure 1: Burden composition and fatal-to-chronic ratio
# ------------------------------------------------------------
fig1_comp <- europe_overall %>%
  dplyr::select(year, yll_share_dalys, yld_share_dalys) %>%
  tidyr::pivot_longer(
    cols = c(yll_share_dalys, yld_share_dalys),
    names_to = "component",
    values_to = "share"
  ) %>%
  dplyr::mutate(
    component = dplyr::recode(
      component,
      yll_share_dalys = "Years of life lost",
      yld_share_dalys = "Years lived with disability"
    )
  )

p1a <- ggplot2::ggplot(
  fig1_comp,
  ggplot2::aes(x = year, y = share, fill = component)
) +
  ggplot2::geom_area(alpha = 0.85) +
  ggplot2::scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = c(0, 0)
  ) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "Share of disability-adjusted life-years",
    fill = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    legend.position = "top"
  )

p1b <- ggplot2::ggplot(
  europe_overall,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio)
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10)

fig1_main <- p1a / p1b +
  patchwork::plot_annotation(tag_levels = "a") &
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold")
  )


# ------------------------------------------------------------
# Figure 2: Regional YLL:YLD trends and country-level dumbbell
# ------------------------------------------------------------

# Panel a: Regional YLL:YLD ratio over time
p2a <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = fatal_to_chronic_ratio,
    colour = region
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    legend.position = "top"
  )

# Panel b: Country-level dumbbell plot, 2000 versus 2022
country_levels <- country_change %>%
  dplyr::mutate(
    country = forcats::fct_reorder(country, fatal_to_chronic_ratio_2022)
  ) %>%
  dplyr::pull(country)

p2b <- country_change %>%
  dplyr::mutate(
    country = factor(country, levels = country_levels)
  ) %>%
  ggplot2::ggplot() +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = fatal_to_chronic_ratio_2000,
      xend = fatal_to_chronic_ratio_2022,
      y = country,
      yend = country
    ),
    colour = "grey70",
    linewidth = 0.75
  ) +
  ggplot2::geom_point(
    ggplot2::aes(
      x = fatal_to_chronic_ratio_2000,
      y = country
    ),
    colour = "grey40",
    size = 1.8
  ) +
  ggplot2::geom_point(
    ggplot2::aes(
      x = fatal_to_chronic_ratio_2022,
      y = country,
      colour = region
    ),
    size = 2.3
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "YLL:YLD ratio",
    y = NULL
  ) +
  theme_mm(base_size = 8.5) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.minor = ggplot2::element_blank()
  )

fig2_main <- p2a / p2b +
  patchwork::plot_layout(heights = c(1, 2.4)) +
  patchwork::plot_annotation(tag_levels = "a") &
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold")
  )


# ------------------------------------------------------------
# Figure 3: Between-country inequality metrics
# ------------------------------------------------------------
ineq_for_plot <- ineq_full %>%
  dplyr::select(
    year,
    sd_ratio,
    iqr_ratio,
    dplyr::any_of(c("SII", "RII"))
  ) %>%
  tidyr::pivot_longer(
    cols = -year,
    names_to = "metric",
    values_to = "value"
  ) %>%
  dplyr::mutate(
    metric = dplyr::recode(
      metric,
      sd_ratio = "SD",
      iqr_ratio = "IQR",
      SII = "SII",
      RII = "RII"
    ),
    metric = factor(metric, levels = c("SD", "IQR", "SII", "RII"))
  )

fig3_main <- ggplot2::ggplot(
  ineq_for_plot,
  ggplot2::aes(x = year, y = value)
) +
  ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
  ggplot2::facet_wrap(~ metric, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = NULL
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    strip.text = ggplot2::element_text(face = "bold"),
    legend.position = "none"
  )


# ============================================================
# 11) Supplementary figures
# ============================================================

# ------------------------------------------------------------
# Supplementary Figure S1: ECIS prevalence concordance
# ------------------------------------------------------------
p_s1_ecis <- ggplot2::ggplot(
  prev_concordance,
  ggplot2::aes(
    x = concordance_x,
    y = ecis_prevalence_asr_final,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = concordance_x,
      y = ecis_prevalence_asr_final
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = TRUE,
    colour = "grey30",
    fill = "grey70",
    alpha = 0.25
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 20,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = concordance_x_label,
    y = "ECIS prevalence, age-standardised per 100,000"
  ) +
  theme_mm(base_size = 10)


# ------------------------------------------------------------
# Supplementary Figure S2: GBD versus GLOBOCAN incidence
# ------------------------------------------------------------
p_s2_incidence <- ggplot2::ggplot(
  incidence_concordance,
  ggplot2::aes(
    x = incidence_rate,
    y = incidence_asr,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = incidence_rate,
      y = incidence_asr
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "GBD incidence rate, age-standardised per 100,000",
    y = "GLOBOCAN incidence ASR per 100,000"
  ) +
  theme_mm(base_size = 10)


# ------------------------------------------------------------
# Supplementary Figure S3: GBD versus GLOBOCAN mortality
# ------------------------------------------------------------
p_s3_mortality <- ggplot2::ggplot(
  mortality_concordance,
  ggplot2::aes(
    x = deaths_rate,
    y = mortality_asr,
    label = country,
    colour = region
  )
) +
  ggplot2::geom_smooth(
    mapping = ggplot2::aes(
      x = deaths_rate,
      y = mortality_asr
    ),
    inherit.aes = FALSE,
    method = "lm",
    se = FALSE,
    colour = "grey30"
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = 15,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "GBD mortality rate, age-standardised per 100,000",
    y = "GLOBOCAN mortality ASR per 100,000"
  ) +
  theme_mm(base_size = 10)


# ------------------------------------------------------------
# Supplementary Figure S4: Regional trend with therapy-era context
# ------------------------------------------------------------
p_s4_therapy <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(
    x = year,
    y = fatal_to_chronic_ratio,
    colour = region
  )
) +
  ggplot2::geom_rect(
    data = therapy_bands,
    mapping = ggplot2::aes(
      xmin = xmin,
      xmax = xmax,
      ymin = -Inf,
      ymax = Inf,
      fill = label
    ),
    inherit.aes = FALSE,
    alpha = 0.12
  ) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "YLL:YLD ratio",
    fill = "Contextual era"
  ) +
  theme_mm(base_size = 10)


# ------------------------------------------------------------
# Supplementary Figure S5: Health expenditure scatter
# ------------------------------------------------------------
if (sii_available && nrow(dfSII) > 0 && "health_exp_pc" %in% names(dfSII)) {
  
  health_exp_scatter_data <- dfSII %>%
    dplyr::filter(
      year == 2022,
      !is.na(health_exp_pc),
      !is.na(fatal_to_chronic_ratio)
    ) %>%
    dplyr::distinct(
      iso3,
      country,
      region,
      health_exp_pc,
      fatal_to_chronic_ratio
    )
  
  p_s5_health_exp <- ggplot2::ggplot(
    health_exp_scatter_data,
    ggplot2::aes(
      x = health_exp_pc,
      y = fatal_to_chronic_ratio,
      colour = region,
      label = country
    )
  ) +
    ggplot2::geom_smooth(
      mapping = ggplot2::aes(
        x = health_exp_pc,
        y = fatal_to_chronic_ratio
      ),
      inherit.aes = FALSE,
      method = "lm",
      se = TRUE,
      colour = "grey30",
      fill = "grey75",
      alpha = 0.25
    ) +
    ggplot2::geom_point(size = 2.4) +
    ggrepel::geom_text_repel(
      size = 2.5,
      max.overlaps = 15,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
    ggplot2::scale_x_continuous(
      labels = scales::label_number(big.mark = ",")
    ) +
    ggplot2::labs(
      title = NULL,
      subtitle = NULL,
      x = "Current health expenditure per capita",
      y = "YLL:YLD ratio in 2022"
    ) +
    theme_mm(base_size = 10)
}


# ------------------------------------------------------------
# Supplementary Figure S6: SII trend
# ------------------------------------------------------------
if (sii_available && nrow(sii_by_year) > 0) {
  
  p_s6_sii <- ggplot2::ggplot(
    sii_by_year,
    ggplot2::aes(x = year, y = SII)
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = SII_lo, ymax = SII_hi),
      alpha = 0.2
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +
    ggplot2::labs(
      title = NULL,
      subtitle = NULL,
      x = "Year",
      y = "Slope index of inequality"
    ) +
    theme_mm(base_size = 10)
}


# ------------------------------------------------------------
# Supplementary Figure S7: Sex-specific regional YLL:YLD trajectories
# ------------------------------------------------------------
p_s7_sex_region <- ggplot2::ggplot(
  sex_region_trends,
  ggplot2::aes(
    x = year,
    y = fatal_to_chronic_ratio,
    colour = region
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::scale_colour_manual(values = region_colours, name = NULL) +
  ggplot2::facet_wrap(~ sex, ncol = 2) +
  ggplot2::labs(
    title = NULL,
    subtitle = NULL,
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm(base_size = 10) +
  ggplot2::theme(
    legend.position = "top",
    strip.text = ggplot2::element_text(face = "bold")
  )


# ------------------------------------------------------------
# Supplementary Figures S8-S9: Comparator cancer context
# Requires gbd_controls_master_europe_2000_2022.csv from script 04b
# ------------------------------------------------------------
path_controls_master <- here::here("data_clean", "gbd_controls_master_europe_2000_2022.csv")

if (file.exists(path_controls_master)) {
  
  controls_master <- readr::read_csv(path_controls_master, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  controls_europe <- controls_master %>%
    dplyr::filter(
      sex == "Both",
      age_group == "All ages"
    ) %>%
    dplyr::group_by(cause, year) %>%
    dplyr::summarise(
      yll_rate = mean(yll_rate, na.rm = TRUE),
      yld_rate = mean(yld_rate, na.rm = TRUE),
      yld_share_dalys = mean(yld_share_dalys, na.rm = TRUE),
      .groups = "drop"
    )
  
  controls_yll_yld_long <- controls_europe %>%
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
    )
  
  p_s8_comparator_yll_yld <- ggplot2::ggplot(
    controls_yll_yld_long,
    ggplot2::aes(
      x = year,
      y = rate,
      linetype = component
    )
  ) +
    ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
    ggplot2::scale_y_log10() +
    ggplot2::facet_wrap(~ cause, scales = "free_y", ncol = 1) +
    ggplot2::labs(
      title = NULL,
      subtitle = NULL,
      x = "Year",
      y = "Rate, log scale",
      linetype = NULL
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(
      legend.position = "top",
      strip.text = ggplot2::element_text(face = "bold")
    )
  
  p_s9_comparator_yld_share <- ggplot2::ggplot(
    controls_europe,
    ggplot2::aes(
      x = year,
      y = yld_share_dalys,
      linetype = cause
    )
  ) +
    ggplot2::geom_line(linewidth = 0.9, na.rm = TRUE) +
    ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1)
    ) +
    ggplot2::labs(
      title = NULL,
      subtitle = NULL,
      x = "Year",
      y = "YLD share of DALYs",
      linetype = NULL
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(
      legend.position = "top"
    )
}


# ------------------------------------------------------------
# Supplementary Figure S10: ECIS historical selected-country trends
# Requires ecis_mm_selected_countries_bothsex_long.csv from script 04
# ------------------------------------------------------------
path_ecis_historical <- here::here("data_clean", "ecis_mm_selected_countries_bothsex_long.csv")

if (file.exists(path_ecis_historical)) {
  
  ecis_historical <- readr::read_csv(path_ecis_historical, show_col_types = FALSE) %>%
    janitor::clean_names()
  
  p_s10_ecis_historical <- ecis_historical %>%
    dplyr::filter(year >= 1990) %>%
    dplyr::mutate(
      indicator = factor(indicator, levels = c("Incidence", "Mortality"))
    ) %>%
    ggplot2::ggplot(
      ggplot2::aes(
        x = year,
        y = unadjusted_rate_per_100000,
        linetype = indicator
      )
    ) +
    ggplot2::geom_line(linewidth = 0.6, na.rm = TRUE) +
    ggplot2::scale_linetype_manual(
      values = c(
        "Incidence" = "solid",
        "Mortality" = "dotted"
      )
    ) +
    ggplot2::scale_y_continuous(
      breaks = seq(0, 14, by = 3),
      expand = c(0, 0)
    ) +
    ggplot2::coord_cartesian(ylim = c(0, 14)) +
    ggplot2::facet_wrap(~ country, scales = "fixed", ncol = 2) +
    ggplot2::labs(
      title = NULL,
      subtitle = NULL,
      x = "Year",
      y = "Crude rate per 100,000",
      linetype = NULL
    ) +
    theme_mm(base_size = 10) +
    ggplot2::theme(
      legend.position = "top",
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}


# ============================================================
# 12) Save figures
# ============================================================

# Main figures
save_plot_pdf(
  fig1_main,
  "figure_1_burden_composition_and_ratio.pdf",
  width = 7.5,
  height = 7
)

save_plot_pdf(
  fig2_main,
  "figure_2_yll_yld_ratio_regional_trends_and_country_dumbbell.pdf",
  width = 7.5,
  height = 11
)

save_plot_pdf(
  fig3_main,
  "figure_3_inequality_all_metrics.pdf",
  width = 7.5,
  height = 6
)

# Supplementary figures
save_plot_pdf(
  p_s1_ecis,
  "figure_s1_ecis_prevalence_concordance_2020.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s2_incidence,
  "figure_s2_gbd_globocan_incidence_concordance.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s3_mortality,
  "figure_s3_gbd_globocan_mortality_concordance.pdf",
  width = 7.5,
  height = 5
)

save_plot_pdf(
  p_s4_therapy,
  "figure_s4_therapy_context_ratio_by_region.pdf",
  width = 7.5,
  height = 5
)

if (exists("p_s5_health_exp")) {
  save_plot_pdf(
    p_s5_health_exp,
    "figure_s5_health_expenditure_residual_fatal_burden.pdf",
    width = 7.5,
    height = 5
  )
}

if (exists("p_s6_sii")) {
  save_plot_pdf(
    p_s6_sii,
    "figure_s6_sii_inequality_trend.pdf",
    width = 7.5,
    height = 5
  )
}

save_plot_pdf(
  p_s7_sex_region,
  "figure_s7_region_sex_fatal_to_chronic_ratio.pdf",
  width = 7.5,
  height = 5
)

if (exists("p_s8_comparator_yll_yld")) {
  save_plot_pdf(
    p_s8_comparator_yll_yld,
    "figure_s8_context_yll_yld_three_cancers_logscale.pdf",
    width = 7.5,
    height = 7
  )
}

if (exists("p_s9_comparator_yld_share")) {
  save_plot_pdf(
    p_s9_comparator_yld_share,
    "figure_s9_context_yld_share_dalys_three_cancers.pdf",
    width = 7.5,
    height = 5
  )
}

if (exists("p_s10_ecis_historical")) {
  save_plot_pdf(
    p_s10_ecis_historical,
    "figure_s10_ecis_selected_country_trends.pdf",
    width = 7.5,
    height = 10
  )
}

message("Main and supplementary figures saved.")
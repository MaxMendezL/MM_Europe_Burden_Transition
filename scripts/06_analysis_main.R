# ============================================================
# The Shifting burden of MM in Europe
# Analysis Main Script
# ============================================================

source("scripts/01_project_setup.R")

# ---------------------------
# Paths
# ---------------------------
path_analysis_master <- here::here("data_clean", "analysis_master_mm_europe_2000_2022.csv")
path_comparison_both <- here::here("data_clean", "comparison_2022_both_mm_sources.csv")
path_comparison_prev <- here::here("data_clean", "comparison_2020_prevalence_validation.csv")
path_wb_rankings     <- here::here("data_clean", "world_bank_country_rankings.csv")

for (p in c(path_analysis_master, path_comparison_both, path_comparison_prev)) {
  if (!file.exists(p)) stop("Run script 05_build_master_dataset.R first. Missing: ", p, call. = FALSE)
}

sii_available <- file.exists(path_wb_rankings)
if (!sii_available) {
  message("World Bank rankings file not found. Run 05b_world_bank_health_exp.R to enable SII analysis.")
}

# ---------------------------
# Load data
# ---------------------------
df_all <- readr::read_csv(path_analysis_master, show_col_types = FALSE)
comparison_2022 <- readr::read_csv(path_comparison_both, show_col_types = FALSE) %>%
  dplyr::distinct()

comparison_prev_2020 <- readr::read_csv(path_comparison_prev, show_col_types = FALSE) %>%
  dplyr::distinct()

assert_unique_keys(
  data = comparison_2022,
  keys = c("iso3"),
  data_name = "comparison_2022_both"
)

assert_unique_keys(
  data = comparison_prev_2020,
  keys = c("iso3"),
  data_name = "comparison_2020_prevalence_validation"
)


assert_unique_keys(
  data = df_all,
  keys = c("iso3", "sex", "year"),
  data_name = "analysis_master"
)

message("Rows in analysis_master: ", nrow(df_all))

# ---------------------------
# Shared theme
# ---------------------------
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
    "First-Generation Novel Agents (2000-2007)",
    "Triplet Combinations (2008-2015)",
    "Monoclonal Antibodies & Quadruplets (2016-2022)"
  )
)

# ---------------------------
# Analysis subsets
# ---------------------------
df_both <- df_all %>%
  dplyr::filter(sex == "Both", !is.na(region))

df_both_clean <- df_both %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    fatal_to_chronic_ratio, yld_share_dalys, yll_share_dalys
  ) %>%
  dplyr::distinct()

df_sex <- df_all %>%
  dplyr::filter(sex %in% c("Male", "Female"), !is.na(region))

df_sex_clean <- df_sex %>%
  dplyr::select(
    iso3, country, region, sex, year,
    dalys_rate, deaths_rate, incidence_rate, prevalence_rate,
    yld_rate, yll_rate,
    fatal_to_chronic_ratio, yld_share_dalys, yll_share_dalys
  ) %>%
  dplyr::distinct()

# ---------------------------
# Summary tables
# ---------------------------
europe_overall <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    incidence_rate         = mean(incidence_rate, na.rm = TRUE),
    deaths_rate            = mean(deaths_rate, na.rm = TRUE),
    dalys_rate             = mean(dalys_rate, na.rm = TRUE),
    yll_rate               = mean(yll_rate, na.rm = TRUE),
    yld_rate               = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys        = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

regional_trends <- df_both_clean %>%
  dplyr::group_by(region, year) %>%
  dplyr::summarise(
    incidence_rate         = mean(incidence_rate, na.rm = TRUE),
    deaths_rate            = mean(deaths_rate, na.rm = TRUE),
    yll_rate               = mean(yll_rate, na.rm = TRUE),
    yld_rate               = mean(yld_rate, na.rm = TRUE),
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    yld_share_dalys        = mean(yld_share_dalys, na.rm = TRUE),
    .groups = "drop"
  )

sex_region_trends <- df_sex_clean %>%
  dplyr::group_by(sex, region, year) %>%
  dplyr::summarise(
    fatal_to_chronic_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups = "drop"
  )

###Sex differences###
# ---------------------------
# Sex summary table
# ---------------------------
sex_summary <- df_sex_clean %>%
  dplyr::group_by(sex) %>%
  dplyr::summarise(
    ratio_2000      = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022      = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change  = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    yll_2000        = mean(yll_rate[year == 2000], na.rm = TRUE),
    yll_2022        = mean(yll_rate[year == 2022], na.rm = TRUE),
    yld_2000        = mean(yld_rate[year == 2000], na.rm = TRUE),
    yld_2022        = mean(yld_rate[year == 2022], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex)

# Optional: sex-by-region summary for supplementary
sex_region_summary <- df_sex_clean %>%
  dplyr::group_by(sex, region) %>%
  dplyr::summarise(
    ratio_2000      = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022      = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change  = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(sex, region)

# East-West gap by sex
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

region_summary <- df_both_clean %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(
    ratio_2000      = mean(fatal_to_chronic_ratio[year == 2000], na.rm = TRUE),
    ratio_2022      = mean(fatal_to_chronic_ratio[year == 2022], na.rm = TRUE),
    absolute_change = ratio_2022 - ratio_2000,
    percent_change  = 100 * (ratio_2022 - ratio_2000) / ratio_2000,
    .groups = "drop"
  ) %>%
  dplyr::arrange(absolute_change)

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
    change_yll_rate               = yll_rate_2022 - yll_rate_2000,
    change_yld_rate               = yld_rate_2022 - yld_rate_2000,
    change_deaths_rate            = deaths_rate_2022 - deaths_rate_2000,
    change_incidence_rate         = incidence_rate_2022 - incidence_rate_2000
  ) %>%
  dplyr::arrange(change_fatal_to_chronic_ratio)

# ---------------------------
# Between-country dispersion
# ---------------------------
ineq_dispersion <- df_both_clean %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    sd_ratio  = stats::sd(fatal_to_chronic_ratio, na.rm = TRUE),
    iqr_ratio = stats::IQR(fatal_to_chronic_ratio, na.rm = TRUE),
    .groups   = "drop"
  )

# ---------------------------
# Mixed model: year_c × region × sex
# ---------------------------
model_data <- df_all %>%
  dplyr::filter(
    sex %in% c("Male", "Female"),
    !is.na(region),
    !is.na(fatal_to_chronic_ratio)
  ) %>%
  dplyr::mutate(
    year_c = year - 2000,   # centred at 2000 so intercept = predicted value at year 2000
    sex    = factor(sex, levels = c("Male", "Female")),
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
    message("Random-slope model did not converge. Falling back to random-intercept.")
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
# Sensitivity: log-transformed outcome
# ---------------------------
# The YLL:YLD ratio is right-skewed; this model checks robustness
# Results are on log scale; back-transform for interpretation
model_data_log <- model_data %>%
  dplyr::mutate(log_ratio = log(fatal_to_chronic_ratio))

mixed_model_log <- tryCatch(
  lme4::lmer(
    log_ratio ~ year_c * region * sex + (1 + year_c | iso3),
    data = model_data_log,
    REML = FALSE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  ),
  error = function(e) {
    message("Log-scale random-slope model did not converge. Falling back to random-intercept.")
    lme4::lmer(
      log_ratio ~ year_c * region * sex + (1 | iso3),
      data = model_data_log,
      REML = FALSE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    )
  }
)

model_log_fixed_effects <- broom.mixed::tidy(
  mixed_model_log,
  effects = "fixed",
  conf.int = TRUE
) %>%
  dplyr::mutate(
    # Back-transform: exponentiate to get multiplicative change per year
    exp_estimate = exp(estimate),
    exp_conf.low = exp(conf.low),
    exp_conf.high = exp(conf.high)
  )

message("Log-scale sensitivity model fitted.")

# ---------------------------
# Key sex model terms
# ---------------------------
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
# ---------------------------
# Therapy-era slope estimates
# ---------------------------
era_data <- model_data %>%
  dplyr::mutate(
    era = dplyr::case_when(
      year <= 2007 ~ "First-Generation Novel Agents (2000-2007)",
      year <= 2015 ~ "Triplet Combinations (2008-2015)",
      TRUE         ~ "Monoclonal Antibodies & Quadruplets (2016-2022)"
    ),
    era = factor(era, levels = c(
      "First-Generation Novel Agents (2000-2007)",
      "Triplet Combinations (2008-2015)",
      "Monoclonal Antibodies & Quadruplets (2016-2022)"
    ))
  )

therapy_era_slopes <- era_data %>%
  dplyr::group_by(era, region) %>%
  dplyr::summarise(
    n_obs = dplyr::n(),
    mean_ratio = mean(fatal_to_chronic_ratio, na.rm = TRUE),
    slope_per_year = tryCatch({
      fit <- stats::lm(fatal_to_chronic_ratio ~ year, data = data.frame(
        fatal_to_chronic_ratio = fatal_to_chronic_ratio,
        year = year
      ))
      unname(stats::coef(fit)["year"])
    }, error = function(e) NA_real_),
    .groups = "drop"
  ) %>%
  dplyr::arrange(era, region)

message("Therapy era slopes computed.")

# ---------------------------
# Joinpoint segmented regression
# ---------------------------
europe_joinpoint <- europe_overall %>%
  dplyr::select(year, fatal_to_chronic_ratio)

joinpoint_breaks <- tryCatch({
  fit_lm  <- stats::lm(fatal_to_chronic_ratio ~ year, data = europe_joinpoint)
  fit_seg <- segmented::segmented(fit_lm, seg.Z = ~year, npsi = 2)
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
  dplyr::filter(!is.na(validation_x)) %>%
  dplyr::distinct(iso3, country, region, validation_x, prevalence_asr)

prev_validation_stats <- prev_validation %>%
  dplyr::summarise(
    n_countries  = dplyr::n_distinct(iso3),
    pearson_r    = stats::cor(validation_x, prevalence_asr, use = "complete.obs", method = "pearson"),
    spearman_rho = stats::cor(validation_x, prevalence_asr, use = "complete.obs", method = "spearman")
  )

# ---------------------------
# 2022 GBD vs GLOBOCAN concordance
# ---------------------------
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
# SII / RII analysis
# ============================================================
if (sii_available) {
  
  wb_rankings <- readr::read_csv(path_wb_rankings, show_col_types = FALSE)
  
  wb_needed <- c("iso3", "year")
  if (!all(wb_needed %in% names(wb_rankings))) {
    message("SII skipped — World Bank rankings file is missing required columns: iso3 and/or year.")
    sii_available <- FALSE
  } else {
    
    if (!("frac_rank" %in% names(wb_rankings))) {
      if ("health_exp_pc" %in% names(wb_rankings)) {
        message("Column 'frac_rank' not found. Computing frac_rank from health_exp_pc within each year.")
        wb_rankings <- wb_rankings %>%
          dplyr::group_by(year) %>%
          dplyr::mutate(
            frac_rank = dplyr::percent_rank(health_exp_pc)
          ) %>%
          dplyr::ungroup()
      } else {
        message("SII skipped — World Bank rankings file has neither 'frac_rank' nor 'health_exp_pc'.")
        sii_available <- FALSE
      }
    }
  }
}

if (sii_available) {
  
  wb_join_cols <- intersect(c("iso3", "year", "health_exp_pc", "frac_rank"), names(wb_rankings))
  
  dfSII <- df_both_clean %>%
    dplyr::select(-dplyr::any_of(c("health_exp_pc", "frac_rank"))) %>%
    dplyr::left_join(
      wb_rankings %>% dplyr::select(dplyr::all_of(wb_join_cols)),
      by = c("iso3", "year")
    )
  
  message("dfSII columns: ", paste(names(dfSII), collapse = ", "))
  
  n_sii_countries <- dfSII %>%
    dplyr::filter(year == 2022, !is.na(frac_rank)) %>%
    dplyr::distinct(iso3) %>%
    nrow()
  
  message("SII analysis: ", n_sii_countries, " countries with rank data in 2022.")
  
  sii_by_year <- dfSII %>%
    dplyr::filter(!is.na(frac_rank), !is.na(fatal_to_chronic_ratio)) %>%
    dplyr::group_by(year) %>%
    dplyr::group_map(~ {
      if (nrow(.x) < 3 || length(unique(.x$frac_rank)) < 2) {
        return(tibble::tibble(
          year   = .y$year,
          SII    = NA_real_,
          SII_lo = NA_real_,
          SII_hi = NA_real_
        ))
      }
      
      fit <- stats::lm(fatal_to_chronic_ratio ~ frac_rank, data = .x)
      ci  <- stats::confint(fit)
      
      tibble::tibble(
        year   = .y$year,
        SII    = unname(stats::coef(fit)["frac_rank"]),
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
    dplyr::mutate(
      RII = SII / mean_ratio
    )
  
  ineq_full <- ineq_dispersion %>%
    dplyr::left_join(
      sii_by_year %>% dplyr::select(year, SII, SII_lo, SII_hi, RII),
      by = "year"
    )
  
  message("SII/RII computed for ", nrow(sii_by_year), " years.")
  
} else {
  ineq_full <- ineq_dispersion
  sii_by_year <- tibble::tibble(
    year = integer(),
    SII = numeric(),
    SII_lo = numeric(),
    SII_hi = numeric(),
    mean_ratio = numeric(),
    RII = numeric()
  )
  message("SII skipped — World Bank rankings file not usable.")
}

# ============================================================
# FIGURES
# ============================================================

# ---------------------------
# Figure 1: YLL and YLD trends, Europe overall
# ---------------------------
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
      yll_rate = "Years of life lost (YLL)",
      yld_rate = "Years lived with disability (YLD)"
    )
  )

p1 <- ggplot2::ggplot(
  fig1_data,
  ggplot2::aes(x = year, y = rate, linetype = component)
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_linetype_manual(values = c(
    "Years of life lost (YLL)" = "solid",
    "Years lived with disability (YLD)" = "dotted"
  )) +
  ggplot2::labs(
    title = "Multiple myeloma burden in Europe: YLL and YLD trends",
    subtitle = "Average-country age-standardised rates, both sexes, 2000–2022",
    x = "Year",
    y = "Age-standardised rate per 100,000",
    linetype = NULL
  ) +
  theme_mm()

# ---------------------------
# Figure 2: Fatal-to-chronic ratio by region and sex
# ---------------------------
p2 <- ggplot2::ggplot(
  sex_region_trends,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio, colour = region)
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
    alpha = 0.20
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "First-Generation Novel Agents (2000-2007)" = "#f0f0f0",
      "Triplet Combinations (2008-2015)" = "#d0d0d0",
      "Monoclonal Antibodies & Quadruplets (2016-2022)" = "#b0b0b0"
    ),
    guide = "none"
  ) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::facet_wrap(~ sex, ncol = 2) +
  ggplot2::labs(
    title = "Fatal-to-chronic burden ratio by region and sex",
    subtitle = "Lower ratios indicate greater relative contribution of non-fatal burden",
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm()
# ---------------------------
# Figure 3A: Country change dot plot
# ---------------------------
p3 <- country_change %>%
  dplyr::mutate(
    country = forcats::fct_reorder(country, change_fatal_to_chronic_ratio)
  ) %>%
  ggplot2::ggplot(
    ggplot2::aes(
      x = change_fatal_to_chronic_ratio,
      y = country,
      colour = region
    )
  ) +
  ggplot2::geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey40") +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "Change in YLL:YLD ratio, 2000 to 2022",
    subtitle = "Negative values indicate a shift away from fatal burden",
    x = "Change in YLL:YLD ratio",
    y = NULL
  ) +
  theme_mm()

# ---------------------------
# Figure 3B: Country dumbbell plot
# ---------------------------
country_levels <- country_change %>%
  dplyr::mutate(country = forcats::fct_reorder(country, fatal_to_chronic_ratio_2022)) %>%
  dplyr::pull(country)

p3_dumbbell <- country_change %>%
  dplyr::mutate(country = factor(country, levels = country_levels)) %>%
  ggplot2::ggplot() +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = fatal_to_chronic_ratio_2000,
      xend = fatal_to_chronic_ratio_2022,
      y = country,
      yend = country
    ),
    colour = "grey70",
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    ggplot2::aes(x = fatal_to_chronic_ratio_2000, y = country),
    colour = "grey40",
    size = 2
  ) +
  ggplot2::geom_point(
    ggplot2::aes(x = fatal_to_chronic_ratio_2022, y = country, colour = region),
    size = 2.8
  ) +
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "Country-level YLL:YLD ratio in 2000 and 2022",
    subtitle = "Grey points = 2000; coloured points = 2022",
    x = "YLL:YLD ratio",
    y = NULL
  ) +
  theme_mm()

# ---------------------------
# Figure 4: ECIS prevalence validation
# ---------------------------
p4 <- ggplot2::ggplot(
  prev_validation,
  ggplot2::aes(
    x = validation_x,
    y = prevalence_asr,
    label = country,
    colour = region
  )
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
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "Cross-source validation of non-fatal burden, 2020",
    subtitle = glue::glue(
      "ECIS prevalence vs GBD non-fatal burden signal  |  ",
      "Pearson r = {round(prev_validation_stats$pearson_r, 2)}, ",
      "n = {prev_validation_stats$n_countries} countries"
    ),
    x = validation_x_label,
    y = "ECIS prevalence (age-standardised per 100,000)",
    colour = "Region"
  ) +
  theme_mm()

# ---------------------------
# Figure 5: SII trend
# ---------------------------
if (sii_available && nrow(sii_by_year) > 0) {
  
  p5 <- ggplot2::ggplot(sii_by_year, ggplot2::aes(x = year, y = SII)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = SII_lo, ymax = SII_hi),
      fill = "#2c7bb6",
      alpha = 0.2
    ) +
    ggplot2::geom_line(linewidth = 1, colour = "#2c7bb6") +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +
    ggplot2::labs(
      title = "Slope Index of Inequality in MM burden composition",
      subtitle = paste0(
        "Negative SII = higher health expenditure associated with lower fatal burden ratio\n",
        "Ranking variable: current health expenditure per capita (World Bank / WHO)"
      ),
      x = "Year",
      y = "SII (YLL:YLD ratio)"
    ) +
    theme_mm()
  
  save_plot_pdf(p5, "figure_5_sii_inequality_trend.pdf", width = 8, height = 5)
  message("Figure 5 saved.")
  
} else {
  message("Figure 5 skipped — SII data not available.")
}

# ---------------------------
# Supplementary figures
# ---------------------------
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
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "GBD versus GLOBOCAN incidence, 2022",
    x = "GBD incidence rate (age-standardised per 100,000)",
    y = "GLOBOCAN incidence ASR (per 100,000)"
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
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "GBD versus GLOBOCAN mortality, 2022",
    x = "GBD mortality rate (age-standardised per 100,000)",
    y = "GLOBOCAN mortality ASR (per 100,000)"
  ) +
  theme_mm()

p_s3 <- ggplot2::ggplot(
  regional_trends,
  ggplot2::aes(x = year, y = fatal_to_chronic_ratio, colour = region)
) +
  ggplot2::geom_rect(
    data = therapy_bands,
    mapping = ggplot2::aes(
      xmin = xmin, xmax = xmax,
      ymin = -Inf, ymax = Inf,
      fill = label
    ),
    inherit.aes = FALSE,
    alpha = 0.12
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "First-Generation Novel Agents (2000-2007)" = "#f0f0f0",
      "Triplet Combinations (2008-2015)" = "#d9d9d9",
      "Monoclonal Antibodies & Quadruplets (2016-2022)" = "#bdbdbd"
    ),
    name = "Treatment era"
  ) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_colour_manual(values = region_colours, name = "Region") +
  ggplot2::labs(
    title = "Regional YLL:YLD ratio with treatment-era context (both sexes)",
    subtitle = "Therapy eras are illustrative; shading does not imply causation",
    x = "Year",
    y = "YLL:YLD ratio"
  ) +
  theme_mm()

if (sii_available && nrow(sii_by_year) > 0) {
  
  ineq_long <- ineq_full %>%
    dplyr::select(year, sd_ratio, iqr_ratio, SII, RII) %>%
    tidyr::pivot_longer(
      cols = c(sd_ratio, iqr_ratio, SII, RII),
      names_to = "metric",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      metric = factor(
        metric,
        levels = c("sd_ratio", "iqr_ratio", "SII", "RII"),
        labels = c("SD", "IQR", "SII", "RII")
      )
    )
  
  p_s4 <- ggplot2::ggplot(ineq_long, ggplot2::aes(x = year, y = value)) +
    ggplot2::geom_line(linewidth = 1, colour = "#2c7bb6") +
    ggplot2::geom_smooth(
      method = "loess",
      se = TRUE,
      colour = "#d7191c",
      fill = "#d7191c",
      alpha = 0.15
    ) +
    ggplot2::facet_wrap(~ metric, scales = "free_y", ncol = 2) +
    ggplot2::labs(
      title = "Between-country inequality in MM burden composition",
      subtitle = "YLL:YLD ratio, European countries, 2000–2022",
      x = "Year",
      y = NULL
    ) +
    theme_mm()
  
  save_plot_pdf(p_s4, "figure_s4_inequality_all_metrics.pdf", width = 8, height = 6)
  message("Figure S4 saved.")
}

# ============================================================
# SAVE FIGURES
# ============================================================
save_plot_pdf(p1, "figure_1_europe_yll_yld_trends.pdf", width = 8, height = 5)
save_plot_pdf(p2, "figure_2_region_sex_fatal_to_chronic_ratio.pdf", width = 10, height = 6)
save_plot_pdf(p3, "figure_3_country_change_fatal_to_chronic_ratio.pdf", width = 8, height = 9)
save_plot_pdf(p3_dumbbell, "figure_3b_country_dumbbell_yll_yld_ratio.pdf", width = 8, height = 9)
save_plot_pdf(p4, "figure_4_prevalence_validation_2020.pdf", width = 8, height = 5)
save_plot_pdf(p_s1, "figure_s1_gbd_globocan_incidence_concordance.pdf", width = 8, height = 5)
save_plot_pdf(p_s2, "figure_s2_gbd_globocan_mortality_concordance.pdf", width = 8, height = 5)
save_plot_pdf(p_s3, "figure_s3_therapy_context_ratio_by_region.pdf", width = 8, height = 5)
message("Main figures saved.")

# ============================================================
# SAVE TABLES
# ============================================================
readr::write_csv(europe_overall, here::here("outputs", "tables", "europe_overall_average_country_both.csv"))
readr::write_csv(regional_trends, here::here("outputs", "tables", "regional_trends_average_country_both.csv"))
readr::write_csv(sex_region_trends, here::here("outputs", "tables", "sex_region_trends_average_country.csv"))
readr::write_csv(region_summary, here::here("outputs", "tables", "table_1_region_summary_2000_2022.csv"))
readr::write_csv(country_change, here::here("outputs", "tables", "country_change_2000_2022.csv"))
readr::write_csv(ineq_dispersion, here::here("outputs", "tables", "between_country_dispersion_by_year.csv"))
readr::write_csv(model_fixed_effects, here::here("outputs", "tables", "table_2_model_fixed_effects.csv"))
readr::write_csv(model_log_fixed_effects, here::here("outputs", "tables", "table_s_model_log_sensitivity.csv"))
readr::write_csv(therapy_era_slopes, here::here("outputs", "tables", "table_3_therapy_era_slopes.csv"))
readr::write_csv(prev_validation, here::here("outputs", "tables", "prevalence_validation_dataset_2020.csv"))
readr::write_csv(prev_validation_stats, here::here("outputs", "tables", "prevalence_validation_stats_2020.csv"))
readr::write_csv(source_concordance_stats, here::here("outputs", "tables", "gbd_globocan_source_concordance_stats_2022.csv"))
readr::write_csv(joinpoint_breaks, here::here("outputs", "tables", "joinpoint_breaks_europe_overall.csv"))
readr::write_csv(sex_summary,here::here("outputs", "tables", "table_sex_summary_2000_2022.csv"))
readr::write_csv(sex_region_summary,here::here("outputs", "tables", "table_sex_region_summary_2000_2022.csv"))
readr::write_csv(sex_gap_summary,here::here("outputs", "tables", "table_sex_east_west_gap_2000_2022.csv"))
readr::write_csv(sex_model_terms,here::here("outputs", "tables", "table_sex_model_terms.csv"))

if (sii_available && nrow(sii_by_year) > 0) {
  readr::write_csv(
    ineq_full,
    here::here("outputs", "tables", "table_4_inequality_metrics_by_year.csv")
  )
  message("SII table saved.")
}

message("Script 06 complete.")

# ============================================================
# KEY NUMBERS FOR MANUSCRIPT — single verified source of truth
# ============================================================
# All numbers cited in the manuscript should be drawn from this table.
# Generated last so it captures all upstream objects.

europe_2000 <- europe_overall %>% dplyr::filter(year == 2000)
europe_2022 <- europe_overall %>% dplyr::filter(year == 2022)

sii_2000 <- if (sii_available && nrow(sii_by_year) > 0) {
  sii_by_year %>% dplyr::filter(year == 2000) %>% dplyr::pull(SII)
} else NA_real_

sii_2022 <- if (sii_available && nrow(sii_by_year) > 0) {
  sii_by_year %>% dplyr::filter(year == 2022) %>% dplyr::pull(SII)
} else NA_real_

rii_2000 <- if (sii_available && nrow(sii_by_year) > 0) {
  sii_by_year %>% dplyr::filter(year == 2000) %>% dplyr::pull(RII)
} else NA_real_

rii_2022 <- if (sii_available && nrow(sii_by_year) > 0) {
  sii_by_year %>% dplyr::filter(year == 2022) %>% dplyr::pull(RII)
} else NA_real_

key_numbers <- tibble::tibble(
  # Europe overall ratio
  europe_ratio_2000              = europe_2000$fatal_to_chronic_ratio,
  europe_ratio_2022              = europe_2022$fatal_to_chronic_ratio,
  europe_ratio_abs_change        = europe_2022$fatal_to_chronic_ratio - europe_2000$fatal_to_chronic_ratio,
  europe_ratio_pct_change        = 100 * (europe_2022$fatal_to_chronic_ratio - europe_2000$fatal_to_chronic_ratio) / europe_2000$fatal_to_chronic_ratio,
  
  # Regional 2000
  eastern_ratio_2000             = region_summary %>% dplyr::filter(region == "Eastern Europe")  %>% dplyr::pull(ratio_2000),
  southern_ratio_2000            = region_summary %>% dplyr::filter(region == "Southern Europe") %>% dplyr::pull(ratio_2000),
  northern_ratio_2000            = region_summary %>% dplyr::filter(region == "Northern Europe") %>% dplyr::pull(ratio_2000),
  western_ratio_2000             = region_summary %>% dplyr::filter(region == "Western Europe")  %>% dplyr::pull(ratio_2000),
  
  # Regional 2022
  eastern_ratio_2022             = region_summary %>% dplyr::filter(region == "Eastern Europe")  %>% dplyr::pull(ratio_2022),
  southern_ratio_2022            = region_summary %>% dplyr::filter(region == "Southern Europe") %>% dplyr::pull(ratio_2022),
  northern_ratio_2022            = region_summary %>% dplyr::filter(region == "Northern Europe") %>% dplyr::pull(ratio_2022),
  western_ratio_2022             = region_summary %>% dplyr::filter(region == "Western Europe")  %>% dplyr::pull(ratio_2022),
  
  # Regional absolute changes
  eastern_abs_change             = region_summary %>% dplyr::filter(region == "Eastern Europe")  %>% dplyr::pull(absolute_change),
  southern_abs_change            = region_summary %>% dplyr::filter(region == "Southern Europe") %>% dplyr::pull(absolute_change),
  northern_abs_change            = region_summary %>% dplyr::filter(region == "Northern Europe") %>% dplyr::pull(absolute_change),
  western_abs_change             = region_summary %>% dplyr::filter(region == "Western Europe")  %>% dplyr::pull(absolute_change),
  
  # Largest/smallest country changes
  country_largest_change_1       = country_change$country[1],
  country_largest_change_1_val   = country_change$change_fatal_to_chronic_ratio[1],
  country_largest_change_2       = country_change$country[2],
  country_largest_change_2_val   = country_change$change_fatal_to_chronic_ratio[2],
  country_largest_change_3       = country_change$country[3],
  country_largest_change_3_val   = country_change$change_fatal_to_chronic_ratio[3],
  country_smallest_change_1      = country_change$country[nrow(country_change)],
  country_smallest_change_1_val  = country_change$change_fatal_to_chronic_ratio[nrow(country_change)],
  country_smallest_change_2      = country_change$country[nrow(country_change) - 1],
  country_smallest_change_2_val  = country_change$change_fatal_to_chronic_ratio[nrow(country_change) - 1],
  country_smallest_change_3      = country_change$country[nrow(country_change) - 2],
  country_smallest_change_3_val  = country_change$change_fatal_to_chronic_ratio[nrow(country_change) - 2],
  
  # Mixed model primary terms (year_c now centred at 2000)
  model_year_c_beta              = model_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(estimate),
  model_year_c_ci_lo             = model_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(conf.low),
  model_year_c_ci_hi             = model_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(conf.high),
  model_intercept                = model_fixed_effects %>% dplyr::filter(term == "(Intercept)") %>% dplyr::pull(estimate),
  
  # Sex
  sex_female_beta                = model_fixed_effects %>% dplyr::filter(term == "sexFemale") %>% dplyr::pull(estimate),
  sex_female_ci_lo               = model_fixed_effects %>% dplyr::filter(term == "sexFemale") %>% dplyr::pull(conf.low),
  sex_female_ci_hi               = model_fixed_effects %>% dplyr::filter(term == "sexFemale") %>% dplyr::pull(conf.high),
  sex_ratio_female_2000          = sex_summary %>% dplyr::filter(sex == "Female") %>% dplyr::pull(ratio_2000),
  sex_ratio_female_2022          = sex_summary %>% dplyr::filter(sex == "Female") %>% dplyr::pull(ratio_2022),
  sex_ratio_male_2000            = sex_summary %>% dplyr::filter(sex == "Male")   %>% dplyr::pull(ratio_2000),
  sex_ratio_male_2022            = sex_summary %>% dplyr::filter(sex == "Male")   %>% dplyr::pull(ratio_2022),
  
  # SII / RII
  sii_2000                       = sii_2000,
  sii_2022                       = sii_2022,
  rii_2000                       = rii_2000,
  rii_2022                       = rii_2022,
  
  # Cross-source validation
  globocan_incidence_pearson_r   = source_concordance_stats %>% dplyr::filter(metric == "Incidence") %>% dplyr::pull(pearson_r),
  globocan_incidence_spearman    = source_concordance_stats %>% dplyr::filter(metric == "Incidence") %>% dplyr::pull(spearman_rho),
  globocan_mortality_pearson_r   = source_concordance_stats %>% dplyr::filter(metric == "Mortality") %>% dplyr::pull(pearson_r),
  globocan_mortality_spearman    = source_concordance_stats %>% dplyr::filter(metric == "Mortality") %>% dplyr::pull(spearman_rho),
  ecis_pearson_r                 = prev_validation_stats$pearson_r,
  ecis_spearman_rho              = prev_validation_stats$spearman_rho,
  ecis_n_countries               = prev_validation_stats$n_countries,
  
  # Joinpoint breaks
  joinpoint_break_1              = if (nrow(joinpoint_breaks) >= 1) joinpoint_breaks$Est.[1] else NA_real_,
  joinpoint_break_2              = if (nrow(joinpoint_breaks) >= 2) joinpoint_breaks$Est.[2] else NA_real_,
  
  # Log model year_c (back-transformed = multiplicative change per year)
  log_model_year_c_exp_beta      = model_log_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(exp_estimate),
  log_model_year_c_exp_ci_lo     = model_log_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(exp_conf.low),
  log_model_year_c_exp_ci_hi     = model_log_fixed_effects %>% dplyr::filter(term == "year_c") %>% dplyr::pull(exp_conf.high)
)

readr::write_csv(key_numbers, here::here("outputs", "tables", "manuscript_key_numbers.csv"))
message("Manuscript key numbers saved — use this as the single source of truth for all in-text citations.")
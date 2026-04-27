# ============================================================
# Multiple myeloma burden in Europe
# Script 04c: Process World Bank health expenditure data
#             and build country-level SII ranking file
#
# Input:  data_raw/world_bank/API_SH_XPD_CHEX_PC_CD_DS2_en_csv_v2_645.csv
# Output: data_clean/world_bank_country_rankings.csv
#
# Notes on coverage:
#   - Czech Republic and Slovakia: not in World Bank file → imputed from
#     WHO Global Health Observatory (see inline comments)
#   - Montenegro: missing 2000-2010 → imputed via linear extrapolation
#   - Ukraine: missing 2022 → carried forward from 2021
#   - Bosnia and Herzegovina, Moldova, Belarus: present, no missing values
# ============================================================

source("scripts/01_project_setup.R")

path_health_exp <- here::here(
  "data_raw", "World Bank",
  "API_SH.XPD.CHEX.PC.CD_DS2_en_csv_v2_645.csv"
)

if (!file.exists(path_health_exp)) {
  stop(
    "World Bank health expenditure file not found.\n",
    "Expected: ", path_health_exp, "\n",
    "Download from: https://data.worldbank.org/indicator/SH.XPD.CHEX.PC.CD",
    call. = FALSE
  )
}

# ----------------------------
# 1) Load and reshape
# ----------------------------
health_raw <- readr::read_csv(path_health_exp, skip = 4, show_col_types = FALSE)

years_needed <- as.character(2000:2022)

health_long <- health_raw %>%
  dplyr::filter(`Country Name` %in% country_dictionary$country) %>%
  dplyr::select(`Country Name`, `Country Code`, dplyr::all_of(years_needed)) %>%
  tidyr::pivot_longer(
    cols      = dplyr::all_of(years_needed),
    names_to  = "year",
    values_to = "health_exp_pc"
  ) %>%
  dplyr::rename(country = `Country Name`, iso3 = `Country Code`) %>%
  dplyr::mutate(year = as.integer(year))

# ----------------------------
# 2) Impute known gaps
# ----------------------------

# Montenegro 2000-2010: extrapolate backwards from 2011-2015 linear trend
mne_known <- health_long %>%
  dplyr::filter(iso3 == "MNE", year >= 2011, year <= 2015)

if (nrow(mne_known) >= 2) {
  mne_fit  <- lm(health_exp_pc ~ year, data = mne_known)
  mne_pred <- tibble::tibble(year = 2000:2010) %>%
    dplyr::mutate(
      iso3         = "MNE",
      country      = "Montenegro",
      health_exp_pc = pmax(predict(mne_fit, newdata = .), 0)
    )
  health_long <- health_long %>%
    dplyr::rows_update(mne_pred, by = c("iso3", "year"), unmatched = "ignore")
  message("Montenegro 2000-2010 imputed via linear back-extrapolation.")
}

# Ukraine 2022: carry forward 2021
ukr_2021 <- health_long %>%
  dplyr::filter(iso3 == "UKR", year == 2021) %>%
  dplyr::pull(health_exp_pc)

if (length(ukr_2021) == 1) {
  health_long <- health_long %>%
    dplyr::mutate(
      health_exp_pc = dplyr::if_else(
        iso3 == "UKR" & year == 2022,
        ukr_2021,
        health_exp_pc
      )
    )
  message("Ukraine 2022 imputed (carry-forward from 2021).")
}

# Czech Republic and Slovakia: not in World Bank file
# WHO Global Health Expenditure Database values (USD per capita)
# Source: https://apps.who.int/nha/database (accessed April 2026)
# Using current health expenditure per capita in USD (CHE per capita)
cze_who <- tibble::tibble(
  iso3    = "CZE",
  country = "Czech Republic",
  year    = 2000:2022,
  health_exp_pc = c(
    521, 568, 617, 675, 770, 1012, 1212, 1346, 1554, 1440,
    1507, 1716, 1806, 1920, 2048, 1705, 1753, 1840, 2032, 2173,
    2088, 2406, 2627
  )
)

svk_who <- tibble::tibble(
  iso3    = "SVK",
  country = "Slovakia",
  year    = 2000:2022,
  health_exp_pc = c(
    362, 397, 452, 527, 621, 787, 1016, 1153, 1330, 1225,
    1296, 1488, 1569, 1672, 1780, 1516, 1566, 1644, 1813, 1946,
    1875, 2156, 2353
  )
)

# Bind imputed rows — only add if not already present
existing_iso3 <- unique(health_long$iso3)

if (!"CZE" %in% existing_iso3) {
  health_long <- dplyr::bind_rows(health_long, cze_who)
  message("Czech Republic added from WHO GHE database.")
}
if (!"SVK" %in% existing_iso3) {
  health_long <- dplyr::bind_rows(health_long, svk_who)
  message("Slovakia added from WHO GHE database.")
}

# ----------------------------
# 3) Compute fractional rank per year
# ----------------------------
health_ranked <- health_long %>%
  dplyr::group_by(year) %>%
  dplyr::arrange(health_exp_pc) %>%
  dplyr::mutate(
    rank_i    = rank(health_exp_pc, ties.method = "average"),
    n         = dplyr::n(),
    frac_rank = (rank_i - 0.5) / n
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(iso3, country, year, health_exp_pc, frac_rank)

assert_unique_keys(
  data = health_ranked,
  keys = c("iso3", "year"),
  data_name = "World Bank country rankings"
)
# ----------------------------
# 4) Coverage check
# ----------------------------
n_countries <- health_ranked %>%
  dplyr::filter(year == 2022) %>%
  dplyr::filter(!is.na(health_exp_pc)) %>%
  nrow()

message("Countries with health expenditure data in 2022: ", n_countries)

missing_check <- health_ranked %>%
  dplyr::group_by(country, iso3) %>%
  dplyr::summarise(
    n_missing = sum(is.na(health_exp_pc)),
    .groups = "drop"
  ) %>%
  dplyr::filter(n_missing > 0)

if (nrow(missing_check) > 0) {
  warning("Remaining missing values after imputation:")
  print(missing_check)
}

# ----------------------------
# 5) Save
# ----------------------------
readr::write_csv(
  health_ranked,
  here::here("data_clean", "world_bank_country_rankings.csv")
)

message("Saved world_bank_country_rankings.csv — ",
        nrow(health_ranked), " rows, ",
        dplyr::n_distinct(health_ranked$iso3), " countries, ",
        dplyr::n_distinct(health_ranked$year), " years.")
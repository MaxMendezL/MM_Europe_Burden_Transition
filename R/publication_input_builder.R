# Explicit input validation and assembly for the publication analysis.
# Numerical transformations and source checks come from the saved publication
# package. Output handling uses the current repository's separate run folders.
# Source quality_checks.R, raw_source_reconciliation.R and
# duration_prevalence_comparison.R into the same environment as this module.
# Loading the module defines functions; the runner calls build_publication_inputs().

.input_stop <- function(...) stop(..., call. = FALSE)
.input_rates <- c("incidence_rate", "prevalence_rate", "deaths_rate",
                  "dalys_rate", "yll_rate", "yld_rate")
.input_context <- c("population_wb", "health_exp_pc_ppp_observed",
                    "health_exp_pc_nominal_observed", "gdp_pc_ppp_constant")
.input_key <- function(x, fields) do.call(paste, c(x[fields], sep = "|"))

standardise_country_names <- function(x) {
  x <- trimws(as.character(x))
  replacements <- c(
    "Czechia" = "Czech Republic", "Republic of Moldova" = "Moldova",
    "The Republic of Moldova" = "Moldova",
    "North Macedonia (Republic of)" = "North Macedonia",
    "The former Yugoslav Republic of Macedonia" = "North Macedonia",
    "United Kingdom of Great Britain and Northern Ireland" = "United Kingdom",
    "UK" = "United Kingdom", "UnitedKingdom" = "United Kingdom",
    "Bosnia and Herz." = "Bosnia and Herzegovina",
    "Bosnia-Herzegovina" = "Bosnia and Herzegovina", "Russian Federation" = "Russia"
  )
  index <- match(x, names(replacements))
  x[!is.na(index)] <- unname(replacements[index[!is.na(index)]])
  x
}

.input_path <- function(path, root) {
  if (length(path) != 1L || is.na(path) || !nzchar(trimws(path)))
    .input_stop("Every selected input needs one explicit nonempty file path.")
  if (!grepl("^(/|[A-Za-z]:)", path)) path <- file.path(root, path)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

read_input_configuration <- function(path, root = ".") {
  root <- normalizePath(root, mustWork = TRUE)
  path <- .input_path(path, root)
  if (!file.exists(path)) .input_stop("Input configuration not found: ", path)
  environment <- new.env(parent = baseenv())
  sys.source(path, envir = environment)
  config <- environment$inputs
  if (!is.list(config) || !identical(as.integer(config$schema_version), 1L))
    .input_stop("Input configuration must define inputs with schema_version = 1L.")
  if (length(config$mode) != 1L || !config$mode %in% c("canonical", "components", "gbd_raw"))
    .input_stop("inputs$mode must be canonical, components, or gbd_raw.")
  if (length(config$external_mode) != 1L || !config$external_mode %in% c("canonical", "cleaned_sources"))
    .input_stop("inputs$external_mode must be canonical or cleaned_sources.")
  if (!is.list(config$files)) .input_stop("inputs$files must be a named list of explicit paths.")
  config$config_path <- path
  config$root <- root
  config
}

# The runner first creates a new run directory beneath the configured run root.
# Its inputs and input_audit subdirectories must be fresh. The analysis must
# subsequently read this exact inputs directory.
validate_publication_input_layout <- function(config) {
  assigned <- function(x) is.character(x) && length(x) == 1L &&
    !is.na(x) && nzchar(trimws(x))
  if (!assigned(config$run_root) || !assigned(config$output_dir) || !assigned(config$log_dir))
    .input_stop("The publication runner must assign run_root, output_dir and log_dir before building inputs.")

  run_root <- .input_path(config$run_root, config$root)
  outputs_root <- file.path(config$root, "outputs")
  if (!dir.exists(run_root) || !dir.exists(outputs_root))
    .input_stop("The publication runner must create its run root before building inputs.")
  run_root <- normalizePath(run_root, winslash = "/", mustWork = TRUE)
  outputs_root <- normalizePath(outputs_root, winslash = "/", mustWork = TRUE)
  if (!startsWith(run_root, paste0(outputs_root, "/")))
    .input_stop("The publication run root must be a subdirectory of the repository's outputs folder.")

  output_dir <- .input_path(config$output_dir, config$root)
  log_dir <- .input_path(config$log_dir, config$root)
  if (!dir.exists(dirname(output_dir)) || !dir.exists(dirname(log_dir)))
    .input_stop("The publication runner must create a new parent run directory first.")
  run_dir <- normalizePath(dirname(output_dir), winslash = "/", mustWork = TRUE)
  log_parent <- normalizePath(dirname(log_dir), winslash = "/", mustWork = TRUE)
  if (!identical(dirname(run_dir), run_root) || !identical(log_parent, run_dir) ||
      basename(output_dir) != "inputs" || basename(log_dir) != "input_audit")
    .input_stop("Input products and audit records must use inputs and input_audit in the same new publication run.")

  output_dir <- file.path(run_dir, "inputs")
  log_dir <- file.path(run_dir, "input_audit")
  if (file.exists(output_dir) || file.exists(log_dir))
    .input_stop("The input or input-audit destination already exists. Start a fresh publication run.")
  list(run_dir = run_dir, output_dir = output_dir, log_dir = log_dir)
}

preflight_publication_inputs <- function(config, fail = TRUE) {
  roles <- c("country_definitions", "comparators", "nordic_duration",
    switch(config$mode,
      canonical = "master",
      components = c("gbd_clean", "world_bank_context"),
      gbd_raw = c("gbd_primary", "gbd_supplement", "world_bank_context")),
    if (config$external_mode == "canonical") "external_comparisons" else
      c("globocan_clean", "ecis_clean"))
  if ("source_coverage" %in% names(config$files)) roles <- c(roles, "source_coverage")
  missing_keys <- setdiff(roles, names(config$files))
  if (length(missing_keys)) .input_stop("Input configuration is missing: ", paste(missing_keys, collapse = ", "))
  paths <- vapply(config$files[roles], .input_path, character(1), root = config$root)
  paths <- c(configuration = config$config_path,
    source_metadata = .input_path(config$source_metadata, config$root), paths)
  result <- data.frame(role = names(paths), path = unname(paths),
    present = file.exists(paths) & !dir.exists(paths), stringsAsFactors = FALSE)
  result$bytes <- NA_real_
  result$md5 <- NA_character_
  result$bytes[result$present] <- file.info(result$path[result$present])$size
  result$md5[result$present] <- unname(tools::md5sum(result$path[result$present]))
  if (fail && any(!result$present))
    .input_stop("Required publication inputs are missing. No data were built.\n",
      paste(paste0("  ", result$role[!result$present], ": ", result$path[!result$present]), collapse = "\n"),
      "\nReview the explicit paths in config/publication_inputs.R. ",
      "Retained summary tables do not replace missing country-year source data.")
  result
}

.input_read <- function(path) {
  x <- utils::read.csv(path, colClasses = "character", stringsAsFactors = FALSE,
    check.names = FALSE, na.strings = c("", "NA", "N/A", "NaN"), fileEncoding = "UTF-8")
  if (!nrow(x)) .input_stop("Input is empty: ", path)
  if (anyDuplicated(names(x))) .input_stop("Input has duplicate column names: ", path)
  x
}

.input_numbers <- function(x, columns, label, allow_missing = FALSE, positive = FALSE) {
  require_columns(x, columns, label)
  for (column in columns) x[[column]] <- parse_source_number(x[[column]], paste(label, column))
  check_numeric(x, columns, label, allow_missing = allow_missing, positive = positive)
  x
}

.input_sexes <- function(x, label) {
  replacements <- c("Both" = "Both", "Both sexes" = "Both", "both" = "Both",
                    "Female" = "Female", "Females" = "Female", "female" = "Female",
                    "Male" = "Male", "Males" = "Male", "male" = "Male")
  index <- match(trimws(as.character(x)), names(replacements))
  if (anyNA(index)) .input_stop(label, " has an unrecognised or missing sex category.")
  unname(replacements[index])
}

.input_dictionary <- function(x) {
  require_columns(x, c("iso3", "country", "region"), "country definitions")
  x <- x[c("iso3", "country", "region")]
  if (anyNA(x) || any(!nzchar(trimws(as.matrix(x)))))
    .input_stop("Country definitions contain missing labels.")
  check_keys(x, "iso3", "country definitions")
  check_keys(x, "country", "country definitions")
  expected <- c("Eastern Europe" = 9L, "Northern Europe" = 10L,
                "Southern Europe" = 13L, "Western Europe" = 7L)
  counts <- table(factor(x$region, levels = names(expected)))
  if (nrow(x) != 39L || any(!x$region %in% names(expected)) ||
      !identical(as.integer(counts), unname(expected)))
    .input_stop("Country definitions do not match the 39-country study panel (9/10/13/7 by region).")
  x[order(x$region, x$country), , drop = FALSE]
}

.input_country_labels <- function(x, dictionary, label) {
  require_columns(x, "iso3", label)
  x$iso3 <- toupper(trimws(x$iso3))
  index <- match(x$iso3, dictionary$iso3)
  if (anyNA(index)) .input_stop(label, " contains missing or unrecognised ISO3 identifiers: ",
    paste(unique(x$iso3[is.na(index)]), collapse = ", "))
  if ("country" %in% names(x)) {
    country <- standardise_country_names(x$country)
    if (anyNA(country) || any(country != dictionary$country[index]))
      .input_stop(label, " contains country names inconsistent with its ISO3 identifiers.")
  }
  if ("region" %in% names(x) && (anyNA(x$region) || any(x$region != dictionary$region[index])))
    .input_stop(label, " has regional labels that differ from the tracked country definitions.")
  x$country <- dictionary$country[index]
  x$region <- dictionary$region[index]
  x
}

.input_check_expected <- function(x, expected, keys, label) {
  check_keys(x, keys, label)
  actual_key <- .input_key(x, keys)
  expected_key <- .input_key(expected, keys)
  missing <- setdiff(expected_key, actual_key)
  extra <- setdiff(actual_key, expected_key)
  if (length(missing) || length(extra))
    .input_stop(label, " does not match the planned panel: ", length(missing),
      " missing and ", length(extra), " unexpected rows. First affected key: ",
      c(missing, extra)[1])
  invisible(TRUE)
}

.input_master_rates <- function(x, dictionary) {
  x <- .input_country_labels(x, dictionary, "GBD master")
  require_columns(x, c("year", "sex", .input_rates), "GBD master")
  x$sex <- .input_sexes(x$sex, "GBD master")
  x <- .input_numbers(x, c("year", .input_rates), "GBD master", positive = TRUE)
  derived <- intersect(c("yll_yld_ratio", "yld_share_dalys", "yll_share_dalys"), names(x))
  if (length(derived)) x <- .input_numbers(x, derived, "supplied GBD composition", positive = TRUE)
  expected <- expand.grid(iso3 = dictionary$iso3, sex = c("Both", "Female", "Male"),
    year = 2000:2022, stringsAsFactors = FALSE)
  .input_check_expected(x, expected, c("iso3", "sex", "year"), "GBD master")
  check_rate_panel(x, years = 2000:2022, label = "GBD master",
                   expected_sexes = c("Both", "Female", "Male"))
  # Marginal source bounds remain marginal; no ratio/share/change bounds are formed.
  for (rate in .input_rates) {
    fields <- paste0(rate, c("_lower", "_upper"))
    if (any(fields %in% names(x)) && !all(fields %in% names(x)))
      .input_stop("Both marginal source bounds are required for ", rate, ".")
    if (all(fields %in% names(x))) {
      x <- .input_numbers(x, fields, "GBD marginal bounds", allow_missing = TRUE)
      lower <- x[[fields[1]]]; upper <- x[[fields[2]]]
      if (any(xor(is.na(lower), is.na(upper))) ||
          any(lower > x[[rate]] | upper < x[[rate]] | lower < 0, na.rm = TRUE))
        .input_stop("Invalid marginal source bounds for ", rate, ".")
    }
  }
  x
}

.input_raw_gbd <- function(primary, supplement, dictionary) {
  reconciliation <- reconcile_gbd_exports(primary, supplement, dictionary$country)
  raw <- reconciliation$data
  require_columns(raw, c("sex_name", "measure_name"), "reconciled GBD export")
  measure_map <- c("Incidence" = "incidence", "Prevalence" = "prevalence",
    "Deaths" = "deaths", "DALYs (Disability-Adjusted Life Years)" = "dalys",
    "YLLs (Years of Life Lost)" = "yll", "YLDs (Years Lived with Disability)" = "yld")
  keep <- raw$cause_name == "Multiple myeloma" & raw$age_name == "Age-standardized" &
    raw$metric_name == "Rate" & raw$year %in% 2000:2022 &
    standardise_country_names(raw$location_name) %in% dictionary$country &
    raw$measure_name %in% names(measure_map)
  if (anyNA(keep)) .input_stop("Raw GBD selection fields contain missing values.")
  raw <- raw[keep, , drop = FALSE]
  long <- data.frame(country = standardise_country_names(raw$location_name),
    sex = .input_sexes(raw$sex_name, "GBD export"),
    year = parse_source_number(raw$year, "GBD year"),
    measure = unname(measure_map[raw$measure_name]), metric = "rate",
    age_group = "Age-standardized", val = parse_source_number(raw$val, "GBD val"),
    lower = parse_source_number(raw$lower, "GBD lower"),
    upper = parse_source_number(raw$upper, "GBD upper"), stringsAsFactors = FALSE)
  long$iso3 <- dictionary$iso3[match(long$country, dictionary$country)]
  check_planned_gbd_panel(long, dictionary$iso3)
  result <- unique(long[c("iso3", "country", "sex", "year")])
  key <- .input_key(result, c("iso3", "sex", "year"))
  for (measure in unname(measure_map)) {
    part <- long[long$measure == measure, , drop = FALSE]
    index <- match(key, .input_key(part, c("iso3", "sex", "year")))
    result[[paste0(measure, "_rate")]] <- part$val[index]
    result[[paste0(measure, "_rate_lower")]] <- part$lower[index]
    result[[paste0(measure, "_rate_upper")]] <- part$upper[index]
  }
  list(data = .input_master_rates(result, dictionary), reconciliation = reconciliation$summary)
}

.input_context_panel <- function(x, dictionary) {
  x <- .input_country_labels(x, dictionary, "World Bank context")
  x <- .input_numbers(x, c("year", .input_context), "World Bank context", allow_missing = TRUE)
  expected <- expand.grid(iso3 = dictionary$iso3, year = 2000:2022, stringsAsFactors = FALSE)
  .input_check_expected(x, expected, c("iso3", "year"), "World Bank context")
  check_numeric(x, "population_wb", "World Bank population", positive = TRUE)
  for (column in setdiff(.input_context, "population_wb"))
    if (any(x[[column]] <= 0, na.rm = TRUE))
      .input_stop(column, " must contain positive observed values or missing values.")
  missing_ppp <- function(year) x$iso3[x$year == year & is.na(x$health_exp_pc_ppp_observed)]
  if (!setequal(missing_ppp(2000), "MNE"))
    .input_stop("Baseline PPP coverage differs from the retained 38-country analysis (Montenegro missing).")
  if (!setequal(missing_ppp(2022), "UKR"))
    .input_stop("2022 PPP coverage differs from the retained 38-country analysis (Ukraine missing).")
  incomplete <- unique(x$iso3[is.na(x$health_exp_pc_ppp_observed)])
  if (!setequal(incomplete, c("MNE", "UKR")))
    .input_stop("Complete-period PPP coverage differs from the recorded 37-country panel.")
  if (anyNA(x$gdp_pc_ppp_constant[x$year == 2022]))
    .input_stop("The 2022 GDP sensitivity requires observed GDP for all 39 countries.")
  # Build the current sensitivity from observed values, never from a PPP series.
  observed <- x$health_exp_pc_nominal_observed
  sensitivity <- observed
  ukr_2022 <- which(x$iso3 == "UKR" & x$year == 2022)
  ukr_2021 <- which(x$iso3 == "UKR" & x$year == 2021)
  if (!is.na(observed[ukr_2022]))
    .input_stop("Retained Ukraine 2022 nominal expenditure was missing; an observed replacement needs a documented source-vintage review.")
  if (is.na(observed[ukr_2021])) .input_stop("Ukraine 2021 nominal expenditure is required for its 2022 sensitivity value.")
  sensitivity[ukr_2022] <- observed[ukr_2021]
  if (anyNA(sensitivity[x$year == 2022]))
    .input_stop("The nominal 2022 sensitivity remains incomplete after the specified Ukraine carry-forward.")
  historical <- data.frame(iso3 = character(), year = numeric(), supplied_value = numeric(),
    publication_value = numeric(), reason = character(), stringsAsFactors = FALSE)
  if ("health_exp_pc_nominal_sensitivity" %in% names(x)) {
    supplied <- parse_source_number(x$health_exp_pc_nominal_sensitivity, "supplied nominal sensitivity")
    different <- xor(is.na(supplied), is.na(sensitivity)) |
      (!is.na(supplied) & !is.na(sensitivity) & abs(supplied - sensitivity) > 1e-10)
    # Historical Montenegro reconstructions are preserved in the source file and
    # logged, but no longer injected into unrelated analysis years.
    allowed <- x$iso3 == "MNE" & x$year %in% 2000:2010 & is.na(observed)
    if (any(different & !allowed))
      .input_stop("Supplied nominal sensitivity differs from the declared observed-value/Ukraine carry-forward rule outside historical Montenegro values.")
    if (any(different)) historical <- data.frame(iso3 = x$iso3[different], year = x$year[different],
      supplied_value = supplied[different], publication_value = sensitivity[different],
      reason = "Historical nominal reconstruction retained in original input; not used in publication sensitivity", stringsAsFactors = FALSE)
  }
  x$health_exp_pc_nominal_sensitivity <- sensitivity
  x$nominal_sensitivity_imputed <- FALSE
  x$nominal_sensitivity_imputed[ukr_2022] <- TRUE
  x$nominal_sensitivity_method <- "Observed"
  x$nominal_sensitivity_method[is.na(sensitivity)] <- "Unavailable"
  x$nominal_sensitivity_method[ukr_2022] <- "Ukraine 2021 observed nominal value carried forward to 2022"
  columns <- c("iso3", "country", "region", "year", .input_context,
    "health_exp_pc_nominal_sensitivity", "nominal_sensitivity_imputed", "nominal_sensitivity_method")
  list(data = x[columns], historical_nominal = historical)
}

.input_master_context <- function(master) {
  require_columns(master, .input_context, "canonical master")
  fields <- c("iso3", "country", "region", "year", .input_context,
              intersect("health_exp_pc_nominal_sensitivity", names(master)))
  context <- unique(master[fields])
  check_keys(context, c("iso3", "year"), "canonical master context repeated across sexes")
  context
}

.input_comparators <- function(x, master, dictionary) {
  x <- .input_country_labels(x, dictionary, "disease comparators")
  require_columns(x, c("cause", "sex", "year", "yll_rate", "yld_rate"), "disease comparators")
  x$sex <- .input_sexes(x$sex, "disease comparators")
  x$cause[x$cause == "Chronic myeloid leukemia"] <- "Chronic myeloid leukaemia"
  x <- x[x$sex == "Both", , drop = FALSE]
  causes <- c("Multiple myeloma", "Chronic myeloid leukaemia", "Pancreatic cancer")
  if (anyNA(x$cause) || any(!x$cause %in% causes)) .input_stop("Unrecognised cause in comparator input.")
  x <- .input_numbers(x, c("year", "yll_rate", "yld_rate"), "disease comparators", positive = TRUE)
  countries <- setdiff(dictionary$iso3, "ROU")
  expected_mm <- master[master$sex == "Both" & master$iso3 %in% countries,
    c("iso3", "country", "region", "sex", "year", "yll_rate", "yld_rate")]
  expected_mm$cause <- "Multiple myeloma"
  columns <- c("iso3", "country", "region", "sex", "year", "cause", "yll_rate", "yld_rate")
  x <- x[columns]
  if (!any(x$cause == "Multiple myeloma")) x <- rbind(x, expected_mm[columns])
  expected <- expand.grid(iso3 = countries, sex = "Both", year = 2000:2022,
    cause = causes, stringsAsFactors = FALSE)
  .input_check_expected(x, expected, c("iso3", "sex", "year", "cause"), "disease comparators")
  mm <- x[x$cause == "Multiple myeloma", ]
  index <- match(.input_key(mm, c("iso3", "sex", "year")),
                 .input_key(expected_mm, c("iso3", "sex", "year")))
  if (any(abs(mm$yll_rate - expected_mm$yll_rate[index]) > 1e-10) ||
      any(abs(mm$yld_rate - expected_mm$yld_rate[index]) > 1e-10))
    .input_stop("Comparator MM estimates differ from the primary master on the common 38-country panel.")
  x[order(x$cause, x$iso3, x$year), ]
}

.input_external_from_cleaned <- function(globocan, ecis, master, dictionary) {
  globocan <- .input_country_labels(globocan, dictionary, "cleaned GLOBOCAN")
  ecis <- .input_country_labels(ecis, dictionary, "cleaned ECIS")
  require_columns(globocan, c("sex", "incidence_asr", "mortality_asr"), "cleaned GLOBOCAN")
  require_columns(ecis, c("sex", "year", "prevalence_asr"), "cleaned ECIS")
  globocan$sex <- .input_sexes(globocan$sex, "GLOBOCAN")
  ecis$sex <- .input_sexes(ecis$sex, "ECIS")
  globocan <- globocan[globocan$sex == "Both", ]
  ecis <- ecis[ecis$sex == "Both", ]
  if ("year" %in% names(globocan) && any(is.na(globocan$year) | globocan$year != "2022"))
    .input_stop("GLOBOCAN comparison requires year 2022.")
  if (any(is.na(ecis$year) | ecis$year != "2020")) .input_stop("ECIS comparison requires year 2020.")
  check_keys(globocan, "iso3", "cleaned GLOBOCAN")
  check_keys(ecis, "iso3", "cleaned ECIS")
  globocan <- .input_numbers(globocan, c("incidence_asr", "mortality_asr"), "GLOBOCAN", positive = TRUE)
  ecis <- .input_numbers(ecis, "prevalence_asr", "ECIS", allow_missing = TRUE)
  make <- function(x, source_pair, metric, year, source_column, gbd_column) {
    gbd <- master[master$sex == "Both" & master$year == year, ]
    data.frame(iso3 = x$iso3, source_pair = source_pair, metric = metric, year = year,
      gbd_value = gbd[[gbd_column]][match(x$iso3, gbd$iso3)],
      external_value = x[[source_column]], stringsAsFactors = FALSE)
  }
  paired_ecis <- ecis[!is.na(ecis$prevalence_asr), , drop = FALSE]
  long <- rbind(
    make(globocan, "GBD 2022 and GLOBOCAN 2022", "Incidence", 2022L, "incidence_asr", "incidence_rate"),
    make(globocan, "GBD 2022 and GLOBOCAN 2022", "Mortality", 2022L, "mortality_asr", "deaths_rate"),
    make(paired_ecis, "GBD 2020 and ECIS 2020", "Prevalence", 2020L, "prevalence_asr", "prevalence_rate"))
  list(data = long, ecis_source_fields = ecis)
}

.input_external <- function(x, master, dictionary) {
  x <- .input_country_labels(x, dictionary, "external comparisons")
  require_columns(x, c("source_pair", "metric", "year", "gbd_value", "external_value"), "external comparisons")
  x <- .input_numbers(x, c("year", "gbd_value", "external_value"), "external comparisons", positive = TRUE)
  check_keys(x, c("source_pair", "metric", "iso3"), "external comparisons")
  specs <- data.frame(source_pair = c("GBD 2022 and GLOBOCAN 2022", "GBD 2022 and GLOBOCAN 2022", "GBD 2020 and ECIS 2020"),
    metric = c("Incidence", "Mortality", "Prevalence"), year = c(2022, 2022, 2020),
    gbd_column = c("incidence_rate", "deaths_rate", "prevalence_rate"), n = c(39L, 39L, 30L), stringsAsFactors = FALSE)
  actual <- unique(x[c("source_pair", "metric", "year")])
  .input_check_expected(actual, specs, c("source_pair", "metric", "year"), "external comparison groups")
  for (i in seq_len(nrow(specs))) {
    row <- specs[i, ]
    part <- x[x$source_pair == row$source_pair & x$metric == row$metric, ]
    if (nrow(part) != row$n) .input_stop(row$metric, " comparison needs ", row$n, " paired countries.")
    if (row$metric != "Prevalence" && !setequal(part$iso3, dictionary$iso3))
      .input_stop("GLOBOCAN comparison must use the complete primary country panel.")
    if (row$metric == "Prevalence" && "GBR" %in% part$iso3)
      .input_stop("A UK national ECIS age-standardised rate was not available in the retained comparison; do not derive it from national crude counts.")
    gbd <- master[master$sex == "Both" & master$year == row$year, ]
    expected <- gbd[[row$gbd_column]][match(part$iso3, gbd$iso3)]
    if (any(abs(expected - part$gbd_value) > 1e-10))
      .input_stop("GBD values in the ", row$metric, " comparison differ from the primary master.")
  }
  columns <- c("iso3", "country", "region", "source_pair", "metric", "year", "gbd_value", "external_value")
  x[order(x$source_pair, x$metric, x$iso3), columns]
}

.input_nordic <- function(x, dictionary) {
  x <- .input_country_labels(x, dictionary, "NORDCAN duration prevalence")
  numeric <- c("duration_years", "prevalent_cases", "population", "conf_low_cases",
               "conf_high_cases", "asr_european2013_per100000")
  x <- .input_numbers(x, numeric, "NORDCAN duration prevalence", allow_missing = TRUE)
  x$sex <- .input_sexes(x$sex, "NORDCAN")
  declarations <- c(source_family = "NORDCAN", source_version = "9.6", age_group = "All ages",
    case_definition = "ICD-10 C90", prevalence_definition = "Limited-duration prevalence",
    coverage = "National", population_basis = "Resident population")
  require_columns(x, names(declarations), "NORDCAN source metadata")
  for (field in names(declarations))
    if (any(is.na(x[[field]]) | as.character(x[[field]]) != declarations[[field]]))
      .input_stop("NORDCAN ", field, " does not match the retained study definition.")
  expected <- expand.grid(iso3 = c("DNK", "FIN", "ISL", "NOR", "SWE"),
    sex = c("Both", "Female", "Male"), index_date = paste0(2000:2022, "-12-31"),
    duration_years = c(1L, 3L, 5L, 10L), stringsAsFactors = FALSE)
  .input_check_expected(x, expected, c("iso3", "sex", "index_date", "duration_years"), "NORDCAN duration prevalence")
  validate_duration_prevalence(x)
  x[order(x$iso3, x$sex, x$index_date, x$duration_years), setdiff(names(x), "region")]
}

# Build all inputs in memory and validate every publication panel before writing.
build_publication_inputs <- function(config, overwrite = FALSE) {
  if (!identical(overwrite, FALSE))
    .input_stop("Publication inputs require fresh run directories; overwriting an earlier run is disabled.")
  inventory <- preflight_publication_inputs(config)
  layout <- validate_publication_input_layout(config)
  paths <- setNames(inventory$path, inventory$role)
  dictionary <- .input_dictionary(.input_read(paths[["country_definitions"]]))
  meta_env <- new.env(parent = baseenv())
  sys.source(paths[["source_metadata"]], envir = meta_env)
  metadata <- meta_env$source_metadata
  check_source_metadata(metadata, "gbd")
  check_source_metadata(metadata, "ecis")
  reconciliation <- data.frame(status = "Raw overlap reconciliation not repeated: explicit pre-reconciled input selected", stringsAsFactors = FALSE)
  if (config$mode == "canonical") {
    original <- .input_read(paths[["master"]])
    master <- .input_master_rates(original, dictionary)
    context <- .input_context_panel(.input_master_context(master), dictionary)
  } else {
    if (config$mode == "gbd_raw") {
      raw <- .input_raw_gbd(.input_read(paths[["gbd_primary"]]), .input_read(paths[["gbd_supplement"]]), dictionary)
      master <- raw$data; reconciliation <- raw$reconciliation
      original <- master
    } else {
      original <- .input_read(paths[["gbd_clean"]])
      master <- .input_master_rates(original, dictionary)
    }
    context <- .input_context_panel(.input_read(paths[["world_bank_context"]]), dictionary)
  }
  retained <- c("iso3", "country", "region", "sex", "year", .input_rates,
    intersect(as.vector(outer(.input_rates, c("_lower", "_upper"), paste0)), names(master)))
  # Derived ratio/share uncertainty from the early scripts is never carried forward.
  master <- master[retained]
  index <- match(.input_key(master, c("iso3", "year")), .input_key(context$data, c("iso3", "year")))
  context_columns <- setdiff(names(context$data), c("iso3", "country", "region", "year"))
  master[context_columns] <- context$data[index, context_columns]
  master <- master[order(master$iso3, master$sex, master$year), ]
  rownames(master) <- NULL
  comparators <- .input_comparators(.input_read(paths[["comparators"]]), master, dictionary)
  nordic <- .input_nordic(.input_read(paths[["nordic_duration"]]), dictionary)
  ecis_fields <- NULL
  if (config$external_mode == "canonical") external <- .input_read(paths[["external_comparisons"]]) else {
    paired <- .input_external_from_cleaned(.input_read(paths[["globocan_clean"]]),
      .input_read(paths[["ecis_clean"]]), master, dictionary)
    external <- paired$data; ecis_fields <- paired$ecis_source_fields
  }
  external <- .input_external(external, master, dictionary)
  output_dir <- layout$output_dir
  log_dir <- layout$log_dir
  if (!"source_coverage" %in% names(paths) && file.exists(file.path(output_dir, "source_coverage.csv")))
    .input_stop("Unselected source_coverage.csv is present in the input destination. ",
      "Configure the intended coverage file explicitly or remove the previous generated copy before rebuilding; ",
      "the analysis must not silently read stale coverage metadata.")
  products <- list(master = master, country_definitions = dictionary, comparators = comparators,
                   nordic_duration = nordic, external_comparisons = external)
  if ("source_coverage" %in% names(paths)) {
    coverage <- .input_read(paths[["source_coverage"]])
    .input_country_labels(coverage, dictionary, "retained original source coverage")
    .input_check_expected(coverage, dictionary, "iso3", "retained original source coverage")
    products$source_coverage <- coverage
  }
  destination <- file.path(output_dir, paste0(names(products), ".csv"))
  # Recheck immediately before creating the output directories. Directory creation
  # also refuses reuse if another process has created the same destination.
  validate_publication_input_layout(config)
  if (any(file.exists(destination)))
    .input_stop("A generated input file already exists. Start a fresh publication run.")
  if (!dir.create(output_dir, recursive = FALSE, showWarnings = FALSE))
    .input_stop("Could not create the fresh input directory: ", output_dir)
  if (!dir.create(log_dir, recursive = FALSE, showWarnings = FALSE))
    .input_stop("Could not create the fresh input-audit directory: ", log_dir)
  for (i in seq_along(products)) {
    if (names(products)[i] == "source_coverage") {
      if (!file.copy(paths[["source_coverage"]], destination[i], overwrite = FALSE))
        .input_stop("Could not preserve the original source-coverage metadata.")
    } else utils::write.csv(products[[i]], destination[i], row.names = FALSE, na = "")
  }
  utils::write.csv(inventory, file.path(log_dir, "input_files.csv"), row.names = FALSE, na = "")
  utils::write.csv(reconciliation, file.path(log_dir, "gbd_export_reconciliation.csv"), row.names = FALSE, na = "")
  utils::write.csv(context$historical_nominal, file.path(log_dir, "historical_nominal_values_not_used.csv"), row.names = FALSE, na = "")
  omitted <- setdiff(names(original), names(master))
  utils::write.csv(data.frame(column = omitted,
    handling = rep("Not imported into publication master; original input retained and checksummed", length(omitted))),
    file.path(log_dir, "noncanonical_master_columns.csv"), row.names = FALSE)
  declarations <- do.call(rbind, lapply(names(metadata), function(source)
    do.call(rbind, lapply(names(metadata[[source]]), function(field) data.frame(source = source,
      field = field, value = paste(as.character(metadata[[source]][[field]]), collapse = "; "), stringsAsFactors = FALSE)))))
  utils::write.csv(declarations, file.path(log_dir, "source_declarations.csv"), row.names = FALSE, na = "")
  if (!is.null(ecis_fields)) utils::write.csv(ecis_fields, file.path(log_dir, "ecis_source_fields.csv"), row.names = FALSE, na = "")
  summary <- data.frame(product = names(products), rows = vapply(products, nrow, integer(1)),
    path = destination, md5 = unname(tools::md5sum(destination)), stringsAsFactors = FALSE)
  utils::write.csv(summary, file.path(log_dir, "built_inputs.csv"), row.names = FALSE)
  message("Validated publication inputs written to ", output_dir,
    ". The run records source declarations; unknown source settings remain explicitly unverified.")
  invisible(summary)
}

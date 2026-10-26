# # Nordic duration-specific prevalence across 2000-2022
# Added comparable national measurements from NORDCAN release 9.6. The same
# release provides annual counts for Denmark, Finland, Iceland, Norway and
# Sweden, with ICD-10 C90, all ages and separate Both/Male/Female measurements.
# Cumulative one-, three-, five- and ten-year prevalence gives disjoint diagnosis
# windows. People in the five-to-ten-year window provide a direct measurement
# of longer-term survivors alive at each date.
#
# Inputs are the saved official API response, cancer dictionary and source
# manifest under data_reference. The checked CSV makes the extraction readable.
# Outputs include annual duration windows, country-specific endpoint changes,
# source checks and three figures under
# outputs/duration_prevalence/<run>. Run from the project root:
# Rscript scripts/14_duration_prevalence_comparison.R.
# Sourcing this script defines its functions for checks or reuse.

# ## Reconcile the readable table with the official API response
# The source manifest identifies the exact downloaded files. Every selected
# country, year, sex, duration count and population is matched to the response.
# The original total-prevalence rows remain in the API snapshot for review.
# Duration calculations use the four limited-duration measurements.
validate_nordcan_duration_reference <- function(reference_dir = "data_reference") {
  if (!requireNamespace("jsonlite", quietly = TRUE))
    stop("Install the project's jsonlite dependency to read the official API snapshot.", call. = FALSE)
  manifest_path <- file.path(reference_dir, "duration_multicountry_source_manifest.csv")
  csv_path <- file.path(reference_dir, "duration_multicountry_nordcan_v96.csv")
  manifest <- read.csv(manifest_path, stringsAsFactors = FALSE)
  required_files <- c("duration_multicountry_nordcan_v96_prevalence.json",
    "duration_multicountry_nordcan_v96_cancer_dictionary.json",
    "duration_multicountry_nordcan_v96_app.js", "duration_multicountry_nordcan_v96_table.js")
  if (!all(c("file", "url", "retrieved_on", "md5") %in% names(manifest)) ||
      anyDuplicated(manifest$file) || !setequal(manifest$file, required_files))
    stop("The NORDCAN source manifest needs the four documented snapshots.", call. = FALSE)
  paths <- file.path(reference_dir, manifest$file)
  if (!all(file.exists(c(paths, csv_path))) ||
      any(unname(tools::md5sum(paths)) != manifest$md5))
    stop("Review the saved NORDCAN files against their recorded checksums.", call. = FALSE)
  dictionary <- jsonlite::fromJSON(file.path(reference_dir, required_files[2]))
  cancer <- dictionary[dictionary$cancer == 380, ]
  if (nrow(cancer) != 1L || cancer$ICD != "C90" || cancer$label != "Multiple myelomas")
    stop("Review NORDCAN cancer380 against the original cancer dictionary.", call. = FALSE)
  response <- jsonlite::fromJSON(file.path(reference_dir, required_files[1]))
  if (length(response$error) || nrow(response$dataset) != 1725L)
    stop("The official response needs 1,725 country-sex-year-duration rows.", call. = FALSE)
  raw <- response$dataset
  country_codes <- c(DNK = 208, FIN = 246, ISL = 352, NOR = 578, SWE = 752)
  country_names <- c(DNK = "Denmark", FIN = "Finland", ISL = "Iceland", NOR = "Norway", SWE = "Sweden")
  expected <- expand.grid(country = unname(country_codes), sex = 0:2,
    year = 2000:2022, type = c(0, 1, 3, 5, 10))
  raw_key <- function(x) paste(x$country, x$sex, x$year, x$type, sep = "|")
  if (anyDuplicated(raw_key(raw)) || !setequal(raw_key(raw), raw_key(expected)) ||
      any(raw$cancer != "380") || any(raw$cancer_label != "Multiple myelomas"))
    stop("Review the official country, sex, year and cumulative-duration grid.", call. = FALSE)
  # The API preserves decimals in some Finnish counts. Retaining them avoids
  # creating precision that differs from the downloaded release. Both-sex rows
  # are checked against the disjoint male and female rows at every date.
  both <- raw[raw$sex == 0, ]
  male <- raw[raw$sex == 1, ]
  female <- raw[raw$sex == 2, ]
  sex_key <- function(x) paste(x$country, x$year, x$type, sep = "|")
  male <- male[match(sex_key(both), sex_key(male)), ]
  female <- female[match(sex_key(both), sex_key(female)), ]
  if (any(abs(both$total - male$total - female$total) > 1e-7))
    stop("The official both-sex counts need to reconcile with male plus female.", call. = FALSE)
  # The API's both-sex population differs slightly from summed sex-specific
  # denominators in some country-years. Preserve each official denominator and
  # record the discrepancy. Replacing it would alter the published crude rates.
  population_audit <- data.frame(country = both$label, year = both$year,
    source_duration_years = both$type, both_population = both$total_pop,
    male_plus_female_population = male$total_pop + female$total_pop,
    difference = both$total_pop - male$total_pop - female$total_pop)
  data <- read.csv(csv_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  data <- validate_duration_prevalence(data)
  csv_key <- paste(unname(country_codes[data$iso3]), match(data$sex, c("Both", "Male", "Female")) - 1L,
    as.integer(substr(data$index_date, 1, 4)), data$duration_years, sep = "|")
  limited <- raw[raw$type > 0, ]
  if (nrow(data) != 1380L || anyDuplicated(csv_key) || !setequal(csv_key, raw_key(limited)))
    stop("The CSV needs the complete 1,380-row limited-duration panel.", call. = FALSE)
  aligned <- limited[match(csv_key, raw_key(limited)), ]
  source_url <- manifest$url[manifest$file == required_files[1]]
  if (any(data$prevalent_cases != aligned$total | data$population != aligned$total_pop) ||
      !"asr_european2013_per100000" %in% names(data) ||
      any(abs(data$asr_european2013_per100000 - aligned$asr_e2013) > 1e-10) ||
      any(data$country != unname(country_names[data$iso3]) | data$age_group != "All ages" |
        data$source_family != "NORDCAN" | data$source_version != "9.6" |
        data$case_definition != "ICD-10 C90" | data$coverage != "National" |
        data$population_basis != "Resident population" | data$source_url != source_url |
        substr(data$index_date, 5, 10) != "-12-31") ||
      any(!is.na(data$conf_low_cases) | !is.na(data$conf_high_cases)))
    stop("The readable CSV needs to preserve the official counts and documented definitions.", call. = FALSE)
  checks <- data.frame(check = c("Source file checksums", "Cancer dictionary", "Original API grid",
    "Limited-duration CSV reconciliation", "Sex-specific counts", "Cumulative duration nesting",
    "Official sex-specific population denominators"),
    status = c(rep("Passed", 6), "Documented"), value = c("Four official snapshots", "Cancer380: ICD-10 C90",
      "5 countries x 3 sexes x 23 years x 5 source duration categories",
      "1,380 counts, population denominators and European2013 standardised rates", "Both equals male plus female", "Validated within every country-sex-date",
      paste0("Both-sex minus summed sex-specific populations: maximum absolute difference ", max(abs(population_audit$difference)), " people. Original denominators retained")))
  list(data = data, checks = checks, population_audit = population_audit,
    input_paths = c(csv_path, manifest_path, paths))
}

# ## Save a complete, reviewable comparison package
# Each run receives its own folder. A source/code checksum table and session
# record identify the computation. LATEST.txt is updated once tables, figures
# and figures are saved. The figures describe five Nordic countries.
# Applying their trend to all Europe requires comparable data in other regions.
run_duration_prevalence_comparison <- function(project_dir = ".") {
  project_dir <- normalizePath(project_dir, mustWork = TRUE)
  source(file.path(project_dir, "R", "duration_prevalence_comparison.R"), local = environment())
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Install the project's ggplot2 dependency.", call. = FALSE)
  checker <- validate_nordcan_duration_reference
  environment(checker) <- environment()
  checked <- checker(file.path(project_dir, "data_reference"))
  windows <- duration_prevalence_windows(checked$data)
  endpoints <- compare_duration_dates(windows, "2000-12-31", "2022-12-31")
  longer <- windows[windows$duration_start_years == 5 & windows$duration_end_years == 10, ]
  both <- longer[longer$sex == "Both", ]
  both$year <- as.integer(substr(both$index_date, 1, 4))
  changes <- endpoints[endpoints$sex == "Both" & endpoints$duration_start_years == 5 &
    endpoints$duration_end_years == 10, ]
  run <- paste0(format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"), "-", Sys.getpid())
  root <- file.path(project_dir, "outputs", "duration_prevalence")
  output <- file.path(root, run)
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  save_table <- function(x, name) write.csv(x, file.path(output, name), row.names = FALSE, na = "")
  save_table(checked$data, "source_duration_counts.csv")
  save_table(windows, "annual_disjoint_duration_windows.csv")
  save_table(endpoints, "matched_2000_2022_changes.csv")
  save_table(changes, "five_to_ten_year_both_sex_changes.csv")
  save_table(checked$checks, "validation_checks.csv")
  save_table(checked$population_audit, "source_population_reconciliation.csv")
  code_paths <- file.path(project_dir, c("R/duration_prevalence_comparison.R", "scripts/14_duration_prevalence_comparison.R"))
  all_paths <- c(checked$input_paths, code_paths)
  save_table(data.frame(file = substring(all_paths, nchar(project_dir) + 2L),
    md5 = unname(tools::md5sum(all_paths))), "input_and_code_checksums.csv")
  writeLines(capture.output(sessionInfo()), file.path(output, "session_info.txt"))

  # ### Show country counts and their share of ten-year prevalence
  # The first figure follows the number of people in the five-to-ten-year window.
  # The second describes their proportion among people diagnosed within ten
  # years. Facets make each country's scale visible. The underlying tables keep
  # counts, population denominators and crude rates together for interpretation.
  base <- ggplot2::ggplot(both, ggplot2::aes(x = year)) +
    ggplot2::facet_wrap(~country, scales = "free_y", ncol = 3) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::scale_x_continuous(breaks = c(2000, 2010, 2022)) +
    ggplot2::labs(x = "Index year (31 December)",
      caption = "NORDCAN 9.6. National, all ages, both sexes, ICD-10 C90. Descriptive source estimates.")
  counts_plot <- base + ggplot2::geom_line(ggplot2::aes(y = prevalent_cases), linewidth = 0.7, colour = "#2166AC") +
    ggplot2::labs(title = "People alive five to ten years after diagnosis", y = "Prevalent cases")
  share_plot <- base + ggplot2::geom_line(ggplot2::aes(y = share_of_denominator_percent), linewidth = 0.7, colour = "#2166AC") +
    ggplot2::labs(title = "Five-to-ten-year survivors among ten-year prevalent cases", y = "Share of ten-year prevalence (%)")
  asr_plot <- base + ggplot2::geom_line(ggplot2::aes(y = asr_european2013_per100000), linewidth = 0.7, colour = "#2166AC") +
    ggplot2::labs(title = "European2013 age-standardised prevalence in the five-to-ten-year diagnosis window", y = "Rate per 100,000 (European2013)")
  for (name in c("counts", "share", "age_standardised_rate")) {
    plot <- switch(name, counts = counts_plot, share = share_plot, age_standardised_rate = asr_plot)
    for (extension in c("png", "pdf")) ggplot2::ggsave(file.path(output,
      paste0("five_to_ten_year_", name, ".", extension)), plot = plot, width = 11, height = 6.5,
      dpi = 300, bg = "white")
  }

  writeLines(c(paste0("Completed: ", format(Sys.time(), tz = "UTC", usetz = TRUE)),
    "Panel: 5 countries, 3 sexes, 23 years and 4 cumulative durations"), file.path(output, "COMPLETED.txt"))
  writeLines(run, file.path(root, "LATEST.txt"))
  message("Completed duration prevalence comparison: ", output)
  invisible(list(output_dir = output, source = checked$data, windows = windows, endpoints = endpoints))
}

if (sys.nframe() == 0L) run_duration_prevalence_comparison()

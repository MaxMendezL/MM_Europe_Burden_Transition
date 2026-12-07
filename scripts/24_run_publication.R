#!/usr/bin/env Rscript
# Run the publication inputs and statistical analyses in a fresh directory.
# Examples, from the repository root:
# Rscript --vanilla scripts/24_run_publication.R --mode check
# Rscript --vanilla scripts/24_run_publication.R --mode inputs
# Rscript --vanilla scripts/24_run_publication.R --mode analysis
# Numerical reference comparisons and publication rendering are separate stages.

.runner_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

.runner_options <- function(args) {
  out <- list(mode = "check", config = "config/publication_inputs.R", help = FALSE)
  seen <- character()
  i <- 1L
  while (i <= length(args)) {
    option <- args[i]
    if (option %in% c("--help", "-h")) {
      out$help <- TRUE
      return(out)
    }
    if (!option %in% c("--mode", "--config") || option %in% seen)
      stop("Unknown or repeated option: ", option, call. = FALSE)
    if (i == length(args) || startsWith(args[i + 1L], "--"))
      stop(option, " requires a value.", call. = FALSE)
    out[[substring(option, 3L)]] <- args[i + 1L]
    seen <- c(seen, option)
    i <- i + 2L
  }
  if (!out$mode %in% c("check", "inputs", "analysis"))
    stop("Choose --mode check, inputs or analysis.", call. = FALSE)
  out
}

.runner_inventory <- function(paths) {
  paths <- unique(as.character(paths))
  if (!length(paths) || anyNA(paths) || any(!file.exists(paths) | dir.exists(paths)))
    stop("A required code or input file is missing.", call. = FALSE)
  paths <- normalizePath(paths, winslash = "/", mustWork = TRUE)
  info <- file.info(paths)
  checksum <- unname(tools::md5sum(paths))
  if (anyNA(checksum) || anyNA(info$size))
    stop("Could not fingerprint every required file.", call. = FALSE)
  data.frame(path = paths, bytes = unname(info$size), md5 = checksum,
             stringsAsFactors = FALSE, row.names = NULL)
}

.runner_assert_unchanged <- function(before, label) {
  after <- .runner_inventory(before$path)
  if (!identical(before$path, after$path) || !identical(before$md5, after$md5))
    stop(label, " changed during this run. Review the changes and start a fresh run.", call. = FALSE)
  invisible(TRUE)
}

.runner_git <- function(root) {
  executable <- unname(Sys.which("git"))
  unavailable <- list(available = FALSE, commit = NA_character_, branch = NA_character_,
                      dirty = NA, status = character(), error = "Git executable unavailable")
  if (!nzchar(executable)) return(unavailable)
  query <- function(args) {
    value <- tryCatch(
      suppressWarnings(system2(executable, c("-C", shQuote(root), args),
                               stdout = TRUE, stderr = TRUE)),
      error = function(e) structure(conditionMessage(e), status = 1L))
    code <- attr(value, "status")
    list(ok = is.null(code) || identical(as.integer(code), 0L), output = as.character(value))
  }
  commit <- query(c("rev-parse", "HEAD"))
  branch <- query(c("branch", "--show-current"))
  status <- query(c("status", "--porcelain=v1", "--untracked-files=normal"))
  list(
    available = commit$ok && status$ok,
    commit = if (commit$ok && length(commit$output) == 1L) commit$output else NA_character_,
    branch = if (branch$ok && length(branch$output) == 1L) branch$output else NA_character_,
    dirty = if (status$ok) length(status$output) > 0L else NA,
    status = if (status$ok) status$output else character(),
    error = paste(c(if (!commit$ok) commit$output, if (!branch$ok) branch$output,
                    if (!status$ok) status$output), collapse = "\n")
  )
}

# Resolve an existing ancestor before creating a possibly new run root.
.runner_resolve_new_path <- function(path) {
  ancestor <- path
  suffix <- character()
  while (!file.exists(ancestor)) {
    leaf <- basename(ancestor)
    parent <- dirname(ancestor)
    if (identical(parent, ancestor) || leaf %in% c("", ".", ".."))
      stop("Cannot resolve the requested run root.", call. = FALSE)
    suffix <- c(leaf, suffix)
    ancestor <- parent
  }
  if (!dir.exists(ancestor)) stop("A run-directory parent is a file.", call. = FALSE)
  ancestor <- normalizePath(ancestor, winslash = "/", mustWork = TRUE)
  if (length(suffix)) do.call(file.path, as.list(c(ancestor, suffix))) else ancestor
}

.runner_reserve_run <- function(config, mode, modules) {
  outputs <- file.path(config$root, "outputs")
  if (!dir.exists(outputs) && !dir.create(outputs, showWarnings = FALSE))
    stop("Could not create the outputs directory.", call. = FALSE)
  outputs <- normalizePath(outputs, winslash = "/", mustWork = TRUE)
  run_root <- .runner_resolve_new_path(modules$.input_path(config$run_root, config$root))
  if (!startsWith(run_root, paste0(outputs, "/")))
    stop("The run root must be a subdirectory of the repository's outputs directory.", call. = FALSE)
  if (!dir.exists(run_root) && !dir.create(run_root, recursive = TRUE, showWarnings = FALSE))
    stop("Could not create the publication run root.", call. = FALSE)
  run_root <- normalizePath(run_root, winslash = "/", mustWork = TRUE)
  prefix <- paste0(format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-", mode, "-")
  run_dir <- tempfile(pattern = prefix, tmpdir = run_root)
  if (!dir.create(run_dir, showWarnings = FALSE))
    stop("Could not reserve a fresh publication run directory.", call. = FALSE)
  normalizePath(run_dir, winslash = "/", mustWork = TRUE)
}

.runner_packages <- function() {
  names <- c("dplyr", "tidyr", "sandwich", "clubSandwich")
  versions <- vapply(names, function(name) {
    tryCatch(as.character(utils::packageVersion(name)), error = function(e) NA_character_)
  }, character(1))
  data.frame(package = names, version = unname(versions), stringsAsFactors = FALSE)
}

.runner_write_record <- function(record, run_dir) {
  saveRDS(record, file.path(run_dir, "run_manifest.rds"))
  fields <- c("run_id", "mode", "status", "stage", "started_utc", "finished_utc",
              "numerical_comparison", "publication_rendering", "error")
  values <- vapply(fields, function(name) as.character(record[[name]]), character(1))
  values <- c(values, git_commit = record$git_start$commit,
              git_dirty_at_start = as.character(record$git_start$dirty))
  utils::write.csv(data.frame(field = names(values), value = unname(values)),
                   file.path(run_dir, "run_status.csv"), row.names = FALSE, na = "")
  utils::write.csv(record$code_files, file.path(run_dir, "code_files.csv"), row.names = FALSE)
  utils::write.csv(record$source_files, file.path(run_dir, "source_files.csv"), row.names = FALSE)
  utils::write.csv(record$package_versions, file.path(run_dir, "r_package_versions.csv"),
                   row.names = FALSE, na = "")
  writeLines(utils::capture.output(utils::sessionInfo()), file.path(run_dir, "session_info.txt"))
  invisible(NULL)
}

run_publication <- function(args = commandArgs(trailingOnly = TRUE), script_path = NULL) {
  options <- .runner_options(args)
  if (options$help) {
    cat("Usage: Rscript --vanilla scripts/24_run_publication.R ",
        "[--mode check|inputs|analysis] [--config path]\n",
        "Default mode: check. Each mode records a fresh run.\n",
        "check: file/configuration preflight. inputs: validated input assembly.\n",
        "analysis: input assembly and complete R analysis, including clustered models.\n",
        "Numerical reference comparisons and publication rendering are separate stages.\n", sep = "")
    return(0L)
  }
  if (is.null(script_path)) {
    argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(argument) != 1L)
      stop("Run this entry point with Rscript, or supply script_path when calling it from R.", call. = FALSE)
    script_path <- sub("^--file=", "", argument)
  }
  script_path <- normalizePath(script_path, winslash = "/", mustWork = TRUE)
  root <- dirname(dirname(script_path))
  configuration <- options$config
  if (!grepl("^(/|[A-Za-z]:)", configuration)) configuration <- file.path(root, configuration)

  module_names <- c("quality_checks.R", "raw_source_reconciliation.R",
    "duration_prevalence_comparison.R", "expenditure_groups.R", "additional_analyses.R",
    "model_inference.R", "publication_input_builder.R", "publication_analysis.R")
  module_paths <- file.path(root, "R", module_names)
  code <- .runner_inventory(c(script_path, module_paths, configuration))
  modules <- new.env(parent = globalenv())
  for (path in module_paths) sys.source(path, envir = modules)
  config <- modules$read_input_configuration(configuration, root = root)
  if (!"source_coverage" %in% names(config$files))
    stop("The publication workflow requires the retained source_coverage input.", call. = FALSE)
  metadata_path <- modules$.input_path(config$source_metadata, root)
  code <- rbind(code, .runner_inventory(metadata_path))
  .runner_assert_unchanged(code, "Code or configuration")
  inventory <- modules$preflight_publication_inputs(config)
  sources <- .runner_inventory(inventory$path)
  git_start <- .runner_git(root)
  run_dir <- .runner_reserve_run(config, options$mode, modules)
  config$output_dir <- file.path(run_dir, "inputs")
  config$log_dir <- file.path(run_dir, "input_audit")

  record <- list(
    schema_version = 1L, run_id = basename(run_dir), mode = options$mode,
    status = "running", stage = "preflight", started_utc = .runner_utc(),
    finished_utc = NA_character_, numerical_comparison = "not_run",
    publication_rendering = "not_run", error = "", configuration = config,
    git_start = git_start, code_files = code, source_files = sources,
    R = R.version.string, platform = R.version$platform,
    package_versions = .runner_packages())

  exit_code <- tryCatch({
    .runner_write_record(record, run_dir)
    cat("Run directory: ", run_dir, "\n", sep = "")
    print(inventory[c("role", "present")], row.names = FALSE)
    built <- NULL
    if (options$mode == "analysis") {
      record$stage <- "analysis_dependencies"
      .runner_write_record(record, run_dir)
      modules$publication_require_packages(run_clustered = TRUE)
    }
    if (options$mode != "check") {
      if (config$mode == "gbd_raw" && !requireNamespace("dplyr", quietly = TRUE))
        stop("Raw GBD reconciliation requires dplyr.", call. = FALSE)
      record$stage <- "build_inputs"
      .runner_write_record(record, run_dir)
      cat("[inputs] Validating and assembling publication inputs.\n")
      built <- modules$build_publication_inputs(config)
      required <- c("master", "country_definitions", "comparators", "nordic_duration",
                    "external_comparisons", "source_coverage")
      if (anyDuplicated(built$product) || !setequal(built$product, required))
        stop("Input assembly did not return the six required publication products.", call. = FALSE)
      actual <- .runner_inventory(built$path)
      if (!identical(actual$md5, as.character(built$md5)) ||
          any(dirname(actual$path) != normalizePath(config$output_dir, winslash = "/", mustWork = TRUE)))
        stop("Built inputs do not match their recorded files in this run.", call. = FALSE)
      record$built_inputs <- built
      print(built[c("product", "rows")], row.names = FALSE)
    }
    if (options$mode == "analysis") {
      record$stage <- "analyse"
      .runner_write_record(record, run_dir)
      analysis_dir <- file.path(run_dir, "analysis")
      if (file.exists(analysis_dir)) stop("The analysis destination already exists.", call. = FALSE)
      read_product <- function(name) {
        path <- built$path[match(name, built$product)]
        utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                        na.strings = c("", "NA"), fileEncoding = "UTF-8")
      }
      cat("[analysis] Running complete R analyses, including country-clustered models.\n")
      modules$analyse_publication(
        master = read_product("master"), dictionary = read_product("country_definitions"),
        comparators = read_product("comparators"), nordic = read_product("nordic_duration"),
        external = read_product("external_comparisons"),
        source_coverage = read_product("source_coverage"),
        output_dir = analysis_dir, run_clustered = TRUE)
      output_manifest <- utils::read.csv(file.path(analysis_dir, "analysis_output_manifest.csv"),
                                         stringsAsFactors = FALSE, check.names = FALSE)
      if (!nrow(output_manifest) || !all(c("file", "md5", "analysis_scope") %in% names(output_manifest)) ||
          anyNA(output_manifest$file) || anyDuplicated(output_manifest$file) ||
          any(output_manifest$file != basename(output_manifest$file)) ||
          anyNA(output_manifest$analysis_scope) ||
          any(output_manifest$analysis_scope != "Complete publication analysis"))
        stop("The analysis output manifest is incomplete or has an unexpected scope.", call. = FALSE)
      produced <- .runner_inventory(file.path(analysis_dir, output_manifest$file))
      if (!identical(produced$md5, as.character(output_manifest$md5)))
        stop("Analysis outputs do not match their completion manifest.", call. = FALSE)
      record$analysis_outputs <- output_manifest
      cat("Analysis result files: ", nrow(output_manifest), "\n", sep = "")
    }

    record$stage <- "final_integrity_check"
    .runner_assert_unchanged(code, "Code or configuration")
    .runner_assert_unchanged(sources, "Selected source inputs")
    if (!is.null(built) &&
        !identical(.runner_inventory(built$path)$md5, as.character(built$md5)))
      stop("Normalized input files changed during the run.", call. = FALSE)
    record$git_end <- .runner_git(root)
    record$package_versions <- .runner_packages()
    record$status <- switch(options$mode, check = "preflight_completed",
                             inputs = "inputs_completed", analysis = "analysis_completed")
    record$stage <- "complete"
    record$finished_utc <- .runner_utc()
    .runner_write_record(record, run_dir)
    cat("Run status: ", record$status, "\n", sep = "")
    cat("Record: ", file.path(run_dir, "run_status.csv"), "\n", sep = "")
    0L
  }, error = function(error) {
    record$status <- "failed"
    record$error <- conditionMessage(error)
    record$finished_utc <- .runner_utc()
    record$package_versions <- .runner_packages()
    saved <- tryCatch({ .runner_write_record(record, run_dir); TRUE }, error = function(e) FALSE)
    message("Publication run failed at ", record$stage, ": ", record$error)
    if (!saved) message("The failure record could not be fully written.")
    message("Run directory: ", run_dir)
    1L
  })
  invisible(exit_code)
}

if (sys.nframe() == 0L) {
  status <- tryCatch(run_publication(), error = function(error) {
    message("Publication runner could not start: ", conditionMessage(error))
    1L
  })
  quit(save = "no", status = status)
}

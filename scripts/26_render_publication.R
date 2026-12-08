#!/usr/bin/env Rscript
# Generate the final numbered figures and editable tables entirely in R.
# Run from the repository root:
# Rscript --vanilla scripts/26_render_publication.R --run-dir outputs/publication_runs/RUN_FOLDER

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) || any(args %in% c("--help", "-h"))) {
    cat("Usage: Rscript --vanilla scripts/26_render_publication.R --run-dir RUN_FOLDER [--output-dir NEW_FOLDER]\n")
    return(invisible(NULL))
  }
  options <- list()
  i <- 1L
  while (i <= length(args)) {
    name <- args[i]
    if (!(name %in% c("--run-dir", "--output-dir")) || i == length(args)) {
      stop("Expected --run-dir RUN_FOLDER and optional --output-dir NEW_FOLDER.", call. = FALSE)
    }
    if (!is.null(options[[name]])) stop("Repeated option: ", name, call. = FALSE)
    options[[name]] <- args[i + 1L]
    i <- i + 2L
  }
  if (is.null(options[["--run-dir"]])) stop("Supply --run-dir explicitly.", call. = FALSE)
  packages <- c("ggplot2", "patchwork", "ggrepel", "svglite", "flextable", "officer")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing R rendering packages: ", paste(missing, collapse = ", "),
      ". Install these with install.packages() before rendering.", call. = FALSE)
  }
  if (utils::packageVersion("ggplot2") < "3.4.0" || utils::packageVersion("patchwork") < "1.1.2") {
    stop("Rendering requires ggplot2 >= 3.4.0 and patchwork >= 1.1.2.", call. = FALSE)
  }
  invocation <- commandArgs(trailingOnly = FALSE)
  script <- sub("^--file=", "", invocation[grepl("^--file=", invocation)])
  if (length(script) != 1L) stop("Run this entry point using Rscript.", call. = FALSE)
  root <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
  run_dir <- normalizePath(options[["--run-dir"]], mustWork = TRUE)
  input_dir <- file.path(run_dir, "analysis")
  manifest_path <- file.path(input_dir, "analysis_output_manifest.csv")
  if (!file.exists(manifest_path)) stop("The run has no completed analysis output manifest.", call. = FALSE)
  manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
  if (!all(c("file", "md5", "analysis_scope") %in% names(manifest)) ||
      nrow(manifest) != 46L || anyDuplicated(manifest$file) ||
      anyNA(manifest$file) || anyNA(manifest$md5) || anyNA(manifest$analysis_scope) ||
      any(basename(manifest$file) != manifest$file) ||
      any(manifest$analysis_scope != "Complete publication analysis")) {
    stop("Expected a manifest for the complete 46-file publication analysis.", call. = FALSE)
  }
  hashes <- unname(tools::md5sum(file.path(input_dir, manifest$file)))
  if (anyNA(hashes) || !identical(hashes, manifest$md5)) {
    stop("Analysis files are missing or differ from their recorded checksums. Verify the run first.", call. = FALSE)
  }
  render_env <- new.env(parent = globalenv())
  sys.source(file.path(root, "R", "publication_figures.R"), envir = render_env, keep.source = FALSE)
  sys.source(file.path(root, "R", "publication_tables.R"), envir = render_env, keep.source = FALSE)
  output_dir <- options[["--output-dir"]]
  if (is.null(output_dir)) {
    output_dir <- tempfile(pattern = paste0("publication_R-", format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-"),
                           tmpdir = run_dir)
  }
  if (file.exists(output_dir) || dir.exists(output_dir)) stop("Output folder already exists; choose a new folder.", call. = FALSE)
  if (!dir.create(output_dir, recursive = TRUE)) stop("Could not create publication output folder.", call. = FALSE)
  output_dir <- normalizePath(output_dir, mustWork = TRUE)
  message("Publication folder: ", output_dir)
  render_env$pub_render_all(input_dir, output_dir)
  message("Review the figures, table pagination and legends before publishing this output folder.")
  invisible(output_dir)
}

tryCatch(main(), error = function(error) {
  message("Rendering stopped: ", conditionMessage(error))
  quit(save = "no", status = 1L)
})

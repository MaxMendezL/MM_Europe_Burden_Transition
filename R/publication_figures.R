# Shared presentation helpers. Statistical results are read from one completed
# analysis run. These helpers do not source or rerun the historical analyses.

PUB_REGIONS <- c("Eastern Europe", "Northern Europe", "Southern Europe", "Western Europe")
PUB_REGION_COLOURS <- c("Europe" = "#222222", "Eastern Europe" = "#9C3D10",
                        "Northern Europe" = "#2983B4", "Southern Europe" = "#E99A2D",
                        "Western Europe" = "#36836A")
PUB_REGION_SHAPES <- c("Europe" = 16, "Eastern Europe" = 16,
                       "Northern Europe" = 15, "Southern Europe" = 17,
                       "Western Europe" = 18)

pub_read <- function(ctx, name, required = character()) {
  if (length(name) != 1L || basename(name) != name || !grepl("[.]csv$", name)) {
    stop("Expected one analysis CSV basename.", call. = FALSE)
  }
  path <- file.path(ctx$input_dir, name)
  if (!file.exists(path)) stop("Missing analysed input: ", name, call. = FALSE)
  data <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                          na.strings = c("", "NA"), fileEncoding = "UTF-8")
  if (anyDuplicated(names(data))) stop("Duplicate columns in ", name, call. = FALSE)
  absent <- setdiff(required, names(data))
  if (length(absent)) {
    stop(name, ": missing columns ", paste(absent, collapse = ", "), call. = FALSE)
  }
  if (!nrow(data)) stop("Empty analysed input: ", name, call. = FALSE)
  numeric_columns <- vapply(data, is.numeric, logical(1))
  if (any(vapply(data[numeric_columns], function(x) any(is.infinite(x)), logical(1)))) {
    stop("Infinite numerical values in ", name, call. = FALSE)
  }
  ctx$used[[name]] <- unname(tools::md5sum(path))
  data
}

pub_need_n <- function(data, n, label, key = NULL) {
  if (!is.null(key) && !all(key %in% names(data))) {
    stop(label, ": missing key columns.", call. = FALSE)
  }
  observed <- if (is.null(key)) nrow(data) else nrow(unique(data[, key, drop = FALSE]))
  if (observed != n) {
    stop(label, ": expected ", n, ", found ", observed, ".", call. = FALSE)
  }
  invisible(data)
}

pub_need_annual <- function(data, groups, label = "Annual series") {
  if (!all(c(groups, "year") %in% names(data))) {
    stop(label, ": missing annual-series columns.", call. = FALSE)
  }
  if (anyNA(data[, c(groups, "year"), drop = FALSE]) ||
      !is.numeric(data$year) || any(!is.finite(data$year)) ||
      any(data$year != floor(data$year))) {
    stop(label, ": missing or invalid year/group values.", call. = FALSE)
  }
  parts <- if (length(groups)) {
    split(data, interaction(data[, groups, drop = FALSE], drop = TRUE, lex.order = TRUE))
  } else list(data)
  if (!length(parts) || any(!vapply(parts, function(x) {
    nrow(x) == 23L && identical(sort(as.integer(x$year)), 2000:2022)
  }, logical(1)))) {
    stop(label, ": each series must contain one row for every year 2000-2022.", call. = FALSE)
  }
  invisible(data)
}

pub_num <- function(x, digits = 1L) {
  x <- as.numeric(x)
  out <- rep("", length(x))
  keep <- !is.na(x)
  if (any(!is.finite(x[keep]))) stop("Cannot format an infinite value.", call. = FALSE)
  values <- x[keep]
  values[round(values, digits) == 0] <- 0
  out[keep] <- chartr(".", "\u00b7", formatC(values, format = "f", digits = digits))
  out
}

pub_ci <- function(value, low, high, digits = 1L) {
  out <- paste0(pub_num(value, digits), " (", pub_num(low, digits),
                " to ", pub_num(high, digits), ")")
  out[is.na(value) | is.na(low) | is.na(high)] <- ""
  out
}

pub_yesno <- function(x) {
  value <- tolower(as.character(x))
  ifelse(is.na(x), "Unavailable", ifelse(value %in% c("true", "1", "1.0", "yes"), "Yes", "No"))
}

pub_theme <- function(size = 10) {
  ggplot2::theme_minimal(base_size = size, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(linewidth = 0.25, colour = "grey89"),
      axis.line = ggplot2::element_line(linewidth = 0.25, colour = "grey35"),
      axis.title = ggplot2::element_text(colour = "grey15", size = size),
      axis.text = ggplot2::element_text(colour = "grey20", size = size - 1),
      plot.title = ggplot2::element_text(face = "bold", size = size + 0.5, hjust = 0),
      plot.subtitle = ggplot2::element_text(size = size - 1, hjust = 0),
      strip.text = ggplot2::element_text(face = "bold", size = size),
      legend.position = "bottom", legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = size - 1),
      plot.margin = ggplot2::margin(7, 8, 7, 8),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}

pub_year_scale <- function() {
  ggplot2::scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2022),
                             limits = c(2000, 2022), expand = ggplot2::expansion(mult = c(0.01, 0.02)))
}

pub_region_colour <- function(include_europe = FALSE) {
  levels <- if (include_europe) c("Europe", PUB_REGIONS) else PUB_REGIONS
  ggplot2::scale_colour_manual(values = PUB_REGION_COLOURS, breaks = levels, name = NULL)
}

pub_region_shape <- function(include_europe = FALSE) {
  levels <- if (include_europe) c("Europe", PUB_REGIONS) else PUB_REGIONS
  ggplot2::scale_shape_manual(values = PUB_REGION_SHAPES, breaks = levels, name = NULL)
}

pub_result <- function(plot, width, height) list(plot = plot, width = width, height = height)


# Main publication figures. All statistical operands are read from one completed
# R analysis run. These functions format results; they do not refit the study.

pub_main_finite <- function(data, columns, label) {
  for (column in columns) {
    if (!is.numeric(data[[column]]) || any(!is.finite(data[[column]]))) {
      stop(label, ": invalid numerical values in ", column, call. = FALSE)
    }
  }
  invisible(data)
}

pub_main_close <- function(actual, expected, label, tolerance = 1e-8) {
  if (length(actual) != length(expected) || any(!is.finite(actual)) ||
      any(!is.finite(expected)) ||
      any(abs(actual - expected) > tolerance + tolerance * abs(expected))) {
    stop(label, " does not match the supplied analysis results.", call. = FALSE)
  }
  invisible(TRUE)
}

pub_main_axis <- function(x) {
  gsub(".", "\u00b7", format(x, trim = TRUE, scientific = FALSE), fixed = TRUE)
}

pub_figure_1 <- function(ctx) {
  d <- pub_read(ctx, "table_s4_country_component_changes_2000_2022.csv",
                c("iso3", "country", "region", "yll_percent_change", "yld_percent_change"))
  pub_need_n(d, 39L, "Figure 1 countries", "iso3")
  if (nrow(d) != 39L || anyDuplicated(d$iso3) ||
      any(!d$region %in% PUB_REGIONS)) {
    stop("Figure 1 requires one valid row per country.", call. = FALSE)
  }
  pub_main_finite(d, c("yll_percent_change", "yld_percent_change"), "Figure 1")
  counts <- c(sum(d$yll_percent_change < 0 & d$yld_percent_change > 0),
              sum(d$yll_percent_change > 0 & d$yld_percent_change > 0),
              sum(d$yll_percent_change < 0 & d$yld_percent_change < 0))
  if (!identical(as.integer(counts), c(20L, 16L, 3L))) {
    stop("Figure 1 country patterns differ from the manuscript's 20/16/3 counts.",
         call. = FALSE)
  }
  d$region <- factor(d$region, levels = PUB_REGIONS)
  outside <- d[d$iso3 %in% c("BLR", "CYP", "UKR"), , drop = FALSE]
  inset_labels <- d[d$iso3 %in% c("HUN", "SWE", "NOR", "LUX"), , drop = FALSE]
  if (nrow(outside) != 3L || nrow(inset_labels) != 4L) {
    stop("Figure 1 named country labels are incomplete.", call. = FALSE)
  }

  p <- ggplot2::ggplot(d, ggplot2::aes(x = yll_percent_change,
                                      y = yld_percent_change,
                                      colour = region, shape = region)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#777777",
                       linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#777777",
                       linewidth = 0.3) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dotdash",
                        colour = "#777777", linewidth = 0.35) +
    ggplot2::annotate("rect", xmin = -34, xmax = 1, ymin = -14, ymax = 45,
                      colour = "#666666", fill = NA, linewidth = 0.3) +
    ggplot2::geom_point(size = 2.5) +
    ggrepel::geom_text_repel(data = outside, ggplot2::aes(label = country),
                            size = 3, seed = 1, min.segment.length = 0,
                            box.padding = 0.45, max.overlaps = Inf,
                            show.legend = FALSE) +
    ggplot2::annotate("text", x = -44, y = 280, hjust = 0, vjust = 1,
                      label = "YLL decreased\nYLD increased\n20 countries", size = 3) +
    ggplot2::annotate("text", x = 131, y = 270, hjust = 0, vjust = 1,
                      label = "Both increased\n16 countries", size = 3) +
    ggplot2::annotate("rect", xmin = -46, xmax = -8, ymin = -63, ymax = -37,
                      fill = "white", colour = NA) +
    ggplot2::annotate("text", x = -44, y = -40, hjust = 0, vjust = 1,
                      label = "Both decreased\n3 countries", size = 3) +
    ggplot2::annotate("text", x = 86, y = 102, angle = 24,
                      label = "Equal proportional change", colour = "#555555", size = 2.7) +
    pub_region_colour() + pub_region_shape() +
    ggplot2::scale_x_continuous(breaks = c(-50, 0, 50, 100, 150), labels = pub_main_axis) +
    ggplot2::scale_y_continuous(breaks = c(-50, 0, 100, 200, 300), labels = pub_main_axis) +
    ggplot2::coord_cartesian(xlim = c(-50, 185), ylim = c(-65, 365), expand = FALSE) +
    ggplot2::labs(x = "Change in age-standardised YLL rate, 2000-2022 (%)",
                  y = "Change in age-standardised YLD rate, 2000-2022 (%)",
                  colour = NULL, shape = NULL) + pub_theme(10) +
    ggplot2::theme(legend.position = "top", legend.text = ggplot2::element_text(size = 8))

  inset <- ggplot2::ggplot(d, ggplot2::aes(x = yll_percent_change,
                                         y = yld_percent_change,
                                         colour = region, shape = region)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#777777",
                       linewidth = 0.25) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#777777",
                       linewidth = 0.25) +
    ggplot2::geom_point(size = 1.8) +
    ggrepel::geom_text_repel(data = inset_labels, ggplot2::aes(label = country),
                            size = 2.4, seed = 2, box.padding = 0.15,
                            min.segment.length = 0, max.overlaps = Inf,
                            show.legend = FALSE) +
    pub_region_colour() + pub_region_shape() +
    ggplot2::scale_x_continuous(breaks = c(-30, -20, -10, 0)) +
    ggplot2::scale_y_continuous(breaks = c(0, 20, 40)) +
    ggplot2::coord_cartesian(xlim = c(-34, 1), ylim = c(-14, 45), expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) + pub_theme(8) +
    ggplot2::theme(legend.position = "none", plot.background =
                     ggplot2::element_rect(fill = "white", colour = "#666666", linewidth = 0.25),
                   panel.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.margin = ggplot2::margin(3, 5, 3, 3))
  p <- p + patchwork::inset_element(inset, left = 0.32, bottom = 0.56,
                                    right = 0.73, top = 0.96, align_to = "panel")
  pub_result(p, 8.1, 6.2)
}

pub_figure_2 <- function(ctx) {
  d <- pub_read(ctx, "annual_burden_summary.csv",
                c("year", "region", "sex", "yll_rate", "yld_rate", "yll_yld_ratio", "n_countries"))
  d <- d[d$sex == "Both", , drop = FALSE]
  regions <- c("Europe", PUB_REGIONS)
  if (!setequal(d$region, regions)) {
    stop("Figure 2 requires Europe and all four regional series.", call. = FALSE)
  }
  pub_need_annual(d, "region", "Figure 2")
  expected <- c("Europe" = 39L, "Eastern Europe" = 9L, "Northern Europe" = 10L,
                "Southern Europe" = 13L, "Western Europe" = 7L)
  if (any(is.na(d$n_countries)) || any(d$n_countries != expected[d$region])) {
    stop("Figure 2 annual country counts differ from the manuscript.", call. = FALSE)
  }
  pub_main_finite(d, c("yll_rate", "yld_rate", "yll_yld_ratio"), "Figure 2")
  d$region <- factor(d$region, levels = regions)
  line_colours <- c("Europe" = "#111111", "Eastern Europe" = "#8A2F1C",
                    "Northern Europe" = "#2B7FB7", "Southern Europe" = "#F18D27",
                    "Western Europe" = "#3B7B57")
  line_types <- c("Europe" = "solid", "Eastern Europe" = "solid",
                  "Northern Europe" = "longdash", "Southern Europe" = "dotted",
                  "Western Europe" = "dotdash")
  metrics <- c("yll_rate", "yld_rate", "yll_yld_ratio")
  titles <- c("A. Age-standardised YLL rate", "B. Age-standardised YLD rate",
              "C. Mean country YLL:YLD ratio")
  plots <- lapply(seq_along(metrics), function(i) {
    q <- d
    q$value <- q[[metrics[i]]]
    ggplot2::ggplot(q, ggplot2::aes(x = year, y = value, colour = region,
                                    linetype = region, group = region)) +
      ggplot2::geom_line(linewidth = 0.55) +
      ggplot2::scale_colour_manual(values = line_colours, breaks = regions, name = NULL) +
      ggplot2::scale_linetype_manual(values = line_types, breaks = regions, name = NULL) +
      pub_year_scale() +
      ggplot2::scale_y_continuous(limits = c(0, NA), labels = pub_main_axis,
                                 expand = ggplot2::expansion(mult = c(0, 0.07))) +
      ggplot2::labs(title = titles[i], x = if (i == 3L) "Year" else NULL,
                    y = if (i == 3L) "YLL:YLD ratio" else "Rate per 100 000") +
      ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2),
                      linetype = ggplot2::guide_legend(nrow = 2)) + pub_theme(9)
  })

  comp <- pub_read(ctx, "table_s5_comparator_disease_burden_summary_2000_2022.csv",
                   c("cause", "n_countries_2000", "n_countries_2022",
                     "yll_percent_change", "yld_percent_change",
                     "yld_share_dalys_2000", "yld_share_dalys_2022"))
  causes <- c("Pancreatic cancer", "Multiple myeloma", "Chronic myeloid leukaemia")
  if (nrow(comp) != 3L || anyDuplicated(comp$cause) || !setequal(comp$cause, causes) ||
      any(comp$n_countries_2000 != 38L) || any(comp$n_countries_2022 != 38L)) {
    stop("Figure 2D requires the common 38-country panel for all three diseases.", call. = FALSE)
  }
  comp <- comp[match(causes, comp$cause), , drop = FALSE]
  pub_main_finite(comp, c("yll_percent_change", "yld_percent_change",
                         "yld_share_dalys_2000", "yld_share_dalys_2022"), "Figure 2D")
  if (any(comp$yld_share_dalys_2000 < 0 | comp$yld_share_dalys_2000 > 1) ||
      any(comp$yld_share_dalys_2022 < 0 | comp$yld_share_dalys_2022 > 1)) {
    stop("Figure 2D shares must be proportions before display scaling.", call. = FALSE)
  }
  comp$centre <- c(1.5, 2.5, 3.5)
  comp$short <- c("PC", "MM", "CML")
  arrows <- do.call(rbind, lapply(seq_len(nrow(comp)), function(i) {
    data.frame(x = comp$centre[i] + c(-0.28, 0.12), component = c("YLL", "YLD"),
               change = c(comp$yll_percent_change[i], comp$yld_percent_change[i]))
  }))
  arrows$ystart <- ifelse(arrows$change > 0, 0.61, 0.75)
  arrows$yend <- ifelse(arrows$change > 0, 0.75, 0.61)
  arrows$change_label <- paste0(ifelse(arrows$change > 0, "+", ""), pub_num(arrows$change, 1))
  comparison <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = data.frame(x = c(2, 3)),
                          ggplot2::aes(x = x, xend = x), y = 0.04, yend = 1,
                          colour = "#AAAAAA", linewidth = 0.25) +
    ggplot2::annotate("segment", x = 1.06, xend = 3.94, y = 0.85, yend = 0.85,
                      colour = "#999999", linewidth = 0.25) +
    ggplot2::geom_text(data = comp, ggplot2::aes(x = centre, label = short), y = 0.96,
                       fontface = "bold", size = 3.2) +
    ggplot2::geom_segment(data = arrows,
                          ggplot2::aes(x = x, xend = x, y = ystart, yend = yend),
                          arrow = grid::arrow(length = grid::unit(0.055, "inches"), type = "closed"),
                          linewidth = 0.35) +
    ggplot2::geom_text(data = arrows, ggplot2::aes(x = x + 0.11, label = component),
                       y = 0.68, size = 2.7) +
    ggplot2::geom_text(data = arrows, ggplot2::aes(x = x + 0.07, label = change_label),
                       y = 0.48, size = 3) +
    ggplot2::geom_text(data = comp,
                       ggplot2::aes(x = centre - 0.25,
                                    label = paste0(pub_num(100 * yld_share_dalys_2000, 2), "%")),
                       y = 0.2, size = 2.8) +
    ggplot2::geom_text(data = comp,
                       ggplot2::aes(x = centre + 0.25,
                                    label = paste0(pub_num(100 * yld_share_dalys_2022, 2), "%")),
                       y = 0.2, size = 2.8) +
    ggplot2::geom_segment(data = comp, ggplot2::aes(x = centre - 0.08, xend = centre + 0.08),
                          y = 0.2, yend = 0.2, linewidth = 0.35,
                          arrow = grid::arrow(length = grid::unit(0.055, "inches"), type = "closed")) +
    ggplot2::annotate("text", x = 0.49, y = 0.61,
                      label = "Mean ASR change\n(%)", size = 2.8, fontface = "italic") +
    ggplot2::annotate("text", x = 0.49, y = 0.2,
                      label = "Mean country YLD\nshare of DALYs\n2000 to 2022", size = 2.7,
                      fontface = "italic") +
    ggplot2::coord_cartesian(xlim = c(0, 4), ylim = c(0, 1.04), expand = FALSE) +
    ggplot2::labs(title = "D. Comparator disease patterns, 2000-2022") +
    ggplot2::theme_void(base_size = 9) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0, size = 10),
                   plot.margin = ggplot2::margin(7, 5, 4, 5))
  p <- patchwork::wrap_plots(c(plots, list(comparison)), ncol = 1,
                             heights = c(1, 1, 1, 1.05), guides = "collect") &
    ggplot2::theme(legend.position = "top")
  pub_result(p, 7.5, 9.7)
}

pub_main_prediction <- function(ctx) {
  d <- pub_read(ctx, "table_s9_health_expenditure_influence_diagnostics.csv",
                c("iso3", "region", "health_exp_pc_ppp", "log_health_exp_pc_ppp", "yll_yld_ratio"))
  pub_need_n(d, 38L, "Figure 3B prediction sample", "iso3")
  if (nrow(d) != 38L || anyDuplicated(d$iso3) || any(!d$region %in% PUB_REGIONS)) {
    stop("Figure 3B requires one row per country in the 38-country panel.", call. = FALSE)
  }
  pub_main_finite(d, c("health_exp_pc_ppp", "log_health_exp_pc_ppp", "yll_yld_ratio"),
                  "Figure 3B country observations")
  if (any(d$health_exp_pc_ppp <= 0)) stop("Figure 3B expenditure must be positive.", call. = FALSE)
  pub_main_close(d$log_health_exp_pc_ppp, log(d$health_exp_pc_ppp), "Log expenditure")
  reg <- pub_read(ctx, "table_s7_health_expenditure_regression_results_2022.csv",
                  c("model", "term", "estimate", "std_error", "conf_low", "conf_high"))
  terms <- c("(Intercept)", "log_health_exp_pc_ppp")
  r <- reg[reg$model == "Unadjusted ratio model", , drop = FALSE]
  if (nrow(r) != 2L || anyDuplicated(r$term) || !setequal(r$term, terms)) {
    stop("Figure 3B unadjusted coefficients are missing or duplicated.", call. = FALSE)
  }
  r <- r[match(terms, r$term), , drop = FALSE]
  pub_main_finite(r, c("estimate", "std_error", "conf_low", "conf_high"), "Figure 3B coefficients")
  b <- r$estimate
  x <- cbind(1, d$log_health_exp_pc_ppp)
  y <- d$yll_yld_ratio
  bread <- solve(crossprod(x))
  # This check detects mixed/stale files. Stored coefficients remain the source
  # of the fitted means, residuals and displayed confidence band.
  coefficient_check <- as.vector(solve(crossprod(x), crossprod(x, y)))
  leverage <- rowSums((x %*% bread) * x)
  if (any(leverage >= 1)) stop("Figure 3B has undefined HC3 leverage.", call. = FALSE)
  residual <- as.vector(y - x %*% b)
  covariance <- bread %*% crossprod(x * (residual / (1 - leverage))) %*% bread
  standard_error <- sqrt(diag(covariance))
  critical <- stats::qt(0.975, df = 36)
  pub_main_close(b, coefficient_check, "Figure 3B retained coefficients")
  pub_main_close(r$std_error, standard_error, "Figure 3B retained HC3 standard errors")
  pub_main_close(r$conf_low, b - critical * standard_error, "Figure 3B lower t36 coefficient limits")
  pub_main_close(r$conf_high, b + critical * standard_error, "Figure 3B upper t36 coefficient limits")
  pred <- pub_read(ctx, "expenditure_ratio_prediction.csv",
                   c("expenditure_ppp", "fitted", "conf_low", "conf_high"))
  pub_main_finite(pred, c("expenditure_ppp", "fitted", "conf_low", "conf_high"),
                  "Figure 3B supplied prediction grid")
  if (nrow(pred) < 2L || any(pred$expenditure_ppp <= 0) || anyDuplicated(pred$expenditure_ppp)) {
    stop("Figure 3B prediction grid must contain distinct positive expenditure values.", call. = FALSE)
  }
  pred <- pred[order(pred$expenditure_ppp), , drop = FALSE]
  xx <- cbind(1, log(pred$expenditure_ppp))
  expected <- as.vector(xx %*% b)
  prediction_se <- sqrt(rowSums((xx %*% covariance) * xx))
  pub_main_close(pred$fitted, expected, "Figure 3B supplied fitted means", 1e-7)
  pub_main_close(pred$conf_low, expected - critical * prediction_se,
                 "Figure 3B supplied lower confidence band", 1e-7)
  pub_main_close(pred$conf_high, expected + critical * prediction_se,
                 "Figure 3B supplied upper confidence band", 1e-7)
  list(data = d, prediction = pred)
}

pub_figure_3 <- function(ctx) {
  verified <- pub_main_prediction(ctx)
  d <- verified$data
  pred <- verified$prediction
  pats <- pub_read(ctx, "expenditure_baseline_tertile_pattern_counts.csv",
                   c("group", "pattern", "n_countries"))
  groups <- c("Lower expenditure", "Middle expenditure", "Higher expenditure")
  patterns <- c("Both increased", "YLL decreased; YLD increased", "Both decreased")
  pattern_colours <- c("Both increased" = "#BD7B36", "YLL decreased; YLD increased" = "#497D9C",
                       "Both decreased" = "#A1A6A9")
  pub_main_finite(pats, "n_countries", "Figure 3A counts")
  if (any(!pats$group %in% groups) || any(!pats$pattern %in% patterns) ||
      anyDuplicated(paste(pats$group, pats$pattern, sep = "|")) ||
      any(pats$n_countries < 0 | pats$n_countries != floor(pats$n_countries))) {
    stop("Figure 3A contains invalid expenditure-pattern groups.", call. = FALSE)
  }
  bars <- do.call(rbind, lapply(seq_along(groups), function(i) {
    q <- pats[pats$group == groups[i], , drop = FALSE]
    counts <- q$n_countries[match(patterns, q$pattern)]
    counts[is.na(counts)] <- 0
    total <- sum(counts)
    if (total != c(13L, 13L, 12L)[i]) {
      stop("Figure 3A baseline groups differ from 13/13/12 countries.", call. = FALSE)
    }
    xmax <- cumsum(counts / total * 100)
    data.frame(group = groups[i], pattern = patterns, n = counts,
               xmin = c(0, head(xmax, -1)), xmax = xmax, y = 4 - i)
  }))
  bars$pattern <- factor(bars$pattern, levels = patterns)
  a <- ggplot2::ggplot(bars) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.3,
                                   ymax = y + 0.3, fill = pattern), colour = "white", linewidth = 0.2) +
    ggplot2::geom_text(data = bars[bars$n > 0, , drop = FALSE],
                       ggplot2::aes(x = (xmin + xmax) / 2, y = y, label = n),
                       colour = ifelse(bars$pattern[bars$n > 0] == "Both decreased", "#222222", "white"),
                       size = 3.3) +
    ggplot2::scale_fill_manual(values = pattern_colours, breaks = patterns, name = NULL,
                               labels = c("Both increased", "YLL decreased, YLD increased", "Both decreased"),
                               drop = FALSE) +
    ggplot2::scale_y_continuous(breaks = c(3, 2, 1),
                                labels = c("Lower\n(n=13)", "Middle\n(n=13)", "Higher\n(n=12)")) +
    ggplot2::scale_x_continuous(breaks = c(0, 25, 50, 75, 100), limits = c(0, 100),
                               expand = ggplot2::expansion(mult = 0)) +
    ggplot2::labs(title = "A. Patterns by baseline expenditure", x = "Countries (%)", y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3, byrow = TRUE)) + pub_theme(9) +
    ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 7.5),
                   panel.grid.major.y = ggplot2::element_blank())

  correlations <- pub_read(ctx, "table_s6_health_expenditure_correlations_2022.csv",
                           c("n_countries", "pearson_r", "spearman_rho"))
  if (nrow(correlations) != 1L || correlations$n_countries != 38L) {
    stop("Figure 3B requires one correlation record for 38 countries.", call. = FALSE)
  }
  pub_main_finite(correlations, c("pearson_r", "spearman_rho"), "Figure 3B correlations")
  pub_main_close(correlations$pearson_r, stats::cor(d$log_health_exp_pc_ppp, d$yll_yld_ratio),
                 "Figure 3B Pearson correlation")
  pub_main_close(correlations$spearman_rho,
                 stats::cor(d$log_health_exp_pc_ppp, d$yll_yld_ratio, method = "spearman"),
                 "Figure 3B Spearman correlation")
  d$region <- factor(d$region, levels = PUB_REGIONS)
  b <- ggplot2::ggplot(d, ggplot2::aes(x = health_exp_pc_ppp, y = yll_yld_ratio,
                                      colour = region, shape = region)) +
    ggplot2::geom_ribbon(data = pred,
                         ggplot2::aes(x = expenditure_ppp, ymin = conf_low, ymax = conf_high),
                         inherit.aes = FALSE, fill = "#D7D7D7", colour = NA) +
    ggplot2::geom_line(data = pred, ggplot2::aes(x = expenditure_ppp, y = fitted),
                       inherit.aes = FALSE, colour = "#333333", linewidth = 0.55) +
    ggplot2::geom_point(size = 2.1) + pub_region_colour() + pub_region_shape() +
    ggplot2::scale_x_log10(breaks = c(1000, 2000, 5000, 10000),
                           labels = function(x) format(x, big.mark = " ", trim = TRUE, scientific = FALSE)) +
    ggplot2::scale_y_continuous(labels = pub_main_axis, expand = ggplot2::expansion(mult = c(0, 0.06))) +
    ggplot2::coord_cartesian(xlim = c(min(d$health_exp_pc_ppp) * 0.83,
                                     max(d$health_exp_pc_ppp) * 1.13), ylim = c(0, NA)) +
    ggplot2::annotate("text", x = Inf, y = Inf, hjust = 1.05, vjust = 1.2, size = 2.8,
                      label = paste0("Pearson r = ", pub_num(correlations$pearson_r, 3),
                                     "\nSpearman rho = ", pub_num(correlations$spearman_rho, 3))) +
    ggplot2::labs(title = "B. Health expenditure and burden ratio", y = "YLL:YLD ratio",
                  x = "Health expenditure per capita\n(PPP, current international dollars)",
                  colour = NULL, shape = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2),
                      shape = ggplot2::guide_legend(nrow = 2)) + pub_theme(9) +
    ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 7.5))

  comp <- pub_read(ctx, "expenditure_component_associations.csv",
                   c("outcome", "n_countries", "estimate", "conf_low", "conf_high"))
  metrics <- c("yll_rate", "yld_rate", "yll_yld_ratio")
  comp <- comp[comp$outcome %in% metrics, , drop = FALSE]
  if (nrow(comp) != 3L || anyDuplicated(comp$outcome) || !setequal(comp$outcome, metrics) ||
      any(comp$n_countries != 38L)) {
    stop("Figure 3C requires all three region-adjusted log-outcome associations.", call. = FALSE)
  }
  comp <- comp[match(metrics, comp$outcome), , drop = FALSE]
  pub_main_finite(comp, c("estimate", "conf_low", "conf_high"), "Figure 3C")
  if (any(comp$conf_low > comp$estimate | comp$conf_high < comp$estimate)) {
    stop("Figure 3C confidence limits do not bracket their estimates.", call. = FALSE)
  }
  comp$effect <- 100 * expm1(comp$estimate * log(2))
  comp$low <- 100 * expm1(comp$conf_low * log(2))
  comp$high <- 100 * expm1(comp$conf_high * log(2))
  comp$y <- c(3, 2, 1)
  comp$label <- paste0(pub_num(comp$effect, 1), " (", pub_num(comp$low, 1),
                       " to ", pub_num(comp$high, 1), ")")
  forest <- ggplot2::ggplot(comp, ggplot2::aes(x = effect, y = y)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "#777777", linewidth = 0.3) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = high, yend = y), linewidth = 0.35) +
    ggplot2::geom_segment(ggplot2::aes(x = low, xend = low, y = y - 0.07, yend = y + 0.07),
                          linewidth = 0.35) +
    ggplot2::geom_segment(ggplot2::aes(x = high, xend = high, y = y - 0.07, yend = y + 0.07),
                          linewidth = 0.35) + ggplot2::geom_point(shape = 15, size = 2.3) +
    ggplot2::scale_x_continuous(breaks = c(-50, 0, 50, 100, 150), labels = pub_main_axis) +
    ggplot2::scale_y_continuous(breaks = c(3, 2, 1), labels = c("YLL", "YLD", "YLL:YLD\nratio")) +
    ggplot2::coord_cartesian(xlim = range(c(-50, 175, comp$low, comp$high)), ylim = c(0.5, 3.7)) +
    ggplot2::labs(title = "C. Region-adjusted component and ratio associations", y = NULL,
                  x = "Proportional difference per doubling of expenditure (%)") + pub_theme(9) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  numbers <- ggplot2::ggplot(comp, ggplot2::aes(x = 0, y = y, label = label)) +
    ggplot2::geom_text(hjust = 0, size = 3.1) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0.5, 3.7), clip = "off") +
    ggplot2::labs(title = "Difference, % (95% CI)") + ggplot2::theme_void(base_size = 9) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0, size = 9),
                   plot.margin = ggplot2::margin(7, 6, 25, 3))
  top <- patchwork::wrap_plots(a, b, ncol = 2, widths = c(1, 1.1))
  bottom <- patchwork::wrap_plots(forest, numbers, ncol = 2, widths = c(3, 1.25))
  p <- patchwork::wrap_plots(top, bottom, ncol = 1, heights = c(1.15, 0.8))
  pub_result(p, 9, 8.4)
}

pub_nordic_data <- function(ctx) {
  d <- pub_read(ctx, "annual_disjoint_duration_windows.csv",
                c("country", "sex", "duration_window", "index_date", "prevalent_cases",
                  "asr_european2013_per100000", "share_of_denominator_percent"))
  d <- d[d$sex == "Both" & d$duration_window == "5-10 years since diagnosis", , drop = FALSE]
  countries <- c("Denmark", "Finland", "Iceland", "Norway", "Sweden")
  if (!setequal(d$country, countries)) {
    stop("Nordic figures require Denmark, Finland, Iceland, Norway and Sweden.", call. = FALSE)
  }
  dates <- as.Date(d$index_date, format = "%Y-%m-%d")
  if (anyNA(dates) || any(format(dates, "%m-%d") != "12-31")) {
    stop("Nordic figures require valid year-end prevalence dates.", call. = FALSE)
  }
  d$year <- as.integer(format(dates, "%Y"))
  pub_need_n(d, 5L, "Nordic countries", "country")
  pub_need_annual(d, "country", "Nordic five-to-ten-year prevalence")
  fields <- c("prevalent_cases", "asr_european2013_per100000", "share_of_denominator_percent")
  pub_main_finite(d, fields, "Nordic figures")
  if (any(d$prevalent_cases < 0 | d$asr_european2013_per100000 < 0) ||
      any(d$share_of_denominator_percent < 0 | d$share_of_denominator_percent > 100)) {
    stop("Nordic counts, rates or percentage shares fall outside their domains.", call. = FALSE)
  }
  d$country <- factor(d$country, levels = countries)
  d[order(d$country, d$year), , drop = FALSE]
}

pub_nordic_panels <- function(ctx, include_share = FALSE) {
  d <- pub_nordic_data(ctx)
  countries <- levels(d$country)
  metrics <- c("prevalent_cases", "asr_european2013_per100000")
  titles <- c("A. People alive 5-10 years after diagnosis",
              "B. Age-standardised prevalence 5-10 years after diagnosis")
  labels <- c("Counts", "Rate per 100 000")
  if (include_share) {
    metrics <- c(metrics, "share_of_denominator_percent")
    titles <- c(titles, "C. Five-to-ten-year share of ten-year prevalence")
    labels <- c(labels, "Share (%)")
  }
  colours <- c("Denmark" = "#0C73B3", "Finland" = "#D56127", "Iceland" = "#AA459A",
               "Norway" = "#0F9F74", "Sweden" = "#58595B")
  line_types <- c("Denmark" = "solid", "Finland" = "longdash", "Iceland" = "dotted",
                 "Norway" = "dotdash", "Sweden" = "twodash")
  shapes <- c("Denmark" = 16, "Finland" = 15, "Iceland" = 17, "Norway" = 18, "Sweden" = 25)
  plots <- lapply(seq_along(metrics), function(i) {
    q <- d
    q$value <- q[[metrics[i]]]
    if (include_share) {
      ggplot2::ggplot(q, ggplot2::aes(x = year, y = value, group = country)) +
        ggplot2::geom_line(colour = "#2F6E8D", linewidth = 0.55) +
        ggplot2::facet_wrap(~country, ncol = 3, scales = "free_y", drop = FALSE) +
        ggplot2::scale_x_continuous(breaks = c(2000, 2010, 2022), limits = c(2000, 2022)) +
        ggplot2::scale_y_continuous(limits = c(0, NA), labels = pub_main_axis,
                                   expand = ggplot2::expansion(mult = c(0, 0.08))) +
        ggplot2::labs(title = titles[i], x = "Year", y = labels[i]) + pub_theme(9) +
        ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"),
                       legend.position = "none")
    } else {
      points <- q[q$year %in% c(2000, 2005, 2010, 2015, 2020, 2022), , drop = FALSE]
      ggplot2::ggplot(q, ggplot2::aes(x = year, y = value, colour = country,
                                      linetype = country, group = country)) +
        ggplot2::geom_line(linewidth = 0.55) +
        ggplot2::geom_point(data = points, ggplot2::aes(shape = country, fill = country),
                            size = 1.6, stroke = 0.25, show.legend = TRUE) +
        ggplot2::scale_colour_manual(values = colours, breaks = countries, name = NULL) +
        ggplot2::scale_fill_manual(values = colours, breaks = countries, name = NULL) +
        ggplot2::scale_linetype_manual(values = line_types, breaks = countries, name = NULL) +
        ggplot2::scale_shape_manual(values = shapes, breaks = countries, name = NULL) +
        pub_year_scale() +
        ggplot2::scale_y_continuous(limits = c(0, NA), labels = pub_main_axis,
                                   expand = ggplot2::expansion(mult = c(0, 0.06))) +
        ggplot2::labs(title = titles[i], x = if (i == length(metrics)) "Year" else NULL,
                      y = labels[i]) +
        ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2),
                        fill = ggplot2::guide_legend(nrow = 2),
                        linetype = ggplot2::guide_legend(nrow = 2),
                        shape = ggplot2::guide_legend(nrow = 2)) + pub_theme(10)
    }
  })
  if (include_share) {
    p <- patchwork::wrap_plots(plots, ncol = 1)
    return(pub_result(p, 9, 13.5))
  }
  p <- patchwork::wrap_plots(plots, ncol = 1, guides = "collect") &
    ggplot2::theme(legend.position = "bottom")
  pub_result(p, 7.7, 6.4)
}

pub_figure_4 <- function(ctx) pub_nordic_panels(ctx, FALSE)


# Supplementary figures S1-S13.
# Plot definitions follow Supplementary Material.pdf supplied on 8 December 2026.
# Numerical inputs come exclusively from the completed publication analysis.

pub_s_finite <- function(data, columns, label) {
  bad <- columns[!vapply(columns, function(column) {
    is.numeric(data[[column]]) && all(is.finite(data[[column]]))
  }, logical(1))]
  if (length(bad)) stop(label, ": non-finite or non-numeric values in ",
                        paste(bad, collapse = ", "), call. = FALSE)
  invisible(data)
}

pub_s_keys <- function(data, columns, label) {
  if (!nrow(data) || anyNA(data[columns]) ||
      any(vapply(data[columns], function(x) any(!nzchar(as.character(x))),
                 logical(1)))) {
    stop(label, ": empty or missing identifiers.", call. = FALSE)
  }
  key <- do.call(paste, c(data[columns], sep = "\r"))
  if (anyDuplicated(key)) stop(label, ": duplicate identifiers.", call. = FALSE)
  invisible(data)
}

pub_s_set <- function(values, expected, label) {
  if (anyNA(values) || !setequal(as.character(values), expected)) {
    stop(label, ": unexpected or missing categories.", call. = FALSE)
  }
  invisible(values)
}

pub_s_regions <- function(data, label) {
  if (anyNA(data$region) || any(!data$region %in% PUB_REGIONS)) {
    stop(label, ": unrecognised region.", call. = FALSE)
  }
  data$region <- factor(data$region, levels = PUB_REGIONS)
  data
}

pub_s_axis_labels <- function(x) {
  gsub(".", "\u00b7", format(x, trim = TRUE, scientific = FALSE), fixed = TRUE)
}

pub_s_stack <- function(plots, ncol = 1L, heights = NULL) {
  assembled <- patchwork::wrap_plots(plots, ncol = ncol, heights = heights) +
    patchwork::plot_layout(guides = "collect")
  assembled & ggplot2::theme(legend.position = "top")
}

pub_figure_s1 <- function(ctx) {
  d <- pub_read(ctx, "table_s4_country_component_changes_2000_2022.csv",
                c("iso3", "country", "region", "yll_yld_ratio_2000",
                  "yll_yld_ratio_2022"))
  pub_need_n(d, 39L, "Figure S1 countries")
  pub_s_keys(d, "iso3", "Figure S1 countries")
  pub_s_keys(d, "country", "Figure S1 country labels")
  pub_s_finite(d, c("yll_yld_ratio_2000", "yll_yld_ratio_2022"), "Figure S1")
  d <- pub_s_regions(d, "Figure S1")
  d <- d[order(d$region, -d$yll_yld_ratio_2022), ]
  d$country_axis <- factor(d$country, levels = rev(d$country))
  points <- rbind(
    data.frame(d, year_label = "2000", ratio = d$yll_yld_ratio_2000),
    data.frame(d, year_label = "2022", ratio = d$yll_yld_ratio_2022)
  )
  points$year_label <- factor(points$year_label, levels = c("2000", "2022"))
  p <- ggplot2::ggplot(d, ggplot2::aes(y = country_axis, colour = region)) +
    ggplot2::geom_segment(ggplot2::aes(x = yll_yld_ratio_2000,
                                     xend = yll_yld_ratio_2022,
                                     yend = country_axis),
                          linewidth = 0.45, alpha = 0.65) +
    ggplot2::geom_point(data = points,
                        ggplot2::aes(x = ratio, shape = year_label),
                        size = 2.0, stroke = 0.65) +
    pub_region_colour() +
    ggplot2::scale_shape_manual(values = c("2000" = 1, "2022" = 16),
                                name = NULL) +
    ggplot2::guides(colour = "none",
                    shape = ggplot2::guide_legend(
                      override.aes = list(colour = "#333333"))) +
    ggplot2::facet_grid(region ~ ., scales = "free_y", space = "free_y",
                        switch = "y") +
    ggplot2::scale_x_continuous(
      limits = c(0, max(points$ratio) * 1.06), labels = pub_s_axis_labels) +
    ggplot2::labs(x = "YLL:YLD ratio", y = NULL) +
    pub_theme(9) +
    ggplot2::theme(
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold"),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 8),
      panel.spacing.y = grid::unit(0.65, "lines"))
  pub_result(p, 7.6, 10.4)
}

pub_figure_s2 <- function(ctx) {
  d <- pub_read(ctx, "annual_dispersion.csv",
                c("year", "metric", "sd", "iqr", "n_countries"))
  metrics <- c("yld_rate", "yll_rate", "yll_yld_ratio")
  pub_s_set(d$metric, metrics, "Figure S2 outcomes")
  pub_need_annual(d, "metric", "Figure S2")
  pub_s_finite(d, c("year", "sd", "iqr", "n_countries"), "Figure S2")
  if (any(d$n_countries != 39L) || any(d$sd < 0 | d$iqr < 0)) {
    stop("Figure S2: invalid country count or dispersion.", call. = FALSE)
  }
  titles <- c("YLD rate", "YLL rate", "YLL:YLD ratio")
  plots <- lapply(seq_along(metrics), function(i) {
    q <- d[d$metric == metrics[i], ]
    q <- rbind(data.frame(year = q$year, value = q$iqr, statistic = "IQR"),
               data.frame(year = q$year, value = q$sd, statistic = "SD"))
    q$statistic <- factor(q$statistic, levels = c("IQR", "SD"))
    ggplot2::ggplot(q, ggplot2::aes(year, value, linetype = statistic)) +
      ggplot2::geom_line(linewidth = 0.7, colour = "#111111") +
      ggplot2::scale_linetype_manual(values = c("IQR" = "solid", "SD" = "22"),
                                     name = NULL) +
      pub_year_scale() +
      ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
      ggplot2::labs(title = titles[i], x = if (i == 3L) "Year" else NULL,
                    y = if (i == 3L) "Ratio points" else "Per 100 000") +
      pub_theme(10)
  })
  pub_result(pub_s_stack(plots), 7.5, 8.0)
}

pub_figure_s3 <- function(ctx) {
  d <- pub_read(ctx, "annual_comparator_summary.csv",
                c("year", "cause", "yll_rate", "yld_rate", "n_countries"))
  causes <- c("Chronic myeloid leukaemia", "Multiple myeloma",
              "Pancreatic cancer")
  pub_s_set(d$cause, causes, "Figure S3 diseases")
  pub_need_annual(d, "cause", "Figure S3")
  pub_s_finite(d, c("year", "yll_rate", "yld_rate", "n_countries"), "Figure S3")
  if (any(d$n_countries != 38L) || any(d$yll_rate <= 0 | d$yld_rate <= 0)) {
    stop("Figure S3: the common panel requires 38 countries and positive rates.",
         call. = FALSE)
  }
  plots <- lapply(seq_along(causes), function(i) {
    q <- d[d$cause == causes[i], ]
    q <- rbind(data.frame(year = q$year, rate = q$yld_rate, component = "YLD"),
               data.frame(year = q$year, rate = q$yll_rate, component = "YLL"))
    q$component <- factor(q$component, levels = c("YLD", "YLL"))
    ggplot2::ggplot(q, ggplot2::aes(year, rate, linetype = component)) +
      ggplot2::geom_line(linewidth = 0.7, colour = "#111111") +
      ggplot2::scale_linetype_manual(
        values = c("YLD" = "solid", "YLL" = "22"),
        labels = c("YLD" = "Years lived with disability",
                   "YLL" = "Years of life lost"), name = NULL) +
      pub_year_scale() +
      ggplot2::scale_y_log10(labels = pub_s_axis_labels) +
      ggplot2::labs(title = causes[i], x = if (i == 3L) "Year" else NULL,
                    y = "Rate per 100 000 (log scale)") +
      pub_theme(10)
  })
  pub_result(pub_s_stack(plots), 7.5, 8.0)
}

pub_figure_s4 <- function(ctx) {
  d <- pub_read(ctx, "expenditure_tertile_trajectories.csv",
                c("group", "year", "outcome", "n_countries", "mean_rate"))
  groups <- c("Lower expenditure", "Middle expenditure", "Higher expenditure")
  outcomes <- c("incidence_rate", "yll_rate", "yld_rate")
  pub_s_set(d$group, groups, "Figure S4 expenditure groups")
  pub_s_set(d$outcome, outcomes, "Figure S4 outcomes")
  pub_need_n(d, 207L, "Figure S4 annual observations")
  pub_need_annual(d, c("group", "outcome"), "Figure S4")
  pub_s_finite(d, c("year", "n_countries", "mean_rate"), "Figure S4")
  expected_n <- setNames(c(13L, 12L, 12L), groups)
  if (any(d$n_countries != expected_n[d$group]) || any(d$mean_rate < 0)) {
    stop("Figure S4: incorrect complete-period panel or negative rate.",
         call. = FALSE)
  }
  d$group <- factor(d$group, levels = groups)
  d$panel <- factor(d$outcome, levels = outcomes,
                    labels = c("Incidence", "YLL", "YLD"))
  p <- ggplot2::ggplot(d, ggplot2::aes(year, mean_rate, colour = group)) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::scale_colour_manual(
      values = c("Lower expenditure" = "#2166AC",
                 "Middle expenditure" = "#777777",
                 "Higher expenditure" = "#D7191C"), name = NULL) +
    ggplot2::facet_wrap(~ panel, nrow = 1L, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = c(2000, 2010, 2022),
                               limits = c(2000, 2022)) +
    ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(x = "Year",
                  y = "Mean age-standardised rate per 100 000") +
    pub_theme(10) +
    ggplot2::theme(legend.position = "bottom")
  pub_result(p, 10.5, 4.7)
}

pub_figure_s5 <- function(ctx) {
  d <- pub_read(ctx, "table_s9_health_expenditure_influence_diagnostics.csv",
                c("iso3", "country", "region", "leverage", "cooks_distance"))
  deletion <- pub_read(ctx, "table_s10_health_expenditure_leave_one_country_out.csv",
                       c("term", "dropped_iso3", "dropped_country", "estimate",
                         "conf_low", "conf_high", "n_countries"))
  pub_need_n(d, 38L, "Figure S5 influence sample")
  pub_need_n(deletion, 38L, "Figure S5 country deletions")
  pub_s_keys(d, "iso3", "Figure S5 influence")
  pub_s_keys(deletion, "dropped_iso3", "Figure S5 deletions")
  pub_s_set(deletion$dropped_iso3, d$iso3, "Figure S5 country coverage")
  pub_s_finite(d, c("leverage", "cooks_distance"), "Figure S5 influence")
  pub_s_finite(deletion, c("estimate", "conf_low", "conf_high", "n_countries"),
               "Figure S5 deletion estimates")
  if (any(d$leverage < 0 | d$leverage >= 1 | d$cooks_distance < 0) ||
      any(deletion$n_countries != 37L) ||
      any(deletion$term != "log_health_exp_pc_ppp") ||
      any(deletion$conf_low > deletion$estimate |
          deletion$conf_high < deletion$estimate)) {
    stop("Figure S5: invalid influence or deletion-model fields.", call. = FALSE)
  }
  d <- pub_s_regions(d, "Figure S5")
  p_a <- ggplot2::ggplot(d, ggplot2::aes(leverage, cooks_distance, colour = region)) +
    ggplot2::geom_point(size = 2.2) +
    ggrepel::geom_text_repel(ggplot2::aes(label = country),
                            size = 2.5, seed = 51L, max.overlaps = Inf,
                            min.segment.length = 0, box.padding = 0.3,
                            nudge_y = 0.03,
                            force = 2, force_pull = 0.1,
                            max.time = 3, max.iter = 50000,
                            show.legend = FALSE) +
    pub_region_colour() +
    ggplot2::scale_x_continuous(labels = pub_s_axis_labels) +
    ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(title = "A  Influence in the region-adjusted ratio model",
                  x = "Leverage", y = "Cook's distance") +
    pub_theme(10)
  deletion <- deletion[order(-deletion$estimate), ]
  deletion$country_axis <- factor(deletion$dropped_country,
                                  levels = rev(deletion$dropped_country))
  p_b <- ggplot2::ggplot(deletion, ggplot2::aes(estimate, country_axis)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                        colour = "#888888", linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = conf_low, xend = conf_high,
                                     yend = country_axis), linewidth = 0.45) +
    ggplot2::geom_point(size = 1.7) +
    ggplot2::scale_x_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(title = "B  Country-deletion sensitivity",
                  x = "Ratio-point difference per unit increase in ln(expenditure) (95% CI)",
                  y = "Country omitted") +
    pub_theme(9) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.5))
  pub_result(pub_s_stack(list(p_a, p_b), heights = c(1, 2.1)), 8.2, 12.4)
}

pub_figure_s6 <- function(ctx) {
  pub_nordic_panels(ctx, include_share = TRUE)
}

pub_s_weighting_data <- function(ctx) {
  d <- pub_read(ctx, "table_burden_aggregation_sensitivity.csv",
                c("year", "estimand", "n_countries", "reference_year", "yll_rate",
                  "yld_rate", "mean_country_yld_share", "mean_country_yll_yld_ratio"))
  schemes <- c("Equal-country mean", "Fixed baseline population weights",
               "Population-weighted")
  pub_s_set(d$estimand, schemes, "Weighting sensitivity")
  pub_need_annual(d, "estimand", "Weighting sensitivity")
  pub_s_finite(d, c("year", "n_countries", "yll_rate", "yld_rate",
                    "mean_country_yld_share", "mean_country_yll_yld_ratio"),
               "Weighting sensitivity")
  fixed <- d[d$estimand == "Fixed baseline population weights", ]
  pub_s_finite(fixed, "reference_year", "Fixed-baseline weighting")
  if (any(d$n_countries != 39L) || any(fixed$reference_year != 2000L)) {
    stop("Weighting sensitivity: expected 39 countries and baseline year 2000.",
         call. = FALSE)
  }
  d$estimand <- factor(d$estimand, levels = schemes)
  d
}

pub_s_weighting_plot <- function(d, column, multiplier, title, ylabel) {
  q <- d
  q$display_value <- q[[column]] * multiplier
  ggplot2::ggplot(q, ggplot2::aes(year, display_value, linetype = estimand)) +
    ggplot2::geom_line(linewidth = 0.7, colour = "#111111") +
    ggplot2::scale_linetype_manual(
      values = c("Equal-country mean" = "solid",
                 "Fixed baseline population weights" = "22",
                 "Population-weighted" = "66"),
      labels = c("Equal-country mean" = "Equal-country mean",
                 "Fixed baseline population weights" = "Fixed 2000 population weights",
                 "Population-weighted" = "Population-weighted"), name = NULL) +
    pub_year_scale() +
    ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(title = title, x = "Year", y = ylabel) +
    pub_theme(10)
}

pub_figure_s7 <- function(ctx) {
  d <- pub_s_weighting_data(ctx)
  plots <- list(
    pub_s_weighting_plot(d, "yll_rate", 1, "A  Years of life lost",
                         "Age-standardised YLL rate per 100 000"),
    pub_s_weighting_plot(d, "yld_rate", 1, "B  Years lived with disability",
                         "Age-standardised YLD rate per 100 000")
  )
  pub_result(pub_s_stack(plots), 7.5, 7.5)
}

pub_figure_s8 <- function(ctx) {
  d <- pub_s_weighting_data(ctx)
  plots <- list(
    pub_s_weighting_plot(d, "mean_country_yld_share", 100,
                         "A  Mean country-level YLD share",
                         "Mean country-level YLD share of DALYs (%)"),
    pub_s_weighting_plot(d, "mean_country_yll_yld_ratio", 1,
                         "B  Mean country-level YLL:YLD ratio",
                         "Mean country-level YLL:YLD ratio")
  )
  pub_result(pub_s_stack(plots), 7.5, 7.5)
}

pub_figure_s9 <- function(ctx) {
  d <- pub_read(ctx, "annual_burden_summary.csv",
                c("region", "sex", "year", "n_countries", "yll_rate", "yld_rate"))
  d <- d[d$region == "Europe" & d$sex %in% c("Male", "Female"), ]
  pub_s_set(d$sex, c("Male", "Female"), "Figure S9 sex series")
  pub_need_annual(d, "sex", "Figure S9")
  pub_s_finite(d, c("year", "n_countries", "yll_rate", "yld_rate"), "Figure S9")
  if (any(d$n_countries != 39L)) {
    stop("Figure S9: each sex-specific series must include 39 countries.", call. = FALSE)
  }
  d$sex <- factor(d$sex, levels = c("Male", "Female"))
  columns <- c("yll_rate", "yld_rate")
  labels <- c("YLL", "YLD")
  plots <- lapply(seq_along(columns), function(i) {
    q <- d
    q$value <- q[[columns[i]]]
    ggplot2::ggplot(q, ggplot2::aes(year, value, linetype = sex)) +
      ggplot2::geom_line(linewidth = 0.7, colour = "#111111") +
      ggplot2::scale_linetype_manual(values = c("Male" = "solid", "Female" = "22"),
                                     name = NULL) +
      pub_year_scale() +
      ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
      ggplot2::labs(title = paste(LETTERS[i], labels[i]), x = "Year",
                    y = paste("Age-standardised", labels[i], "rate per 100 000")) +
      pub_theme(10)
  })
  pub_result(pub_s_stack(plots), 7.5, 7.5)
}

pub_figure_s10 <- function(ctx) {
  d <- pub_read(ctx, "country_deletion_endpoint_changes.csv",
                c("metric", "sex", "group", "dropped_iso3", "dropped_country",
                  "n_countries", "percent_change"))
  full <- pub_read(ctx, "fixed_panel_endpoint_summary.csv",
                   c("metric", "sex", "group", "n_countries",
                     "percent_change_mean_values"))
  countries <- pub_read(ctx, "table_s4_country_component_changes_2000_2022.csv",
                        c("iso3", "country", "region"))
  metrics <- c("yll_rate", "yld_rate", "yll_yld_ratio")
  d <- d[d$sex == "Both" & d$group == "All included countries" &
           d$metric %in% metrics, ]
  full <- full[full$sex == "Both" & full$group == "All included countries" &
                 full$metric %in% metrics, ]
  pub_need_n(countries, 39L, "Figure S10 country dictionary")
  pub_s_keys(countries, "iso3", "Figure S10 country dictionary")
  pub_need_n(d, 117L, "Figure S10 deletion estimates")
  pub_need_n(full, 3L, "Figure S10 complete-panel estimates")
  pub_s_keys(d, c("metric", "dropped_iso3"), "Figure S10 deletions")
  pub_s_keys(full, "metric", "Figure S10 complete-panel estimates")
  pub_s_finite(d, c("n_countries", "percent_change"), "Figure S10 deletions")
  pub_s_finite(full, c("n_countries", "percent_change_mean_values"),
               "Figure S10 complete panel")
  if (any(d$n_countries != 38L) || any(full$n_countries != 39L)) {
    stop("Figure S10: incorrect country counts.", call. = FALSE)
  }
  for (metric in metrics) {
    pub_s_set(d$dropped_iso3[d$metric == metric], countries$iso3,
              paste("Figure S10", metric, "country coverage"))
  }
  idx <- match(d$dropped_iso3, countries$iso3)
  if (anyNA(idx) || any(d$dropped_country != countries$country[idx])) {
    stop("Figure S10: country labels disagree with the analysis dictionary.",
         call. = FALSE)
  }
  d$region <- countries$region[idx]
  d <- pub_s_regions(d, "Figure S10")
  countries <- pub_s_regions(countries, "Figure S10 country dictionary")
  country_order <- countries$country[order(countries$region, countries$country)]
  d$country_axis <- factor(d$dropped_country, levels = rev(country_order))
  panel_labels <- c("A  YLL", "B  YLD", "C  YLL:YLD ratio")
  d$panel <- factor(d$metric, levels = metrics, labels = panel_labels)
  full$panel <- factor(full$metric, levels = metrics, labels = panel_labels)
  # Region facets preserve the grouping of the final supplementary artwork.
  p <- ggplot2::ggplot(d, ggplot2::aes(percent_change, country_axis,
                                      colour = region, shape = region)) +
    ggplot2::geom_vline(data = full,
                        ggplot2::aes(xintercept = percent_change_mean_values),
                        colour = "#777777",
                        linetype = "dashed", linewidth = 0.45) +
    ggplot2::geom_point(size = 1.8) +
    pub_region_colour() +
    pub_region_shape() +
    ggplot2::guides(colour = "none", shape = "none") +
    ggplot2::facet_grid(region ~ panel, scales = "free", space = "free_y",
                        switch = "y") +
    ggplot2::scale_x_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(x = "Change, 2000-2022 (%)", y = NULL,
                  caption = "Dashed lines: full 39-country estimates.") +
    pub_theme(9) +
    ggplot2::theme(
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold"),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 7.5),
      panel.spacing.y = grid::unit(0.6, "lines"))
  pub_result(p, 9.8, 10.2)
}

pub_figure_s11 <- function(ctx) {
  d <- pub_read(ctx, "period_comparisons.csv",
                c("start_year", "end_year", "metric", "estimand",
                  "n_countries", "annualised_percent_change"))
  metrics <- c("prevalence_rate", "yld_rate", "yll_rate")
  schemes <- c("Equal-country mean", "Population-weighted mean of country rates")
  periods <- c("2000-2019", "2000-2022", "2019-2022")
  d <- d[d$metric %in% metrics & d$estimand %in% schemes, ]
  d$period <- paste(d$start_year, d$end_year, sep = "-")
  pub_need_n(d, 18L, "Figure S11 estimates")
  pub_s_keys(d, c("metric", "estimand", "period"), "Figure S11")
  pub_s_finite(d, c("n_countries", "annualised_percent_change"), "Figure S11")
  if (any(d$n_countries != 39L)) {
    stop("Figure S11: expected the same 39-country panel.", call. = FALSE)
  }
  for (metric in metrics) for (scheme in schemes) {
    pub_s_set(d$period[d$metric == metric & d$estimand == scheme],
              periods, "Figure S11 period coverage")
  }
  d$estimand <- factor(d$estimand, levels = schemes)
  d$period <- factor(d$period, levels = periods)
  d$panel <- factor(d$metric, levels = metrics,
                    labels = c("Prevalence", "Years lived with disability",
                               "Years of life lost"))
  p <- ggplot2::ggplot(d, ggplot2::aes(period, annualised_percent_change,
                                      colour = estimand, group = estimand)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.16),
                        size = 2.6) +
    ggplot2::scale_colour_manual(
      values = c("Equal-country mean" = "#F8766D",
                 "Population-weighted mean of country rates" = "#00BFC4"),
      labels = c("Equal-country mean" = "Equal-country mean",
                 "Population-weighted mean of country rates" = "Annual-population weighted"),
      name = "Summary") +
    ggplot2::facet_wrap(~ panel, nrow = 1L, scales = "free_y") +
    ggplot2::scale_y_continuous(labels = pub_s_axis_labels) +
    ggplot2::labs(x = NULL, y = "Annualised change (%)") +
    pub_theme(10) +
    ggplot2::theme(
      legend.position = "bottom",
      axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  pub_result(p, 10.5, 4.8)
}

pub_figure_s12 <- function(ctx) {
  d <- pub_read(ctx, "country_clustered_endpoint_changes.csv",
                c("region", "sex", "outcome", "spline_df", "trend_assumption",
                  "n_countries", "n_total_country_clusters", "log_change", "se_log",
                  "df_satterthwaite", "percent_change", "conf_low", "conf_high"))
  d <- d[d$spline_df == 3L, ]
  metrics <- c("yll_rate", "yld_rate", "yll_yld_ratio")
  shared <- "Common sex trend within region"
  separate <- "Separate region-sex trends"
  pub_need_n(d, 48L, "Figure S12 contrasts before shared-trend deduplication")
  pub_s_keys(d, c("region", "sex", "outcome", "trend_assumption"), "Figure S12")
  pub_s_set(d$region, PUB_REGIONS, "Figure S12 regions")
  pub_s_set(d$sex, c("Female", "Male"), "Figure S12 sexes")
  pub_s_set(d$outcome, metrics, "Figure S12 outcomes")
  pub_s_set(d$trend_assumption, c(shared, separate), "Figure S12 specifications")
  numeric_fields <- c("n_countries", "n_total_country_clusters", "log_change",
                      "se_log", "df_satterthwaite", "percent_change",
                      "conf_low", "conf_high")
  pub_s_finite(d, numeric_fields, "Figure S12")
  regional_n <- setNames(c(9L, 10L, 13L, 7L), PUB_REGIONS)
  if (any(d$n_total_country_clusters != 39L) ||
      any(d$n_countries != regional_n[d$region]) ||
      any(d$df_satterthwaite <= 0) ||
      any(d$conf_low > d$percent_change | d$conf_high < d$percent_change)) {
    stop("Figure S12: invalid sample counts or stored CR2 inference.", call. = FALSE)
  }
  # The shared model has one proportional contrast per region and outcome.
  # Check both sex records before showing that contrast once.
  same_fields <- c("log_change", "se_log", "df_satterthwaite",
                   "percent_change", "conf_low", "conf_high")
  for (region in PUB_REGIONS) for (metric in metrics) {
    q <- d[d$region == region & d$outcome == metric &
             d$trend_assumption == shared, ]
    pub_need_n(q, 2L, "Figure S12 paired shared-trend contrasts")
    pub_s_set(q$sex, c("Female", "Male"), "Figure S12 shared-trend sexes")
    for (column in same_fields) {
      if (abs(q[[column]][1] - q[[column]][2]) >
          1e-10 + 1e-8 * max(abs(q[[column]]))) {
        stop("Figure S12: shared-sex inference fields differ.", call. = FALSE)
      }
    }
  }
  q <- d[d$trend_assumption == separate |
           (d$trend_assumption == shared & d$sex == "Female"), ]
  pub_need_n(q, 36L, "Figure S12 displayed contrasts")
  q$specification <- ifelse(q$trend_assumption == shared, "Common sex trend",
                            as.character(q$sex))
  q$specification <- factor(q$specification,
                            levels = c("Common sex trend", "Female", "Male"))
  offsets <- c("Common sex trend" = -0.17, "Female" = 0, "Male" = 0.17)
  q$y_position <- match(q$region, PUB_REGIONS) +
    offsets[as.character(q$specification)]
  q$panel <- factor(q$outcome, levels = metrics,
                    labels = c("YLL rate", "YLD rate", "YLL:YLD ratio"))
  p <- ggplot2::ggplot(q, ggplot2::aes(percent_change, y_position,
                                      colour = specification)) +
    ggplot2::geom_vline(xintercept = 0, colour = "#888888",
                        linetype = "dashed", linewidth = 0.45) +
    ggplot2::geom_segment(ggplot2::aes(x = conf_low, xend = conf_high,
                                     yend = y_position), linewidth = 0.55) +
    ggplot2::geom_point(size = 2.3) +
    ggplot2::scale_colour_manual(
      values = c("Common sex trend" = "#F8766D",
                 "Female" = "#00BA38", "Male" = "#619CFF"),
      name = NULL) +
    ggplot2::scale_y_continuous(breaks = seq_along(PUB_REGIONS),
                               labels = PUB_REGIONS,
                               limits = c(0.6, 4.4)) +
    ggplot2::scale_x_continuous(labels = pub_s_axis_labels) +
    ggplot2::facet_wrap(~ panel, nrow = 1L, scales = "free_x") +
    ggplot2::labs(x = "Smoothed change, 2000-2022 (%)", y = NULL) +
    pub_theme(10) +
    ggplot2::theme(legend.position = "bottom")
  pub_result(p, 11.0, 5.0)
}

pub_figure_s13 <- function(ctx) {
  d <- pub_read(ctx, "external_comparison_pairs.csv",
                c("source_pair", "metric", "iso3", "country", "region",
                  "gbd_rate", "external_rate", "year"))
  predictions <- pub_read(ctx, "external_comparison_prediction.csv",
                          c("source_pair", "metric", "gbd_rate", "fitted"))
  metrics <- c("Incidence", "Mortality", "Prevalence")
  expected_n <- c(39L, 39L, 30L)
  expected_year <- c(2022L, 2022L, 2020L)
  sources <- c("GLOBOCAN", "GLOBOCAN", "ECIS")
  pub_s_set(d$metric, metrics, "Figure S13 outcomes")
  pub_s_set(predictions$metric, metrics, "Figure S13 fitted-line outcomes")
  pub_s_keys(d, c("metric", "iso3"), "Figure S13 paired countries")
  pub_s_keys(predictions, c("metric", "gbd_rate"), "Figure S13 prediction grid")
  pub_s_finite(d, c("gbd_rate", "external_rate", "year"), "Figure S13 pairs")
  pub_s_finite(predictions, c("gbd_rate", "fitted"), "Figure S13 fitted lines")
  d <- pub_s_regions(d, "Figure S13")
  plots <- lapply(seq_along(metrics), function(i) {
    q <- d[d$metric == metrics[i], ]
    prediction <- predictions[predictions$metric == metrics[i], ]
    pub_need_n(q, expected_n[i], paste("Figure S13", metrics[i], "countries"))
    if (nrow(prediction) < 2L ||
        any(q$year != expected_year[i]) ||
        any(q$source_pair != paste("GBD vs", sources[i])) ||
        any(prediction$source_pair != paste("GBD vs", sources[i])) ||
        any(q$gbd_rate < 0 | q$external_rate < 0) ||
        (metrics[i] == "Prevalence" && "GBR" %in% q$iso3)) {
      stop("Figure S13: incorrect year, source, panel or fitted-line data.",
           call. = FALSE)
    }
    prediction <- prediction[order(prediction$gbd_rate), ]
    p <- ggplot2::ggplot(q, ggplot2::aes(gbd_rate, external_rate, colour = region))
    if (metrics[i] == "Prevalence") {
      # Final Figure S13C retains the original R plot's geom_smooth(method="lm",
      # se=TRUE) band: a pointwise 95% ordinary-OLS fitted-mean interval.
      # Recover its coefficients from the stored line, verify them against the
      # observed pairs, and derive the band algebraically. The stored fitted
      # line is not replaced. This interval does not propagate source uncertainty.
      x <- q$gbd_rate
      y <- q$external_rate
      grid_x <- prediction$gbd_rate
      if (length(unique(x)) < 2L || diff(range(grid_x)) <= 0) {
        stop("Figure S13C: insufficient variation for the stored linear fit.",
             call. = FALSE)
      }
      slope <- (tail(prediction$fitted, 1L) - prediction$fitted[1L]) /
        (tail(grid_x, 1L) - grid_x[1L])
      coefficients <- c(prediction$fitted[1L] - slope * grid_x[1L], slope)
      design <- cbind(1, x)
      grid_design <- cbind(1, grid_x)
      bread <- solve(crossprod(design))
      coefficient_check <- drop(bread %*% crossprod(design, y))
      reconstructed_line <- drop(grid_design %*% coefficients)
      if (any(abs(coefficients - coefficient_check) >
              1e-8 + 1e-8 * abs(coefficient_check)) ||
          any(abs(reconstructed_line - prediction$fitted) >
              1e-8 + 1e-8 * abs(prediction$fitted))) {
        stop("Figure S13C: stored fitted line differs from its paired-country OLS fit.",
             call. = FALSE)
      }
      residual_df <- nrow(q) - ncol(design)
      sigma_squared <- sum((y - drop(design %*% coefficients))^2) / residual_df
      mean_variance <- sigma_squared *
        rowSums((grid_design %*% bread) * grid_design)
      if (any(!is.finite(mean_variance)) || any(mean_variance < -1e-12)) {
        stop("Figure S13C: invalid fitted-mean variance.", call. = FALSE)
      }
      half_width <- stats::qt(0.975, residual_df) * sqrt(pmax(mean_variance, 0))
      prediction$conf_low <- prediction$fitted - half_width
      prediction$conf_high <- prediction$fitted + half_width
      band_record <- prediction
      band_record$residual_df <- residual_df
      band_record$method <- paste(
        "Pointwise 95% ordinary-OLS fitted-mean interval;",
        "coefficients recovered from and checked against the stored line;",
        "conditional on source point estimates")
      if (is.null(ctx$extra_data)) ctx$extra_data <- list()
      ctx$extra_data[["Figure_S13_prevalence_band"]] <- band_record
      p <- p + ggplot2::geom_ribbon(
        data = prediction,
        ggplot2::aes(x = gbd_rate, ymin = conf_low, ymax = conf_high),
        inherit.aes = FALSE, fill = "#BFBFBF", alpha = 0.25)
    }
    p +
      ggplot2::geom_line(data = prediction,
                         ggplot2::aes(x = gbd_rate, y = fitted),
                         inherit.aes = FALSE, colour = "#555555",
                         linewidth = 0.7) +
      ggplot2::geom_point(size = 2.3) +
      ggrepel::geom_text_repel(ggplot2::aes(label = country),
                              size = 2.7, seed = 130L + i,
                              max.overlaps = Inf, min.segment.length = 0,
                              box.padding = 0.22, show.legend = FALSE) +
      pub_region_colour() +
      ggplot2::scale_x_continuous(labels = pub_s_axis_labels,
                                 expand = ggplot2::expansion(mult = 0.08)) +
      ggplot2::scale_y_continuous(labels = pub_s_axis_labels,
                                 expand = ggplot2::expansion(mult = 0.10)) +
      ggplot2::labs(
        title = paste(LETTERS[i], metrics[i]),
        x = paste("GBD", tolower(metrics[i]), "rate per 100 000"),
        y = paste(sources[i], tolower(metrics[i]), "ASR per 100 000")) +
      pub_theme(10)
  })
  pub_result(pub_s_stack(plots), 8.5, 15.5)
}


# Captions follow the final manuscript files supplied on 8 December 2026.
# Typographical corrections and the S13C band description are explicit presentation edits.
PUB_FIGURE_CAPTIONS <- list(
  Figure_1 = list(title = "Country-level changes in fatal and non-fatal multiple myeloma burden, 2000-2022",
    legend = "Each point represents one of the 39 countries. Percentage changes in age-standardised YLL and YLD rates are shown on the horizontal and vertical axes. Dashed horizontal and vertical lines represent no change, the diagonal indicates equal proportional changes in YLL and YLD, corresponding to an unchanged YLL:YLD ratio. The inset enlarges the cluster near zero. YLL decreased with a concomitant YLD increase in 20 countries, both components increased in 16 and both decreased in 3. GBD= Global Burden of Disease; YLL=Years of Life Lost; YLD=Years Lived with Disability."),
  Figure_2 = list(title = "European and regional trajectories of multiple myeloma burden, 2000-2022",
    legend = "A) Annual age-standardised YLL rates, B) Age-standardised YLD rates and C) Mean country-level YLL:YLD ratios for 39 European countries grouped geographically in Eastern (n=9), Northern (n=10), Southern (n=13) and Western (n=7). Each country received equal weight within its region. D) Changes in YLL and YLD rates and YLD shares of DALYs for pancreatic cancer, multiple myeloma and chronic myeloid leukaemia in a common 38-country panel. Romania was excluded because comparator estimates were unavailable. Arrows indicate the direction of change, and percentages compare equal-country mean component rates in 2000 and 2022. Country ratios were calculated before averaging. Rates expressed per 100 000 population. GBD= Global Burden of Disease; YLL=Years of Life Lost; YLD=Years Lived with Disability."),
  Figure_3 = list(title = "Health expenditure and multiple myeloma burden patterns and composition",
    legend = "A) Country patterns defined by changes in age-standardised YLL and YLD rates from 2000 to 2022, with fixed tertiles of expenditure in 2000 (Montenegro excluded). Bar segments show percentages within each group; numbers indicate country counts. B) Country YLL:YLD ratios and expenditure in 2022, with a logarithmic expenditure axis. Pearson uses natural-log expenditure, Spearman rho uses ranks. The line shows unadjusted regression of the ratio on natural-log expenditure, shading shows a 95% HC3 t-based CI for the fitted mean. C) Percentage differences in fitted geometric means per doubling of expenditure from separate region-adjusted models of log-transformed age-standardised YLL and YLD rates and YLL:YLD ratio. Squares show estimates, bars show 95% HC3 t-based CIs, the dashed vertical line indicates zero difference. GBD= Global Burden of Disease; YLL=Years of Life Lost; YLD=Years Lived with Disability."),
  Figure_4 = list(title = "Five-to-ten year prevalence after C90 Diagnosis in five Nordic countries, 2000-2022",
    legend = "NORDCAN release 9.6 estimates for ICD-10 C90 in Denmark, Finland, Iceland, Norway and Sweden. All ages and both sexes combined. A) Counts of people alive five to ten years after diagnosis. B) Corresponding prevalence rates per 100 000 population, standardised to the 2013 European Standard Population. Five-to-ten year counts and rates are calculated as cumulative ten-year minus cumulative five-year prevalence at each year end (31 December)."),
  Figure_S1 = list(title = "Country-level multiple myeloma YLL:YLD ratios in 2000 and 2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 European countries were used to calculate country-level ratios from age- standardised YLL and YLD rates. Open circles show country-level YLL:YLD ratios in 2000, and filled circles show the corresponding ratios in 2022. Countries are grouped by region and ordered within each region by the 2022 ratio. Ratios were calculated from age-standardised YLL and YLD rates for both sexes combined."),
  Figure_S2 = list(title = "Between-country variation in multiple myeloma burden in Europe, 2000-2022",
    legend = "Annual interquartile ranges (solid lines) and standard deviations (dashed lines) of age-standardised years lived with disability (YLD) rates, years of life lost (YLL) rates and YLL:YLD ratios, shown from top to bottom. Calculations use Global Burden of Disease Study 2023 estimates for both sexes combined from 39 countries. Dispersion in YLD and YLL rates is expressed per 100 000 population; dispersion in the ratio is dimensionless. IQR=interquartile range; SD=standard deviation."),
  Figure_S3 = list(title = "Fatal and non-fatal burden of multiple myeloma, chronic myeloid leukaemia and pancreatic cancer in Europe, 2000-2022",
    legend = "Annual mean age-standardised rates of years of life lost (YLL; dashed lines) and years lived with disability (YLD; solid lines), calculated from Global Burden of Disease Study 2023 estimates for both sexes combined. Each country receives equal weight. All three disease comparisons include the same 38 countries; Romania is excluded because its comparator estimates were unavailable. Rates are expressed per 100 000 population."),
  Figure_S4 = list(title = "Multiple myeloma burden trajectories by health-expenditure group defined over 2000-2022",
    legend = "Annual equal-country mean age-standardised incidence, years of life lost (YLL), and years lived with disability (YLD) rates, shown from left to right. Groups were defined by tertiles of mean observed purchasing-power-parity-adjusted current health expenditure per capita over 2000-2022. 37 countries were included with expenditure observations in all 23 years; Montenegro and Ukraine are excluded. n=13 lower-expenditure; n= 12 for middle-expenditure; n=12 for higher-expenditure. Rates are per 100 000 population and use Global Burden of Disease 2023 estimates for both sexes combined. Expenditure data are from the World Bank."),
  Figure_S5 = list(title = "Influence of individual countries on the health-expenditure association with multiple myeloma burden in 2022",
    legend = "A) Cook's distance versus leverage for the region-adjusted regression of the original-scale YLL:YLD ratio on ln expenditure. B) Coefficients after omitting each of the 38 countries in turn (n=37 per model). Bars show 95% HC3 t-based confidence intervals with 32 residual degrees of freedom. Coefficients are ratio-point differences per unit increase in ln expenditure; multiplying estimates and interval limits by ln(2) gives differences per doubling. The dashed line marks zero. Intervals are conditional on GBD point estimates."),
  Figure_S6 = list(title = "Five-to-ten-year prevalence as a share of ten-year prevalence in five Nordic countries, 2000-2022",
    legend = "NORDCAN release 9.6 estimates for ICD-10 C90 in Denmark, Finland, Iceland, Norway and Sweden, covering all ages and both sexes combined. A) Counts of people alive five to ten years after diagnosis. B) Corresponding prevalence rates per 100 000 population, standardised to the European 2013 population. C) Five-to-ten-year prevalence as a percentage of cumulative ten-year prevalence. Five-to-ten-year counts and age-standardised rates were calculated by subtracting cumulative five-year from cumulative ten-year prevalence at each year-end (31 December). Shares were calculated from counts, using cumulative ten-year prevalence as the denominator. Vertical scales differ between countries."),
  Figure_S7 = list(title = "Multiple myeloma YLL and YLD trajectories under alternative population weights, 2000-2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 countries are summarised as annual means of national age-standardised rates. A) YLL rates. B) YLD rates. Rates are per 100 000 population. Population data are from the World Bank. Population- weighted series are weighted means of national age-standardised rates."),
  Figure_S8 = list(title = "Multiple myeloma burden composition under alternative population weights, 2000-2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 countries are shown under three weighting schemes. A) Mean country- level YLD share of DALYs, expressed as a percentage. B) Mean country-level YLL:YLD ratio. Shares and ratios were calculated from each country's age-standardised component rates before averaging. Solid lines use equal-country weights; long-dashed lines use each year's national population; short-dashed lines use national populations fixed at their 2000 values. Population data are from the World Bank. A"),
  Figure_S9 = list(title = "Sex-specific trajectories of multiple myeloma YLL and YLD in Europe, 2000-2022",
    legend = "A) Annual mean age-standardised years of life lost (YLL) rates and B) years lived with disability (YLD) rates for males (solid lines) and females (dashed lines). Each series is a mean of sex-specific Global Burden of Disease Study 2023 estimates from the same 39 countries, with equal weight for each country. Rates are per 100 000 population."),
  Figure_S10 = list(title = "Country-exclusion sensitivity of European multiple myeloma burden changes, 2000-2022",
    legend = "GBD 2023 estimates for both sexes combined in 39 countries were used to calculate 2000-2022 endpoint changes. A) Equal- country mean age-standardised YLL rates. B) Corresponding YLD rates. C) Mean country-level YLL:YLD ratios, calculated before averaging. Each point shows the percentage change after omitting the country named on the shared vertical axis (n=38). Colours and symbols identify the omitted country's region. Dashed vertical lines show the full 39-country estimates. The spread of estimates describes country-deletion sensitivity, not a confidence interval."),
  Figure_S11 = list(title = "Annualised changes in multiple myeloma burden over alternative study periods",
    legend = "Annualised percentage changes in age-standardised prevalence, years lived with disability and years of life lost, shown from left to right. Comparisons cover 2000-2019, 2000-2022 and 2019-2022 and use Global Burden of Disease Study 2023 estimates for both sexes combined from the same 39 European countries. Salmon points represent equal-country means; turquoise points represent means weighted by annual World Bank national populations. Annualised changes are calculated from the ratio of the final to initial summary value over 19, 22 and three elapsed years, respectively. Horizontal reference lines indicate no change."),
  Figure_S12 = list(title = "Regional changes in multiple myeloma burden estimated using country-clustered longitudinal models, 2000-2022",
    legend = "Estimated percentage changes in years of life lost (YLL), years lived with disability (YLD) and the YLL:YLD ratio, shown from left to right. Models use sex-specific Global Burden of Disease Study 2023 estimates from 39 countries, country-sex fixed intercepts, and regional natural cubic splines with three degrees of freedom. Red points show estimates from the model with a shared female and male trend within each region. Green and blue points show female and male estimates from the model allowing separate sex-specific regional trends. Horizontal bars are pointwise 95% confidence intervals calculated using country-clustered CR2 covariance estimates and Satterthwaite degrees of freedom. Vertical dashed lines indicate no change. Percentage changes are derived from fitted log-scale endpoint contrasts; intervals do not incorporate uncertainty in the underlying GBD estimates."),
  Figure_S13 = list(title = "Cross-source comparisons of multiple myeloma incidence, mortality and prevalence",
    legend = "A) GLOBOCAN incidence in 2022 (39 countries). B) GLOBOCAN mortality in 2022 (39 countries). C) ECIS/EUROCARE-6 complete prevalence in 2020 (30 countries with directly reported national age-standardised rates). Rates are per 100 000 population, with GBD on the horizontal axis and the external source on the vertical axis. Each point represents a country; colours identify geographical regions. Solid lines show descriptive linear fits. Rates retain each source's age-standardisation. Correlations quantify cross-country association and do not assess numerical agreement. In panel C, shading shows the ordinary-OLS 95% confidence interval for the fitted mean, conditional on the source point estimates; it does not propagate source-estimate uncertainty.")
)


# Export vector figures and native editable Word tables.

pub_export_figure <- function(result, identifier, output_dir) {
  stem <- file.path(output_dir, "figures", identifier)
  pdf_device <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
  pdf_args <- list(filename = paste0(stem, ".pdf"), plot = result$plot,
    width = result$width, height = result$height, units = "in", bg = "white", device = pdf_device)
  if (!capabilities("cairo")) pdf_args$useDingbats <- FALSE
  do.call(ggplot2::ggsave, pdf_args)
  ggplot2::ggsave(paste0(stem, ".svg"), plot = result$plot, device = svglite::svglite,
    width = result$width, height = result$height, units = "in", bg = "white")
  ggplot2::ggsave(paste0(stem, ".png"), plot = result$plot, device = grDevices::png,
    width = result$width, height = result$height, units = "in", dpi = 320, bg = "white")
}

pub_word_section <- function(landscape = FALSE) {
  officer::prop_section(
    page_size = officer::page_size(orient = if (landscape) "landscape" else "portrait",
                                   width = 8.2677, height = 11.6929),
    page_margins = officer::page_mar(top = 0.55, bottom = 0.55, left = 0.55, right = 0.55),
    type = "nextPage"
  )
}

pub_flextable <- function(table) {
  display <- table$display
  # The builders specify display precision. Preserve their text exactly, including
  # calendar years, instead of allowing Word's table formatter to group digits.
  display[] <- lapply(display, function(x) if (is.numeric(x)) as.character(x) else x)
  ft <- flextable::flextable(display)
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::font(ft, fontname = "Arial", part = "all")
  ft <- flextable::fontsize(ft, size = table$fontsize, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "left", part = "all")
  ft <- flextable::valign(ft, valign = "center", part = "all")
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2,
                          padding.left = 3, padding.right = 3, part = "all")
  # Numeric display strings retain explicit signs, units and confidence limits.
  numeric_display <- vapply(table$display, function(x) {
    value <- trimws(as.character(x)); value <- value[!is.na(value) & nzchar(value)]
    length(value) > 0L && all(grepl("^[+<>=-]?[0-9]|^(NA|NR)$", value))
  }, logical(1))
  if (any(numeric_display)) ft <- flextable::align(ft, j = which(numeric_display), align = "right", part = "all")
  if (!is.null(table$bold_cells) && nrow(table$bold_cells)) {
    for (i in seq_len(nrow(table$bold_cells))) {
      ft <- flextable::bold(ft, i = table$bold_cells$row[i], j = table$bold_cells$column[i], part = "body")
    }
  }
  ft <- flextable::autofit(ft)
  flextable::set_table_properties(ft, layout = "autofit", width = 1, align = "center",
    opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = TRUE),
    word_title = table$identifier, word_description = table$identifier)
}

pub_add_table_to_word <- function(doc, table, ft) {
  heading <- paste0(gsub("_", " ", table$identifier), ". ", table$title)
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(heading, officer::fp_text(font.family = "Arial", font.size = 11, bold = TRUE)),
    fp_p = officer::fp_par(keep_with_next = TRUE, padding.bottom = 5)))
  doc <- flextable::body_add_flextable(doc, ft, align = "center")
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(table$legend, officer::fp_text(font.family = "Arial", font.size = 8)),
    fp_p = officer::fp_par(padding.top = 5)))
}

pub_export_tables <- function(tables, output_dir) {
  combined <- officer::read_docx()
  for (i in seq_along(tables)) {
    table <- tables[[i]]
    stem <- file.path(output_dir, "tables", table$identifier)
    utils::write.csv(table$numeric, paste0(stem, ".csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    utils::write.csv(table$display, paste0(stem, "_display.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    ft <- pub_flextable(table)
    section <- pub_word_section(table$landscape)
    individual <- officer::body_set_default_section(officer::read_docx(), section)
    individual <- pub_add_table_to_word(individual, table, ft)
    print(individual, target = paste0(stem, ".docx"))
    combined <- pub_add_table_to_word(combined, table, ft)
    if (i < length(tables)) {
      combined <- officer::body_end_block_section(combined, officer::block_section(section))
    } else combined <- officer::body_set_default_section(combined, section)
    message(table$identifier, ": rendered")
  }
  print(combined, target = file.path(output_dir, "Publication_Tables.docx"))
  invisible(tables)
}

pub_render_all <- function(input_dir, output_dir) {
  ctx <- new.env(parent = emptyenv())
  ctx$input_dir <- input_dir
  ctx$used <- list()
  ctx$extra_data <- list()
  ctx$checks <- list()
  dir.create(file.path(output_dir, "figures"))
  dir.create(file.path(output_dir, "tables"))
  figures <- c(list(Figure_1 = pub_figure_1, Figure_2 = pub_figure_2,
                   Figure_3 = pub_figure_3, Figure_4 = pub_figure_4),
    setNames(lapply(1:13, function(i) get(paste0("pub_figure_s", i))), paste0("Figure_S", 1:13)))
  table_functions <- c(list(Table_1 = pub_table_1),
    setNames(lapply(1:15, function(i) get(paste0("pub_table_s", i))), paste0("Table_S", 1:15)))
  for (identifier in names(figures)) {
    result <- figures[[identifier]](ctx)
    pub_export_figure(result, identifier, output_dir)
    message(identifier, ": rendered")
  }
  tables <- lapply(table_functions, function(builder) builder(ctx))
  pub_export_tables(tables, output_dir)
  legends <- c("# Publication legends", "")
  for (identifier in names(PUB_FIGURE_CAPTIONS)) {
    caption <- PUB_FIGURE_CAPTIONS[[identifier]]
    legends <- c(legends, paste0("## ", gsub("_", " ", identifier), ". ", caption$title), "", caption$legend, "")
  }
  for (table in tables) {
    legends <- c(legends, paste0("## ", gsub("_", " ", table$identifier), ". ", table$title), "", table$legend, "")
  }
  writeLines(enc2utf8(legends), file.path(output_dir, "Publication_Legends.md"), useBytes = TRUE)
  if (length(ctx$extra_data)) {
    dir.create(file.path(output_dir, "plot_data"))
    for (name in names(ctx$extra_data)) {
      if (basename(name) != name) stop("Invalid supplementary plot-data name.", call. = FALSE)
      utils::write.csv(ctx$extra_data[[name]], file.path(output_dir, "plot_data", paste0(name, ".csv")),
                        row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
  }
  inputs <- data.frame(file = names(ctx$used), md5 = unlist(ctx$used, use.names = FALSE))
  current <- unname(tools::md5sum(file.path(input_dir, inputs$file)))
  if (!identical(current, inputs$md5)) stop("An analysis input changed during rendering.", call. = FALSE)
  utils::write.csv(inputs, file.path(output_dir, "render_inputs.csv"), row.names = FALSE)
  writeLines(capture.output(utils::sessionInfo()), file.path(output_dir, "session_info.txt"))
  files <- list.files(output_dir, recursive = TRUE, full.names = TRUE)
  if (any(file.info(files)$size <= 0)) stop("An empty publication output was created.", call. = FALSE)
  manifest <- data.frame(file = substring(files, nchar(output_dir) + 2L),
                         md5 = unname(tools::md5sum(files)), stringsAsFactors = FALSE)
  utils::write.csv(manifest, file.path(output_dir, "render_manifest.csv"), row.names = FALSE)
  message("Figures: 17/17; tables: 16/16. Rendering completed.")
  invisible(list(figures = 17L, tables = 16L, inputs = inputs))
}

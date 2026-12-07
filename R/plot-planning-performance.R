plot_planning_performance <- function(x, type, metric, x_axis, target, contrast,
                                      palette = c("okabe_ito", "viridis", "monochrome"),
                                      base_size = 11) {
  palette <- match.arg(palette)
  if (!is.null(target) && (!is.numeric(target) || length(target) != 1L || !is.finite(target) || target < 0 ||
      (type == "availability" && target > 1))) {
    stop("`target` must be a nonnegative finite scalar (at most 1 for availability).", call. = FALSE)
  }
  info <- x$comparison$overview
  s <- x$summary

  if (metric %in% c("contrast_width", "contrast_half_width")) {
    ci <- summary(x, type = "contrasts")
    ids <- unique(ci$Contrast)
    if (is.null(contrast)) {
      if (length(ids) != 1L) stop("Choose one `contrast` for this plot.", call. = FALSE)
      contrast <- ids
    }
    if (!is.character(contrast) || length(contrast) != 1L || !contrast %in% ids)
      stop("Unknown `contrast`.", call. = FALSE)
    ci <- ci[ci$Contrast == contrast, ]
    d <- data.frame(
      Design = ci$Design, Value = ci$MeanWidth, MCSE = ci$WidthMCSE,
      PlannedReplicates = ci$Planned, EvaluatedReplicates = ci$Provided,
      Available = ci$Provided, Planned = ci$Planned, stringsAsFactors = FALSE
    )
    half <- metric == "contrast_half_width"
    if (half) d[c("Value","MCSE")] <- d[c("Value","MCSE")] / 2
    ylabel <- paste("Mean interval", if (half) "half-width" else "width", "for", contrast, "(logits)")
    available_label <- "Contrast interval availability"
  } else if (metric %in% c("person_r2", "scale_ratio")) {
    if (!is.null(contrast)) stop("`contrast` applies only to contrast interval metrics.", call. = FALSE)
    runs <- x$replicates
    col_nm <- if (metric == "person_r2") "PersonR2" else "ScaleRatio"
    if (!col_nm %in% names(runs)) stop("Metric '", metric, "' is not stored in this simulation.", call. = FALSE)
    rows <- lapply(s$Design, function(dn) {
      r <- runs[runs$Design == dn, , drop = FALSE]
      val <- r[[col_nm]]
      ok <- is.finite(val)
      data.frame(
        Design = dn, Value = finite_mean(val), MCSE = mcse(val),
        PlannedReplicates = nrow(r), EvaluatedReplicates = sum(ok),
        Available = sum(ok), Planned = nrow(r), stringsAsFactors = FALSE
      )
    })
    d <- do.call(rbind, rows)
    ylabel <- if (metric == "person_r2") "Person reliability (true-score r^2)" else "Structural scale ratio (1.0 = unbiased)"
    available_label <- if (metric == "person_r2") "Person r^2 availability" else "Scale ratio availability"
  } else {
    if (!is.null(contrast)) stop("`contrast` applies only to contrast interval metrics.", call. = FALSE)
    id <- switch(metric, person = "person_all", fair = "fair_all", rater = "rater_panel",
                 person_available = "person_available", fair_available = "fair_available")
    t <- summary(x, type = "targets"); t <- t[t$Target == id, ]
    if (!nrow(t)) stop("This evaluation target is not stored in the result.", call. = FALSE)
    d <- data.frame(
      Design = t$Design, Value = t$MeanRMSE, MCSE = t$MCSE,
      PlannedReplicates = t$PlannedReplicates, EvaluatedReplicates = t$EvaluatedReplicates,
      Available = t$AvailableEstimates, Planned = t$PlannedEstimates, stringsAsFactors = FALSE
    )
    d$ContributingEstimates <- t$ContributingEstimates
    ylabel <- switch(
      metric,
      person = "Person RMSE (logits)",
      fair = "Fair Average RMSE (rating units)",
      rater = "Rater severity RMSE (logits)",
      person_available = "Available-person RMSE (logits)",
      fair_available = "Available-person Fair Average RMSE (rating units)"
    )
    available_label <- switch(
      metric,
      person = "Person score availability",
      fair = "Fair Average availability",
      rater = "Rater estimate availability",
      person_available = "Person score availability",
      fair_available = "Fair Average availability"
    )
  }

  d$Target <- metric
  d$Contrast <- if (metric %in% c("contrast_width", "contrast_half_width")) contrast else NA_character_
  m_idx <- match(d$Design, info$Design)
  d$RatingCells <- info$RatingCells[m_idx]
  has_estimator <- "Estimator" %in% names(info) && length(unique(info$Estimator)) > 1L
  if (has_estimator) {
    d$Estimator <- factor(info$Estimator[m_idx], levels = unique(info$Estimator))
    d$BaseDesign <- info$BaseDesign[m_idx]
  }
  d$Availability <- ifelse(d$Planned > 0, d$Available / d$Planned, NA_real_)
  if (type == "availability") {
    d$Value <- d$Availability; d$MCSE <- NA_real_; ylabel <- available_label
  }
  d$Lower <- pmax(0, d$Value - 1.96 * d$MCSE)
  if (metric == "person_r2") d$Upper <- pmin(1, d$Value + 1.96 * d$MCSE) else d$Upper <- d$Value + 1.96 * d$MCSE
  d$State <- ifelse(is.finite(d$Value), "available", "unavailable")

  if (x_axis == "rating_cells") {
    dup_cells <- if (has_estimator) {
      any(vapply(split(d$RatingCells, d$Estimator), anyDuplicated, integer(1)) > 0L)
    } else {
      anyDuplicated(d$RatingCells) > 0L
    }
    if (dup_cells) stop("Equal-workload candidates need x_axis = 'design'.", call. = FALSE)
    d <- d[order(d$RatingCells), ]
    d$Axis <- d$RatingCells
    xlabel <- "Planned criterion ratings"
  } else {
    d$Axis <- factor(d$Design, levels = info$Design)
    xlabel <- "Assignment design"
  }

  cap_width <- if (x_axis == "design") .15 else {
    rng <- diff(range(d$RatingCells))
    if (rng > 0) .025 * rng else .15
  }

  if (has_estimator) {
    est_lvls <- levels(d$Estimator)
    cols <- stats::setNames(mfrmplanr_palette(length(est_lvls), palette), est_lvls)
    shapes <- stats::setNames(c(16L, 17L, 15L, 18L)[seq_along(est_lvls)], est_lvls)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Axis, y = Value, colour = Estimator, shape = Estimator, group = Estimator))
    if (!is.null(target)) p <- p + ggplot2::geom_hline(yintercept = target, linetype = 2, colour = "#666666")
    if (x_axis == "rating_cells") p <- p + ggplot2::geom_line(linewidth = 0.65, alpha = 0.8, na.rm = TRUE)
    if (type == "precision") {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = Lower, ymax = Upper),
                                      width = cap_width, na.rm = TRUE)
    }
    p <- p + ggplot2::geom_point(size = 2.4, na.rm = TRUE) +
      ggplot2::scale_colour_manual(values = cols, drop = FALSE) +
      ggplot2::scale_shape_manual(values = shapes, drop = FALSE)
  } else {
    accent <- mfrmplanr_palette(1L, palette)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Axis, y = Value))
    if (!is.null(target)) p <- p + ggplot2::geom_hline(yintercept = target, linetype = 2, colour = "#666666")
    if (type == "precision") {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = Lower, ymax = Upper),
                                      width = cap_width, colour = accent, na.rm = TRUE)
    }
    p <- p + ggplot2::geom_point(colour = accent, size = 2.2, na.rm = TRUE)
  }

  p <- p +
    ggplot2::geom_text(
      data = d[d$State == "unavailable", , drop = FALSE],
      ggplot2::aes(x = Axis), y = 0, label = "Unavailable",
      inherit.aes = FALSE, vjust = -.5, size = 3
    ) +
    ggplot2::labs(x = xlabel, y = ylabel) +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())

  if (x_axis == "rating_cells") p <- p + ggplot2::scale_x_continuous(breaks = sort(unique(d$RatingCells)))
  if (type == "availability") {
    p <- p + ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%"))
  } else {
    p <- p + ggplot2::expand_limits(y = 0)
  }

  notes <- c(
    if (type == "precision") "Bars are approximate 95% Monte Carlo intervals (mean +/- 1.96 MCSE), not person or parameter confidence intervals. Unavailable MCSEs have no bars." else "Availability uses all planned scores or intervals; no sampling confidence intervals are drawn.",
    if (metric %in% c("person_available", "fair_available"))
      "Precision uses available persons within each contributing replication. Membership can differ across runs and candidates; this is not full-population performance." else
      "Precision uses complete target sets per replication; inspect availability alongside precision. Candidate contributing sets can differ.",
    "Displayed Monte Carlo lower limits for nonnegative metrics are truncated at zero.",
    "Only evaluated candidate points are shown; no interpolation, minimum sample size or optimal design is inferred.",
    if (is.null(target)) "No performance target was specified." else paste("Dashed line: user-specified target", target),
    "Counts and evaluation states remain in plot$data. Numerical readiness is not a guarantee of calibrated coverage or diagnostic thresholds."
  )
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  p
}
utils::globalVariables(c("Axis", "Estimator"))

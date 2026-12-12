plot.mfrmplanr_simulation <- function(x, y = NULL,
                                     type = c("precision", "availability", "overview", "error", "difference", "contrasts", "coverage"),
                                     metric = c("person", "fair", "rater", "contrast_width", "contrast_half_width",
                                                "person_available", "fair_available",
                                                "person_r2", "scale_ratio"),
                                     x_axis = c("design", "rating_cells"),
                                     target = NULL, contrast = NULL,
                                     tolerance = NULL,
                                     palette = c("okabe_ito", "viridis", "monochrome"),
                                     base_size = 11,
                                     interactive = FALSE, ..., language = c("en", "ja")) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Install 'ggplot2' to plot simulation results.", call. = FALSE)
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  # Preserve abbreviations accepted before the coverage plot was added.
  if (!missing(type) && length(type) == 1L && type %in% c("c", "co")) type <- "contrasts"
  type <- match.arg(type)
  language <- match.arg(language)
  if (language == "ja" && type != "coverage")
    stop("Japanese labels are available for `type = 'coverage'`.", call. = FALSE)
  palette <- match.arg(palette)
  if (!type %in% c("precision", "availability") &&
      (!missing(metric) || !missing(x_axis) || !is.null(target))) {
    stop("`metric`, `x_axis` and `target` apply only to precision/availability plots.",
         call. = FALSE)
  }
  if (!type %in% c("precision", "availability", "contrasts", "coverage") && !is.null(contrast)) {
    stop("`contrast` requires a contrast plot or contrast interval metric.",
         call. = FALSE)
  }
  if (type != "contrasts" && !is.null(tolerance)) {
    stop("`tolerance` applies only to `type = 'contrasts'`.", call. = FALSE)
  }
  if (type %in% c("contrasts", "coverage")) {
    if (type == "contrasts" && is.null(tolerance)) tolerance <- 0.30
    tb <- select_plot_contrast(x, contrast, tolerance)
    p <- if (type == "coverage") {
      plot_contrast_coverage(tb, language, palette, base_size)
    } else {
      plot_three_zone_contrasts(x, tb, palette, base_size)
    }
    if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
    return(p)
  }
  metric <- match.arg(metric); x_axis <- match.arg(x_axis)
  if (type %in% c("precision", "availability")) {
    p <- plot_planning_performance(x, type, metric, x_axis, target, contrast,
                                   palette = palette, base_size = base_size)
    if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
    return(p)
  }
  s <- x$summary
  info <- x$comparison$overview[match(s$Design, x$comparison$overview$Design), ]
  label <- vapply(s$Design, function(id) {
    n <- range(x$comparison$audits[[id]]$examinees$Raters)
    paste0(id, "\n", if (diff(n)) paste(n, collapse = "\u2013") else n[1L],
           if (all(n == 1)) " rater / examinee" else " raters / examinee")
  }, character(1))
  anchor_names <- names(x$settings$rater_anchors)
  disconn <- vapply(s$Design, function(id) {
    !audit_is_linked_or_anchored(x$comparison$audits[[id]]$raters, anchor_names)
  }, logical(1))
  incomp <- !isTRUE(x$settings$allow_partial) & info$IncompleteAssignments != 0L
  unavailable <- ifelse(disconn & incomp, "Not evaluated: disconnected, incomplete rubric",
                        ifelse(disconn, "Not evaluated: disconnected",
                               ifelse(incomp, "Not evaluated: incomplete rubric", "Not evaluated")))
  fair <- !is.null(x$settings$reference_plan)
  notes <- c("Availability is not precision attainment. Counts include every planned replication.",
             "Rating cells measure scoring workload, not monetary cost or time.")
  if (type == "overview") {
    p <- simulation_overview_report(x, info, label, unavailable, base_size)
    if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
    return(p)
  }
  accent <- mfrmplanr_palette(1L, palette)
  {
    if (!fair) stop("Supply reference_plan when simulating for Fair Average plots.", call. = FALSE)
    steps <- x$settings$thresholds
    maximum <- x$settings$rating_min + if (is.list(steps)) length(steps[[1L]]) else length(steps)
    scale <- paste0(x$settings$rating_min, "\u2013", maximum, " point rubric")
    if (type == "error") {
      d <- data.frame(Design = s$Design, Value = s$MeanFairRMSE, MCSE = s$FairMCSE,
                      Replicates = s$FairReplicates, stringsAsFactors = FALSE)
      d$Label <- ifelse(is.finite(d$Value), paste0("n = ", d$Replicates,
        ifelse(is.finite(d$MCSE), " runs", " runs; MCSE unavailable")),
        ifelse(s$Attempted == 0L, unavailable, "No complete-score runs"))
      xlabel <- paste0("Fair Average RMSE (", scale, ")")
    } else {
      a <- x$paired_fair_rmse
      if (is.null(a) || !nrow(a)) stop("Difference plots require at least two candidates.", call. = FALSE)
      d <- data.frame(Design = a$Design, Value = a$MeanDifference, MCSE = a$MCSE,
                      Replicates = a$MatchedReplicates, stringsAsFactors = FALSE)
      d$Label <- ifelse(is.finite(d$Value), paste0("n = ", d$Replicates,
        ifelse(is.finite(d$MCSE), " matched runs", " matched runs; MCSE unavailable")),
        "No jointly complete runs")
      xlabel <- paste0("RMSE difference from ", a$Reference[1L], " (", scale, ")")
    }
    d$Design <- factor(d$Design, levels = rev(s$Design[s$Design %in% as.character(d$Design)]))
    d$Lower <- d$Value - d$MCSE
    if (type == "error") d$Lower <- pmax(0, d$Lower)
    d$Upper <- d$Value + d$MCSE
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Value, y = Design)) +
      ggplot2::geom_segment(ggplot2::aes(x = Lower, xend = Upper, yend = Design),
                            colour = accent, linewidth = .6, na.rm = TRUE) +
      ggplot2::geom_point(colour = accent, size = 2.5, na.rm = TRUE) +
      ggplot2::geom_text(ggplot2::aes(x = ifelse(is.finite(Value), Value, 0), label = Label),
                         vjust = -1, hjust = 0, size = 3.3) +
      ggplot2::expand_limits(x = 0) + ggplot2::labs(x = xlabel, y = NULL)
    if (type == "difference") p <- p + ggplot2::geom_vline(xintercept = 0, linetype = 2)
    notes <- c(notes,
      "Bars extend one Monte Carlo SE on either side of the mean. The lower limit for RMSE is truncated at zero.",
      "Negative paired differences indicate lower RMSE than the reference design.",
      "Complete-score subsets can differ between candidates; the difference plot uses jointly complete replications.",
      "The reference score averages expected ratings over explicit cells and weights; it is not necessarily FACETS Fair(M).")
  }
  p <- p + ggplot2::scale_y_discrete(labels = stats::setNames(label, s$Design), drop = FALSE) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(.03, .35))) +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}

select_plot_contrast <- function(x, contrast, tolerance = NULL) {
  tb <- summary(x, type = "contrasts", tolerance = tolerance)
  ids <- unique(tb$Contrast)
  if (is.null(contrast)) {
    if (length(ids) != 1L) stop("Choose one `contrast` for this plot.", call. = FALSE)
    contrast <- ids
  }
  if (!is.character(contrast) || length(contrast) != 1L || !contrast %in% ids) {
    stop("Unknown `contrast`.", call. = FALSE)
  }
  tb[tb$Contrast == contrast, , drop = FALSE]
}

plot_three_zone_contrasts <- function(x, tb, palette, base_size) {
  contrast <- tb$Contrast[1L]
  ci_rows <- contrast_rows_with_basis(x)
  ov <- x$comparison$overview
  has_est <- !is.null(ov) && "Estimator" %in% names(ov) && length(unique(ov$Estimator)) > 1L
  base_lvls <- if (!is.null(ov)) {
    unique(if ("BaseDesign" %in% names(ov)) ov$BaseDesign else ov$Design)
  } else unique(tb$Design)
  est_lvls <- if (has_est) unique(ov$Estimator) else as.character(x$settings$method[1L])

  m_idx <- if (!is.null(ov)) match(tb$Design, ov$Design) else seq_len(nrow(tb))
  tb$BaseDesign <- if (!is.null(ov) && "BaseDesign" %in% names(ov)) ov$BaseDesign[m_idx] else tb$Design
  tb$Estimator <- factor(
    if (!is.null(ov) && "Estimator" %in% names(ov)) ov$Estimator[m_idx] else est_lvls[1L],
    levels = est_lvls
  )
  tb$PlanFactor <- factor(tb$BaseDesign, levels = base_lvls)

  est_stats <- lapply(tb$Design, function(dn) {
    r <- ci_rows[ci_rows$Design == dn & ci_rows$Contrast == contrast, , drop = FALSE]
    ok <- provided_contrast_intervals(r)
    tr <- unique(r$Truth[is.finite(r$Truth)])
    data.frame(
      MeanEstimate = if (any(ok)) finite_mean(r$Estimate[ok]) else NA_real_,
      MeanLower = if (any(ok)) finite_mean(r$Lower[ok]) else NA_real_,
      MeanUpper = if (any(ok)) finite_mean(r$Upper[ok]) else NA_real_,
      Truth = if (length(tr) == 1L) tr else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  tb <- cbind(tb, do.call(rbind, est_stats))

  limits <- c(tb$ToleranceLower[1L], tb$ToleranceUpper[1L])
  band <- paste0("[", paste(format(limits, trim = TRUE, digits = 6), collapse = ", "), "]")
  p1_lbl <- sprintf("Three-zone decision rate (%% of planned runs, %s)", band)
  level <- format(100 * tb$Level[1L], trim = TRUE)
  p2_lbl <- sprintf("Mean contrast & %s%% CI vs %s logits", level, band)
  zone_lvls <- c("Above tolerance", "Equivalent (within tolerance)", "Hold / inconclusive", "Below tolerance")
  zone_cols <- if (palette == "monochrome") {
    stats::setNames(c("#1f2937", "#9ca3af", "#e5e7eb", "#4b5563"), zone_lvls)
  } else if (palette == "viridis") {
    stats::setNames(c("#31688E", "#35B779", "#DCE319", "#440154"), zone_lvls)
  } else {
    stats::setNames(c("#D55E00", "#009E73", "#CBD5E1", "#0072B2"), zone_lvls)
  }

  rate_df <- rbind(
    data.frame(PlanFactor = tb$PlanFactor, Estimator = tb$Estimator, Panel = p1_lbl,
               Zone = factor(zone_lvls[1L], levels = zone_lvls), Value = 100 * tb$PositiveRate,
               Lower = NA_real_, Upper = NA_real_, stringsAsFactors = FALSE),
    data.frame(PlanFactor = tb$PlanFactor, Estimator = tb$Estimator, Panel = p1_lbl,
               Zone = factor(zone_lvls[2L], levels = zone_lvls), Value = 100 * tb$EquivalenceRate,
               Lower = NA_real_, Upper = NA_real_, stringsAsFactors = FALSE),
    data.frame(PlanFactor = tb$PlanFactor, Estimator = tb$Estimator, Panel = p1_lbl,
               Zone = factor(zone_lvls[3L], levels = zone_lvls), Value = 100 * tb$HoldRate,
               Lower = NA_real_, Upper = NA_real_, stringsAsFactors = FALSE),
    data.frame(PlanFactor = tb$PlanFactor, Estimator = tb$Estimator, Panel = p1_lbl,
               Zone = factor(zone_lvls[4L], levels = zone_lvls), Value = 100 * tb$NegativeRate,
               Lower = NA_real_, Upper = NA_real_, stringsAsFactors = FALSE)
  )
  ci_df <- data.frame(
    PlanFactor = tb$PlanFactor, Estimator = tb$Estimator, Panel = p2_lbl,
    Zone = factor(NA_character_, levels = zone_lvls),
    Value = tb$MeanEstimate, Lower = tb$MeanLower, Upper = tb$MeanUpper,
    stringsAsFactors = FALSE
  )
  plot_df <- rbind(rate_df, ci_df)
  plot_df$Panel <- factor(plot_df$Panel, levels = c(p1_lbl, p2_lbl))

  ref_df <- data.frame(
    Panel = factor(rep(p2_lbl, 2L), levels = c(p1_lbl, p2_lbl)),
    Ref = limits,
    stringsAsFactors = FALSE
  )
  tr_vals <- unique(tb$Truth[is.finite(tb$Truth)])
  tr_df <- if (length(tr_vals) == 1L) {
    data.frame(Panel = factor(p2_lbl, levels = c(p1_lbl, p2_lbl)), Truth = tr_vals, stringsAsFactors = FALSE)
  } else NULL

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = PlanFactor, y = Value)) +
    ggplot2::geom_col(
      data = plot_df[plot_df$Panel == p1_lbl, , drop = FALSE],
      ggplot2::aes(fill = Zone), width = 0.62, na.rm = TRUE
    ) +
    ggplot2::geom_hline(
      data = ref_df, ggplot2::aes(yintercept = Ref),
      linetype = "dashed", colour = "#009E73", linewidth = 0.5, na.rm = TRUE
    ) +
    ggplot2::geom_errorbar(
      data = plot_df[plot_df$Panel == p2_lbl, , drop = FALSE],
      ggplot2::aes(ymin = Lower, ymax = Upper),
      width = 0.16, linewidth = 0.6, colour = "#1e293b", na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = plot_df[plot_df$Panel == p2_lbl, , drop = FALSE],
      size = 2.4, colour = "#1e293b", na.rm = TRUE
    ) +
    ggplot2::scale_fill_manual(values = zone_cols, drop = FALSE, na.translate = FALSE) +
    ggplot2::labs(x = "Assignment design", y = NULL, fill = "Decision zone") +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 16, hjust = 1),
      legend.position = "bottom"
    )
  if (!is.null(tr_df)) {
    p <- p + ggplot2::geom_hline(
      data = tr_df, ggplot2::aes(yintercept = Truth),
      linetype = "dotted", colour = "#64748b", linewidth = 0.55, na.rm = TRUE
    )
  }
  p <- if (has_est) {
    p + ggplot2::facet_grid(Panel ~ Estimator, scales = "free_y")
  } else {
    p + ggplot2::facet_wrap(~ Panel, ncol = 1L, scales = "free_y")
  }

  notes <- c(
    sprintf("Contrast %s uses a practical equivalence band of %s logits.", contrast, band),
    "Decision rates use all planned replications in the denominator (unattempted or non-provided intervals count as Hold).",
    sprintf("Lower panel displays the mean contrast estimate and mean %s%% Wald CI bounds among provided replications. Dashed lines mark the tolerance limits and the dotted line marks the generating truth (when constant).", level)
  )
  attr(p, "mfrmplanr_summary") <- tb
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  p
}

utils::globalVariables(c("Value", "Design", "Metric", "Label", "Lower", "Upper", "Estimator",
                         "PlanFactor", "Zone", "Ref", "Truth"))

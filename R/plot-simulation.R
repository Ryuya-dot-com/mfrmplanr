plot.mfrmplanr_simulation <- function(x, y = NULL,
                                     type = c("precision", "availability", "overview", "error", "difference"),
                                     metric = c("person", "fair", "rater", "contrast_width",
                                                "person_available", "fair_available",
                                                "person_r2", "scale_ratio"),
                                     x_axis = c("design", "rating_cells"),
                                     target = NULL, contrast = NULL,
                                     palette = c("okabe_ito", "viridis", "monochrome"),
                                     base_size = 11,
                                     interactive = FALSE, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Install 'ggplot2' to plot simulation results.", call. = FALSE)
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  type <- match.arg(type)
  palette <- match.arg(palette)
  if (!type %in% c("precision", "availability") &&
      (!missing(metric) || !missing(x_axis) || !is.null(target) || !is.null(contrast))) {
    stop("`metric`, `x_axis`, `target` and `contrast` apply only to precision/availability plots.",
         call. = FALSE)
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
    p <- simulation_overview_report(x, info, label, unavailable)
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
      xlabel <- paste0("Fair Average RMSE (", scale, "; lower is better)\n",
                       "Bars: \u00b11 Monte Carlo SE; complete-score runs only")
    } else {
      a <- x$paired_fair_rmse
      if (is.null(a) || !nrow(a)) stop("Difference plots require at least two candidates.", call. = FALSE)
      d <- data.frame(Design = a$Design, Value = a$MeanDifference, MCSE = a$MCSE,
                      Replicates = a$MatchedReplicates, stringsAsFactors = FALSE)
      d$Label <- ifelse(is.finite(d$Value), paste0("n = ", d$Replicates,
        ifelse(is.finite(d$MCSE), " matched runs", " matched runs; MCSE unavailable")),
        "No jointly complete runs")
      xlabel <- paste0("RMSE difference from ", a$Reference[1L], " (", scale,
                       ")\nNegative: lower error; bars: \u00b11 Monte Carlo SE")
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
      "Monte Carlo SE describes simulation error, not individual-score uncertainty or a prediction interval.",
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
utils::globalVariables(c("Value", "Design", "Metric", "Label", "Lower", "Upper", "Estimator"))

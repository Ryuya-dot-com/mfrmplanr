simulation_overview_report <- function(x, info, labels, unavailable) {
  s <- x$summary
  fair <- !is.null(x$settings$reference_plan)
  evaluated <- if (fair) s$FairEvaluatedScores else s$EvaluatedPersonScores
  complete <- if (fair) s$FairReplicates else s$Usable
  total <- s$PlannedPersonScores
  rate <- 100 * evaluated / total
  work <- sprintf("%s criterion ratings\n%s examinee-rater assignments\nAt most %s examinees per rater",
                  info$RatingCells, info$EssayAssignments, info$MaxEssaysPerRater)
  availability <- ifelse(s$Attempted == 0L, unavailable,
    sprintf("%.1f%% (%s / %s scores)\n%s scores not evaluated\nAll %s examinees: %s / %s datasets",
            rate, evaluated, total, total - evaluated, info$Examinees, complete, s$Planned))
  d <- rbind(
    data.frame(Design = s$Design, Column = 1L, Value = info$RatingCells,
               Label = work, Numerator = info$RatingCells, Denominator = NA_real_),
    data.frame(Design = s$Design, Column = 2L, Value = ifelse(s$Attempted == 0L, NA_real_, rate),
               Label = availability, Numerator = evaluated, Denominator = total))
  headings <- c("Scoring work\nper dataset", "Scores meeting evaluation checks\nacross simulated datasets")
  if (fair || "MeanPersonRMSE" %in% names(s)) {
    rmse <- if (fair) s$MeanFairRMSE else s$MeanPersonRMSE
    mc_error <- if (fair) s$FairMCSE else s$PersonMCSE
    units <- if (fair) "points" else "logits"
    error <- ifelse(is.finite(rmse),
      sprintf("%.3f %s RMSE\nBased on %s / %s complete datasets\nMonte Carlo SE: %s", rmse, units,
              complete, s$Planned,
              ifelse(is.finite(mc_error), sprintf("%.3f", mc_error), "unavailable")),
      ifelse(s$Attempted == 0L, unavailable, "Not estimable:\nno complete-score datasets"))
    d <- rbind(d, data.frame(Design = s$Design, Column = 3L, Value = rmse,
                             Label = error, Numerator = complete, Denominator = s$Planned))
    headings <- c(headings, if (fair) "Error in adjusted average\nunder a common reference plan" else
      "Error in person scores\nagainst generating truth")
  }
  d$Label <- vapply(d$Label, function(z) paste(unlist(lapply(strsplit(z, "\n")[[1L]],
      strwrap, width = 38)), collapse = "\n"), character(1))
  d$Design <- factor(d$Design, levels = rev(s$Design))
  steps <- x$settings$thresholds
  scale <- paste0(x$settings$rating_min, "-", x$settings$rating_min +
                    if (is.list(steps)) length(steps[[1L]]) else length(steps))
  panel <- if (length(unique(info$Raters)) == 1L) paste0(info$Raters[1L], " raters in each panel") else
    "rater-panel sizes differ (shown in row labels)"
  labels <- paste0(labels, "\nPanel: ", info$Raters, " raters")
  ex_label <- if (length(unique(info$Examinees)) == 1L) {
    paste0(info$Examinees[1L], " examinees")
  } else {
    paste0(paste(range(info$Examinees), collapse = "-"), " examinees")
  }
  method <- if (is.null(x$settings$method)) "not recorded" else paste(x$settings$method, collapse = "/")
  subtitle <- sprintf("%s | %s | %s criteria | %s point rubric | Method: %s\n%s simulated datasets per plan; each dataset represents a new sample, not additional recruited examinees.",
                      ex_label, panel, info$Criteria[1L], scale, method,
                      paste(unique(s$Planned), collapse = "/"))
  explanation <- c(
    "One criterion rating is one rater scoring one examinee on one criterion.",
    "Scores are counted only when calibration and category-support checks pass and the score is finite. Not evaluated is distinct from an attempted failure.",
    "The all-examinee count asks how often a complete set of results was available; the score percentage counts individuals across datasets.")
  if (!fair) explanation <- c(explanation,
    "Person RMSE averages complete-score datasets only. Monte Carlo SE describes simulation uncertainty, not a person's score interval.")
  comparisons <- character()
  if (fair) {
    explanation <- c(explanation,
      "Adjusted average (Fair Average) is the expected rubric score under the SAME specified reference plan. RMSE measures distance from its known simulated truth; lower is better, but it is not a bound on individual errors.",
      "Error averages use complete-score datasets only; their denominators differ. Monte Carlo SE describes simulation uncertainty, not a person's score interval.")
    pairs <- x$paired_fair_rmse
    if (!is.null(pairs)) for (i in seq_len(nrow(pairs))) {
      z <- pairs[i, ]
      cells <- info$RatingCells[match(c(z$Design, z$Reference), info$Design)]
      change <- 100 * (cells[1L] / cells[2L] - 1)
      cost <- if (abs(change) < 1e-10) "same number of ratings per dataset" else
        sprintf("%.1f%% %s ratings per dataset", abs(change), if (change > 0) "more" else "fewer")
      if (is.finite(z$MeanDifference)) {
        effect <- if (abs(z$MeanDifference) < 1e-12) "unchanged RMSE" else
          sprintf("RMSE %.3f points %s", abs(z$MeanDifference), if (z$MeanDifference < 0) "lower" else "higher")
        comparisons <- c(comparisons, sprintf("%s vs %s: %s; %s across %s jointly complete datasets (Monte Carlo SE: %s).",
          z$Design, z$Reference, cost, effect, z$MatchedReplicates,
          if (is.finite(z$MCSE)) sprintf("%.3f", z$MCSE) else "unavailable"))
      } else comparisons <- c(comparisons, paste0(z$Design, " vs ", z$Reference,
        ": ", cost, "; no jointly complete datasets, so no error comparison."))
    }
  }
  conclusion <- "These results do not select a preferred plan: acceptable error, monetary cost and consequences of missing scores have not been specified. Results apply to the supplied generating assumptions."
  # Interpretive text is deliberately part of this report, not hidden in attributes.
  caption <- paste(vapply(c(comparisons, explanation, conclusion), function(z)
    paste(strwrap(z, width = 135), collapse = "\n"), character(1)), collapse = "\n")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Column, y = Design)) +
    ggplot2::geom_tile(fill = "#EFF5FA", colour = "white", width = .98, height = .96) +
    ggplot2::geom_text(ggplot2::aes(label = Label), size = 3.4, lineheight = 1.1) +
    ggplot2::scale_x_continuous(breaks = seq_along(headings), labels = headings,
                               position = "top", expand = ggplot2::expansion(add = .02)) +
    ggplot2::scale_y_discrete(labels = stats::setNames(labels, s$Design), drop = FALSE,
                             expand = ggplot2::expansion(add = .5)) +
    ggplot2::labs(title = "Scoring-plan comparison", subtitle = subtitle,
                   x = NULL, y = NULL, caption = caption) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(face = "bold", colour = "#222222"),
      axis.text.y = ggplot2::element_text(colour = "#222222"),
      plot.caption = ggplot2::element_text(hjust = 0, size = 9, lineheight = 1.15),
      plot.caption.position = "plot", plot.title.position = "plot",
      plot.margin = ggplot2::margin(12, 14, 12, 14))
  attr(p, "mfrmplanr_notes") <- c(comparisons, explanation, conclusion)
  p
}
utils::globalVariables("Column")

plot.mfrmplanr_designs <- function(x, y = NULL,
                                  type = c("assignment", "shared", "workload"),
                                  design = names(x$designs)[1L],
                                  order = c("input", "component"), ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Install 'ggplot2' to plot rating designs.", call. = FALSE)
  type <- match.arg(type)
  order <- match.arg(order)
  if (!is.character(design) || length(design) != 1L || is.na(design) ||
      !design %in% names(x$designs)) stop("Select one known design name.", call. = FALSE)
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  d <- x$designs[[design]]
  audit <- x$audits[[design]]
  people <- unique(x$designs[[1L]]$Person)
  raters <- unique(unlist(lapply(x$designs, function(z) unique(z$Rater)), use.names = FALSE))
  if (order == "component") {
    people <- audit$examinees$Person[base::order(audit$examinees$Component)]
    raters <- audit$raters$Rater[base::order(audit$raters$Component)]
  }
  pairs <- unique(d[c("Person", "Rater")])
  notes <- c(paste("Design:", design),
             "Connectivity describes planned assignments, not precision or robustness to missing ratings.")
  if (type == "assignment") {
    key <- paste(match(d$Person, people), match(d$Rater, raters))
    pair_key <- paste(match(pairs$Person, people), match(pairs$Rater, raters))
    pairs$Criteria <- tabulate(match(key, pair_key), nrow(pairs))
    pairs$Rubric <- factor(ifelse(pairs$Criteria == length(unique(d$Criterion)),
                                 "Complete", "Partial"), levels = c("Complete", "Partial"))
    pairs$Person <- factor(pairs$Person, levels = rev(people))
    pairs$Rater <- factor(pairs$Rater, levels = raters)
    p <- ggplot2::ggplot(pairs, ggplot2::aes(x = Rater, y = Person, colour = Rubric, shape = Rubric)) +
      ggplot2::geom_point(size = 2, show.legend = TRUE) +
      ggplot2::scale_colour_manual(values = c(Complete = "#0072B2", Partial = "#D55E00"), drop = FALSE) +
      ggplot2::scale_shape_manual(values = c(Complete = 15, Partial = 4), drop = FALSE) +
      ggplot2::labs(x = "Rater", y = "Examinee", colour = "Rubric", shape = "Rubric")
    notes <- c(notes, "Blank cells are unassigned; partial rubric means at least one criterion is absent.")
  } else if (type == "shared") {
    # Count each examinee once per rater pair, irrespective of rubric size.
    links <- lapply(split(match(pairs$Rater, raters), pairs$Person), function(ids) {
      if (length(ids) < 2L) return(NULL)
      t(utils::combn(sort(ids), 2L))
    })
    links <- do.call(rbind, links)
    counts <- if (is.null(links)) data.frame(a = integer(), b = integer(), Shared = integer()) else
      stats::aggregate(rep(1L, nrow(links)), list(a = links[,1L], b = links[,2L]), sum)
    if (nrow(counts)) names(counts)[3L] <- "Shared"
    counts <- rbind(counts, data.frame(a = counts$b, b = counts$a, Shared = counts$Shared))
    counts$Rater <- factor(raters[counts$a], levels = raters)
    counts$Other <- factor(raters[counts$b], levels = rev(raters))
    p <- ggplot2::ggplot(counts, ggplot2::aes(x = Rater, y = Other, fill = Shared)) +
      ggplot2::geom_tile() + ggplot2::scale_fill_gradient(low = "#C6DBEF", high = "#084594") +
      ggplot2::labs(x = "Rater", y = "Rater", fill = "Shared examinees")
    notes <- c(notes, "Off-diagonal blanks mean zero shared examinees; diagonal cells are omitted.",
               "Sharing does not imply that the same criteria are assigned to both raters.")
  } else {
    counts <- audit$raters
    counts$Rater <- factor(counts$Rater, levels = raters)
    p <- ggplot2::ggplot(counts, ggplot2::aes(x = Rater, y = Essays)) +
      ggplot2::geom_col(fill = "#0072B2") + ggplot2::labs(x = "Rater", y = "Assigned examinees")
    if (!is.null(x$max_essays_per_rater)) {
      p <- p + ggplot2::geom_hline(yintercept = x$max_essays_per_rater, linetype = 2)
      notes <- c(notes, "Dashed line: maximum examinees per rater.")
    }
  }
  p <- p + ggplot2::scale_x_discrete(drop = FALSE) + ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = .5))
  if (type != "workload") p <- p + ggplot2::scale_y_discrete(drop = FALSE)
  attr(p, "mfrmplanr_notes") <- notes
  p
}
utils::globalVariables(c("Rater", "Person", "Rubric", "Other", "Shared", "Essays"))

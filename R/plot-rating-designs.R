plot.mfrmplanr_designs <- function(x, y = NULL,
                                  type = c("assignment", "shared", "workload"),
                                  design = names(x$designs)[1L],
                                  order = c("input", "component"),
                                  palette = c("okabe_ito", "viridis", "monochrome"),
                                  base_size = 11,
                                  interactive = FALSE, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Install 'ggplot2' to plot rating designs.", call. = FALSE)
  type <- match.arg(type)
  order <- match.arg(order)
  palette <- match.arg(palette)
  if (!is.character(design) || length(design) != 1L || is.na(design) ||
      !design %in% names(x$designs)) stop("Select one known design name.", call. = FALSE)
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  d <- x$designs[[design]]
  audit <- x$audits[[design]]
  people <- if (isTRUE(x$allow_varying_people)) {
    unique(d$Person)
  } else {
    unique(x$designs[[1L]]$Person)
  }
  raters <- unique(unlist(lapply(x$designs, function(z) unique(z$Rater)), use.names = FALSE))
  if (order == "component") {
    people <- audit$examinees$Person[base::order(audit$examinees$Component)]
    raters <- audit$raters$Rater[base::order(audit$raters$Component)]
  }
  pairs <- unique(d[c("Person", "Rater")])
  context_facets <- setdiff(names(d), c("Person", "Rater"))
  n_context <- if (!length(context_facets)) 1L else
    as.integer(prod(vapply(context_facets, function(f) length(unique(d[[f]])), integer(1))))

  cols2 <- mfrmplanr_palette(2L, palette)
  notes <- c(paste("Design:", design),
             "Connectivity describes planned assignments, not precision or robustness to missing ratings.")
  if (type == "assignment") {
    key <- paste(match(d$Person, people), match(d$Rater, raters))
    pair_key <- paste(match(pairs$Person, people), match(pairs$Rater, raters))
    pairs$Criteria <- tabulate(match(key, pair_key), nrow(pairs))
    pairs$Rubric <- factor(ifelse(pairs$Criteria == n_context,
                                  "Complete", "Partial"), levels = c("Complete", "Partial"))
    pairs$Person <- factor(pairs$Person, levels = rev(people))
    pairs$Rater <- factor(pairs$Rater, levels = raters)
    p <- ggplot2::ggplot(pairs, ggplot2::aes(x = Rater, y = Person, colour = Rubric, shape = Rubric)) +
      ggplot2::geom_point(size = 2, show.legend = TRUE) +
      ggplot2::scale_colour_manual(values = c(Complete = cols2[1L], Partial = cols2[2L]), drop = FALSE) +
      ggplot2::scale_shape_manual(values = c(Complete = 15, Partial = 4), drop = FALSE) +
      ggplot2::labs(x = "Rater", y = "Examinee", colour = "Rubric", shape = "Rubric")
    notes <- c(notes, "Blank cells are unassigned; partial rubric means at least one context cell is absent.")
  } else if (type == "shared") {
    links <- lapply(split(match(pairs$Rater, raters), pairs$Person), function(ids) {
      if (length(ids) < 2L) return(NULL)
      t(utils::combn(sort(ids), 2L))
    })
    links <- do.call(rbind, links)
    counts <- if (is.null(links)) data.frame(a = integer(), b = integer(), Shared = integer()) else
      stats::aggregate(rep(1L, nrow(links)), list(a = links[, 1L], b = links[, 2L]), sum)
    if (nrow(counts)) names(counts)[3L] <- "Shared"
    counts <- rbind(counts, data.frame(a = counts$b, b = counts$a, Shared = counts$Shared))
    counts$Rater <- factor(raters[counts$a], levels = raters)
    counts$Other <- factor(raters[counts$b], levels = rev(raters))
    grad_cols <- if (palette == "monochrome") c("#E0E0E0", "#222222") else
      if (palette == "viridis") c("#B5DE2B", "#31688E") else c("#C6DBEF", "#084594")
    p <- ggplot2::ggplot(counts, ggplot2::aes(x = Rater, y = Other, fill = Shared)) +
      ggplot2::geom_tile() +
      ggplot2::scale_fill_gradient(low = grad_cols[1L], high = grad_cols[2L]) +
      ggplot2::labs(x = "Rater", y = "Rater", fill = "Shared examinees")
    notes <- c(notes, "Off-diagonal blanks mean zero shared examinees; diagonal cells are omitted.",
               "Sharing does not imply that the same context cells are assigned to both raters.")
  } else {
    counts <- audit$raters
    counts$Rater <- factor(counts$Rater, levels = raters)
    p <- ggplot2::ggplot(counts, ggplot2::aes(x = Rater, y = Essays)) +
      ggplot2::geom_col(fill = cols2[1L]) +
      ggplot2::labs(x = "Rater", y = "Assigned examinees")
    if (!is.null(x$max_essays_per_rater)) {
      p <- p + ggplot2::geom_hline(yintercept = x$max_essays_per_rater, linetype = 2)
      notes <- c(notes, "Dashed line: maximum examinees per rater.")
    }
  }
  p <- p + ggplot2::scale_x_discrete(drop = FALSE) + ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = .5))
  if (type != "workload") p <- p + ggplot2::scale_y_discrete(drop = FALSE)
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}
utils::globalVariables(c("Rater", "Person", "Rubric", "Other", "Shared", "Essays"))

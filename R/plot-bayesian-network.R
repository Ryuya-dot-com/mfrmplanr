compute_dag_layout <- function(nodes, edges) {
  depth <- stats::setNames(integer(length(nodes)), nodes)
  if (!is.null(edges) && nrow(edges) > 0L) {
    topo <- topological_order_dag(nodes, edges)
    for (u in topo) {
      pa <- edges$from[edges$to == u]
      if (length(pa)) depth[u] <- max(depth[pa]) + 1L
    }
  }
  layers <- split(nodes, depth)
  x_coord <- numeric(length(nodes))
  y_coord <- numeric(length(nodes))
  names(x_coord) <- names(y_coord) <- nodes
  for (lv in names(layers)) {
    nds <- layers[[lv]]
    lv_num <- as.numeric(lv)
    x_coord[nds] <- lv_num
    k <- length(nds)
    # Slight vertical offset across alternating layers keeps multi-hop edges clear of node labels
    shift_y <- if (lv_num %% 2L == 1L && k == 1L) -0.22 else 0
    y_coord[nds] <- (if (k == 1L) 0 else rev(seq(-1, 1, length.out = k))) + shift_y
  }
  data.frame(Node = nodes, X = x_coord, Y = y_coord, Layer = depth[nodes], stringsAsFactors = FALSE)
}

# Plotly omits GeomLabel. Move its text clear of the nodes and edges.
planner_bn_label <- function(interactive, ..., vjust = 0.5, nudge_y = 0.32, linewidth = 0.25) {
  if (isTRUE(interactive)) return(ggplot2::geom_text(..., nudge_y = nudge_y))
  ggplot2::geom_label(..., vjust = vjust, linewidth = linewidth, fill = "white")
}

plot.mfrmplanr_bn_generator <- function(x, y = NULL,
                                        palette = c("okabe_ito", "viridis", "monochrome"),
                                        base_size = 11,
                                        interactive = FALSE, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install 'ggplot2' to plot Bayesian network models.", call. = FALSE)
  }
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  palette <- match.arg(palette)
  sp <- x$spec
  nodes <- sp$nodes
  edges <- if (is.null(sp$edges)) {
    data.frame(from = character(0), to = character(0), weight = numeric(0), stringsAsFactors = FALSE)
  } else {
    sp$edges
  }
  sub_nodes <- setdiff(nodes, "Ability")
  if (sp$halo_sd > 0) {
    nodes <- c(nodes, "RaterHalo")
    target_h <- if (length(sub_nodes)) sub_nodes else "Ability"
    edges <- rbind(edges, data.frame(
      from = rep("RaterHalo", length(target_h)),
      to = target_h,
      weight = rep(sp$halo_sd, length(target_h)),
      stringsAsFactors = FALSE
    ))
  }
  if (abs(sp$workload_drift) > 0 || sp$fatigue_noise_sd > 0) {
    nodes <- c(nodes, "WorkloadQueue")
    target_nds <- if (length(sub_nodes)) sub_nodes else "Ability"
    edges <- rbind(edges, data.frame(
      from = rep("WorkloadQueue", length(target_nds)),
      to = target_nds,
      weight = rep(-sp$workload_drift, length(target_nds)),
      stringsAsFactors = FALSE
    ))
  }

  lay <- compute_dag_layout(nodes, edges)
  lay$Role <- ifelse(lay$Node == "Ability", "Ability root",
                     ifelse(lay$Node %in% c("RaterHalo", "WorkloadQueue"), "Rater / context effect", "Subskill node"))
  lay$Label <- vapply(lay$Node, function(nd) {
    if (nd == "Ability") return("Ability\n(Examinee root)")
    if (nd == "RaterHalo") return(sprintf("RaterHalo\n(SD = %.2f)", sp$halo_sd))
    if (nd == "WorkloadQueue") return(sprintf("WorkloadQueue\n(drift = %.2f, noise = %.2f)", sp$workload_drift, sp$fatigue_noise_sd))
    sprintf("%s\n(res SD = %.2f)", nd, sp$residual_sd[[nd]])
  }, character(1))

  cols <- stats::setNames(mfrmplanr_palette(3L, palette),
                          c("Ability root", "Subskill node", "Rater / context effect"))

  lay$NodeX <- lay$X
  lay$NodeY <- lay$Y
  p <- ggplot2::ggplot(lay, ggplot2::aes(x = NodeX, y = NodeY))

  if (nrow(edges) > 0L) {
    ed <- edges
    ed$x <- lay$X[match(ed$from, lay$Node)]
    ed$y <- lay$Y[match(ed$from, lay$Node)]
    ed$xend <- lay$X[match(ed$to, lay$Node)]
    ed$yend <- lay$Y[match(ed$to, lay$Node)]
    ed$xm <- 0.52 * ed$x + 0.48 * ed$xend
    ed$ym <- 0.52 * ed$y + 0.48 * ed$yend
    ed$EdgeLabel <- sprintf("%.2f", ed$weight)
    p <- p +
      ggplot2::geom_segment(
        data = ed,
        ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
        inherit.aes = FALSE,
        colour = "#666666", linewidth = 0.7,
        arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed")
      ) +
      planner_bn_label(interactive,
        data = ed,
        ggplot2::aes(x = xm, y = ym, label = EdgeLabel),
        inherit.aes = FALSE,
        size = 3.0, colour = "#333333", linewidth = 0.15, nudge_y = 0.10
      )
  }

  model_note <- if (nrow(edges) == 0L) {
    "Standard 1D conditional-independence model (no subskill DAG, halo, or drift active)"
  } else {
    sprintf("Facet: %s | Directed dependencies: %d", if (is.null(sp$facet)) "none" else sp$facet, nrow(edges))
  }

  p <- p +
    ggplot2::geom_point(ggplot2::aes(colour = Role), size = 9) +
    planner_bn_label(interactive, ggplot2::aes(label = Label, colour = Role),
                     vjust = -0.55, size = 3.2, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::expand_limits(x = range(lay$X) + c(-0.45, 0.45), y = range(lay$Y) + c(-0.50, 0.60)) +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL) +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      legend.position = "bottom"
    )

  notes <- c(
    model_note,
    "Directed arrows represent structural generating dependencies prior to ordinal score discretization.",
    "Standard 1D MFRM assumes local independence; non-zero inter-subskill or halo edges probe misspecification robustness."
  )
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}

plot.mfrmplanr_bn_risk <- function(x, y = NULL,
                                   evidence = list(),
                                   comparison = NULL,
                                   design = NULL,
                                   palette = c("okabe_ito", "viridis", "monochrome"),
                                   base_size = 11,
                                   interactive = FALSE, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install 'ggplot2' to plot operational risk Bayesian networks.", call. = FALSE)
  }
  if (!is.null(y) || length(list(...))) stop("Unused plotting arguments.", call. = FALSE)
  palette <- match.arg(palette)

  q <- query_bn_risk(x, evidence = evidence, comparison = comparison, design = design)
  nodes <- names(x$nodes)
  edges <- x$edges
  lay <- compute_dag_layout(nodes, edges)
  lay$NodeX <- lay$X
  lay$NodeY <- lay$Y

  lay$TopState <- vapply(nodes, function(nd) {
    m <- q$marginals[[nd]]
    if (all(is.na(m))) return(paste0(nd, "\nNot applicable"))
    best <- names(m)[which.max(m)]
    sprintf("%s\n%s: %.0f%%", nd, best, 100 * max(m))
  }, character(1))

  lay$Stage <- ifelse(lay$Layer == 0L, "Design input",
                      ifelse(lay$Node %in% c("CalibrationReady", "TargetPrecisionMet"),
                             "Decision outcome", "Operational / data state"))
  cols <- stats::setNames(mfrmplanr_palette(3L, palette),
                          c("Design input", "Operational / data state", "Decision outcome"))

  ed <- edges
  ed$x <- lay$X[match(ed$from, lay$Node)]
  ed$y <- lay$Y[match(ed$from, lay$Node)]
  ed$xend <- lay$X[match(ed$to, lay$Node)]
  ed$yend <- lay$Y[match(ed$to, lay$Node)]
  ed$span <- abs(ed$xend - ed$x)
  ed_direct <- ed[ed$span <= 1.05, , drop = FALSE]
  ed_long <- ed[ed$span > 1.05, , drop = FALSE]

  basis_tag <- if (isTRUE(x$fitted)) {
    sprintf("Empirical Dirichlet-posterior (%d MC runs)", x$n_observations)
  } else {
    "Heuristic prior screening forecast (run simulation to calibrate CPTs)"
  }
  design_note <- if (!is.null(comparison)) {
    paste("Candidate:", if (is.null(design)) comparison$overview$Design[1L] else design)
  }
  cond_tag <- if (length(evidence)) {
    paste0("Given: ", paste(names(evidence), unlist(evidence), sep = "=", collapse = ", "),
           sprintf(" (P = %.3f)", q$evidence_probability))
  } else {
    "No additional evidence supplied."
  }

  p <- ggplot2::ggplot(lay, ggplot2::aes(x = NodeX, y = NodeY))
  if (nrow(ed_direct) > 0L) {
    p <- p + ggplot2::geom_segment(
      data = ed_direct,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
      inherit.aes = FALSE,
      colour = "#777777", linewidth = 0.65,
      arrow = grid::arrow(length = grid::unit(6.5, "pt"), type = "closed")
    )
  }
  if (nrow(ed_long) > 0L && !isTRUE(interactive)) {
    p <- p + ggplot2::geom_curve(
      data = ed_long,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
      inherit.aes = FALSE,
      curvature = -0.22,
      colour = "#888888", linetype = "dashed", linewidth = 0.6,
      arrow = grid::arrow(length = grid::unit(6.5, "pt"), type = "closed")
    )
  } else if (nrow(ed_long) > 0L) {
    p <- p + ggplot2::geom_segment(
      data = ed_long,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
      inherit.aes = FALSE,
      colour = "#888888", linetype = "dashed", linewidth = 0.6,
      arrow = grid::arrow(length = grid::unit(6.5, "pt"), type = "closed")
    )
  }

  p <- p +
    ggplot2::geom_point(ggplot2::aes(colour = Stage), size = 9.5) +
    planner_bn_label(interactive, ggplot2::aes(label = TopState, colour = Stage),
                     vjust = -0.48, size = 3.0, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::expand_limits(x = range(lay$X) + c(-0.5, 0.5), y = range(lay$Y) + c(-0.55, 0.68)) +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL) +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      legend.position = "bottom"
    )

  notes <- c(
    basis_tag, design_note, cond_tag,
    "Each node shows its most probable state and its probability rounded to the nearest percent."
  )
  attr(p, "mfrmplanr_notes") <- notes
  attr(p, "mfrm_notes") <- notes
  if (isTRUE(interactive)) return(mfrmplanr_to_plotly(p))
  p
}

utils::globalVariables(c("NodeX", "NodeY", "Role", "Stage", "TopState",
                         "x", "y", "xend", "yend", "xm", "ym", "EdgeLabel"))

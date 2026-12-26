library(mfrmplanr)

if (requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  grid <- create_candidate_grid(c(24, 48), 4, c("A", "B"), topology = "spiral", raters_per_examinee = 2)

  # 1. Pre-collection mfrmr information and CCC wrappers
  p_info <- plot_design_information(
    grid, design = "P24_R4_spiral2",
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.4, r2 = -0.1, r3 = 0.1, r4 = 0.4),
    criterion_difficulty = c(A = -0.2, B = 0.2),
    type = "information", palette = "viridis"
  )
  p_ccc <- plot_design_information(
    grid, design = "P24_R4_spiral2",
    thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.4, r2 = -0.1, r3 = 0.1, r4 = 0.4),
    criterion_difficulty = c(A = -0.2, B = 0.2),
    type = "ccc", palette = "okabe_ito"
  )
  stopifnot(inherits(p_info, "ggplot"), inherits(p_ccc, "ggplot"))
  ggplot2::ggplot_build(p_info)
  ggplot2::ggplot_build(p_ccc)
  if ("by" %in% names(formals(mfrmr::compute_information))) {
    by_level <- function(type) plot_design_information(
      grid, thresholds = c(-1, 0, 1), rater_severity = c(r1 = -.4, r2 = -.1, r3 = .1, r4 = .4),
      criterion_difficulty = c(A = -.2, B = .2), type = type, by = "Rater")
    panel <- by_level("level_information")
    curves <- by_level("ccc")
    stopifnot(length(unique(panel$data$Level)) == 4L,
              abs(sum(panel$data$Count[panel$data$Theta == 0]) - 4) < 1e-10,
              isTRUE(all.equal(unname(tapply(panel$data$Information, panel$data$Theta, sum)[101L]),
                               p_info$data$Value[101L])),
              length(unique(curves$data$Level)) == 4L,
              nrow(ggplot2::ggplot_build(panel)$layout$layout) == 4L)
  }

  # 2. Multi-method simulation plots + representative fit mfrmr wrappers
  sim <- simulate_rating_designs(
    grid, thresholds = c(-1, 0, 1),
    rater_severity = c(r1 = -0.4, r2 = -0.1, r3 = 0.1, r4 = 0.4),
    criterion_difficulty = c(A = -0.2, B = 0.2),
    method = c("MML", "JML"), mml_population = "estimate",
    nsim = 2L, seed = 601L
  )
  for (m in c("person", "person_r2", "scale_ratio")) {
    g <- plot(sim, metric = m, x_axis = "rating_cells", palette = "okabe_ito")
    stopifnot(inherits(g, "ggplot"))
    ggplot2::ggplot_build(g)
  }

  fit1 <- fit_design_replicate(sim, replicate = 1L)
  stopifnot(inherits(fit1, "mfrm_fit"))
  if ("by" %in% names(formals(mfrmr::compute_information))) {
    pilot <- plot_design_information(grid, fit = fit1, by = "Rater", type = "level_information")
    stopifnot(length(unique(pilot$data$Level)) == 2L, all(pilot$data$Count == 2))
  }
  for (tp in c("wright", "raters", "steps", "dstudy_frontier")) {
    pw <- plot_representative_fit(sim, replicate = 1L, type = tp, palette = "monochrome")
    stopifnot(inherits(pw, "ggplot"), is.null(pw$labels$title), is.null(pw$labels$subtitle),
              is.null(pw$labels$caption), identical(attr(pw, "mfrmplanr_notes"), attr(pw, "mfrm_notes")))
    ggplot2::ggplot_build(pw)
  }

  if (requireNamespace("plotly", quietly = TRUE)) {
    ply_d <- plot(grid, type = "assignment", interactive = TRUE)
    ply_s <- plot(sim, metric = "person_r2", x_axis = "rating_cells", interactive = TRUE)
    ply_w <- plot_representative_fit(fit1, type = "wright", interactive = TRUE)
    stopifnot(inherits(ply_d, "plotly"), inherits(ply_s, "plotly"), inherits(ply_w, "plotly"))

    # Render the same widget twice. Its R mappings remain available for edits.
    for (w in list(ply_d, ply_s, ply_w)) {
      original <- w$x$attrs
      reference <- plotly::plotly_build(w)
      rendered <- w$preRenderHook(w)
      stopifnot(identical(w$x$attrs, original),
                identical(rendered$x$data, reference$x$data),
                identical(rendered$x$layout, reference$x$layout),
                identical(rendered$x$data, w$preRenderHook(w)$x$data))
      for (i in seq_along(reference$x$attrs)) {
        layer <- reference$x$attrs[[i]]
        if (inherits(layer, "plotly_eval"))
          layer[vapply(layer, inherits, logical(1), "formula")] <- NULL
        stopifnot(identical(rendered$x$attrs[[i]], layer))
      }
    }
    edited <- plotly::layout(ply_s, title = "Revised comparison")
    edited <- plotly::add_trace(edited, data = data.frame(cost = c(100, 150), r2 = c(.7, .8)),
      x = ~cost, y = ~r2, type = "scatter", mode = "markers", name = "Reference", inherit = FALSE)
    rendered <- edited$preRenderHook(edited)
    added <- tail(rendered$x$data, 1L)[[1L]]
    stopifnot(identical(added$name, "Reference"),
              identical(as.numeric(added$x), c(100, 150)),
              identical(as.numeric(added$y), c(.7, .8)),
              "Revised comparison" %in% unlist(rendered$x$layout$title),
              inherits(tail(edited$x$attrs, 1L)[[1L]]$x, "formula"))

    # Check labels supplied by engines that show target attainment. A text
    # string with an infinite panel-edge coordinate disappears in the browser.
    front <- plot_representative_fit(fit1, type = "dstudy_frontier",
      d_study_grid = expand.grid(Rater = 1:7, Criterion = 2:5))
    if (all(c("Allocation", "Met", "Key") %in% names(front$data))) {
      static <- ggplot2::ggplot_build(front)$data
      labels <- unlist(lapply(static, function(layer) layer$label), use.names = FALSE)
      stopifnot(any(grepl("Target", labels)), any(labels %in% front$data$Allocation))
      widget <- mfrmplanr:::mfrmplanr_to_plotly(front)
      text <- Filter(function(tr) identical(tr$mode, "text"), widget$preRenderHook(widget)$x$data)
      stopifnot(identical(sort(unlist(lapply(text, function(tr) tr$text), use.names = FALSE)),
                          sort(labels)),
                all(vapply(text, function(tr) all(is.finite(tr$x) & is.finite(tr$y)), logical(1))),
                any(vapply(front$layers, function(layer) inherits(layer$geom, "GeomLabel"), logical(1))),
                identical(ggplot2::ggplot_build(front)$data, static))
    }
  }
}

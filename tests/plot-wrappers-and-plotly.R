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
  }
}

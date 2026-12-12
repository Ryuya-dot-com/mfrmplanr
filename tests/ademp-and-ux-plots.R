library(mfrmplanr)

# 1. Pre-simulation ADEMP preregistration protocol (no empirical fabrication)
grid <- create_candidate_grid(
  n_examinees = 30, n_raters = 6, criteria = c("C1", "C2", "C3"),
  topology = "panel_share", raters_per_examinee = 2, anchor_examinees = c(3, 15)
)
pr <- make_planning_parameters(grid, n_cat = 4, panel_gap = 0.60, cohort_gap = 0.80)
pre_md <- format_ademp_report(
  grid, params = pr, methods = c("MML", "CML"), nsim = 25L, seed = 2026L,
  panel_tolerance = 0.30, reference_plan = "equal_common",
  bias_target = list(rater = "r1", criterion = "C1", shift = 0.50)
)
stopifnot(
  inherits(pre_md, "mfrmplanr_ademp"),
  grepl("Pre-simulation preregistration protocol", pre_md, fixed = TRUE),
  grepl("## 1. Aims (A)", pre_md, fixed = TRUE),
  grepl("## 2. Data-Generating Mechanisms (D)", pre_md, fixed = TRUE),
  grepl("## 3. Estimands / Targets of Analysis (E)", pre_md, fixed = TRUE),
  grepl("## 4. Methods (M)", pre_md, fixed = TRUE),
  grepl("## 5. Performance Measures & Monte Carlo Design (P)", pre_md, fixed = TRUE),
  grepl("Pending Simulation Execution", pre_md, fixed = TRUE),
  grepl("implied pooled marginal SD", pre_md, fixed = TRUE)
)
invisible(capture.output(stopifnot(identical(print(pre_md), pre_md))))

# 2. Two-panel design plots (panel_share & explicit rater_panels)
if (requireNamespace("ggplot2", quietly = TRUE)) {
  for (tp in c("assignment", "shared", "workload")) {
    p <- plot(grid, type = tp, design = "P30_R6_share3_m2")
    stopifnot(
      inherits(ggplot2::ggplot_build(p), "ggplot_built"),
      is.null(p$labels$title),
      any(grepl("3 cross-panel shared examinee", attr(p, "mfrmplanr_notes"), fixed = TRUE))
    )
    if (tp == "assignment") {
      stopifnot("Role" %in% names(p$data), sum(p$data$Role == "Cross-panel bridge") == 6L)
    }
    if (requireNamespace("plotly", quietly = TRUE)) {
      pw <- plot(grid, type = tp, design = "P30_R6_share3_m2", interactive = TRUE)
      stopifnot(inherits(pw, "plotly"))
    }
  }
  d_custom <- create_rating_design(16, 4, c("C1", "C2"), topology = "spiral", raters_per_examinee = 2)
  comp_pan <- compare_rating_designs(
    list(custom = d_custom),
    rater_panels = c(r1 = "A", r2 = "A", r3 = "B", r4 = "B")
  )
  p_pan <- plot(comp_pan, type = "assignment")
  stopifnot("Role" %in% names(p_pan$data), inherits(ggplot2::ggplot_build(p_pan), "ggplot_built"))
}

# 3. Post-simulation ADEMP report & three-zone contrast plot
if (requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0" &&
    requireNamespace("ggplot2", quietly = TRUE)) {
  sim <- simulate_rating_designs(
    grid,
    thresholds = pr$thresholds,
    rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty,
    ability_mean = pr$ability_mean,
    rating_min = pr$rating_min,
    method = c("MML", "CML"),
    mml_population = "estimate",
    rater_contrasts = pr$panel_contrast,
    reference_plan = "equal_common",
    bias_target = list(rater = "r1", criterion = "C1", shift = 0.50),
    nsim = 2L,
    seed = 2026L
  )
  post_md <- format_ademp_report(sim, panel_tolerance = 0.30)
  stopifnot(
    inherits(post_md, "mfrmplanr_ademp"),
    grepl("Completed Monte Carlo simulation report", post_md, fixed = TRUE),
    grepl("### 6.1 Candidate Ranking & Precision Summary", post_md, fixed = TRUE),
    grepl("### 6.2 Facet Contrast & Three-Zone Summary", post_md, fixed = TRUE),
    grepl("### 6.3 Common-Reference Fair Average Summary", post_md, fixed = TRUE),
    grepl("### 6.4 Local Rater-by-Criterion Bias Screen", post_md, fixed = TRUE)
  )

  p_ct <- plot(sim, type = "contrasts", tolerance = 0.30)
  asymmetric <- plot(sim, type = "contrasts", tolerance = c(-.2, .4))
  stopifnot(identical(asymmetric$layers[[2L]]$data$Ref, c(-.2, .4)),
            inherits(ggplot2::ggplot_build(asymmetric), "ggplot_built"),
            grepl("[-0.2, 0.4]", format_ademp_report(sim, panel_tolerance = c(-.2, .4)), fixed = TRUE))
  stopifnot(
    inherits(ggplot2::ggplot_build(p_ct), "ggplot_built"),
    is.null(p_ct$labels$title),
    nrow(attr(p_ct, "mfrmplanr_summary")) == 4L,
    inherits(try(plot(sim, tolerance = 0.30), silent = TRUE), "try-error"),
    inherits(try(plot(sim, type = "contrasts", metric = "rater"), silent = TRUE), "try-error")
  )
  if (requireNamespace("plotly", quietly = TRUE)) {
    w_ct <- plot(sim, type = "contrasts", tolerance = 0.30, interactive = TRUE)
    stopifnot(inherits(w_ct, "plotly"))
  }

  # 4. Published sparse-bias and hybrid-scoring example script executes cleanly:
  local({
    old_opt <- options(mfrmplanr.example_nsim = 2L)
    on.exit(options(old_opt), add = TRUE)
    ex_env <- new.env(parent = globalenv())
    invisible(capture.output(
      source(
        system.file("examples", "published-sparse-bias-and-hybrid.R",
                    package = "mfrmplanr", mustWork = TRUE),
        local = ex_env
      )
    ))
    stopifnot(inherits(ex_env$ademp_doc, "mfrmplanr_ademp"))
  })

  # 5. Multi-worker PSOCK chunking produces bit-exact results to threads = 1:
  sim_t1 <- simulate_rating_designs(
    grid,
    thresholds = pr$thresholds,
    rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty,
    ability_mean = pr$ability_mean,
    rating_min = pr$rating_min,
    method = c("MML", "CML"),
    mml_population = "estimate",
    rater_contrasts = pr$panel_contrast,
    bias_target = list(rater = "r1", criterion = "C1", shift = 0.50),
    keep_diagnostics = TRUE,
    residual_pca = "facet",
    nsim = 4L,
    threads = 1L,
    seed = 2026L
  )
  sim_t2 <- simulate_rating_designs(
    grid,
    thresholds = pr$thresholds,
    rater_severity = pr$rater_severity,
    criterion_difficulty = pr$criterion_difficulty,
    ability_mean = pr$ability_mean,
    rating_min = pr$rating_min,
    method = c("MML", "CML"),
    mml_population = "estimate",
    rater_contrasts = pr$panel_contrast,
    bias_target = list(rater = "r1", criterion = "C1", shift = 0.50),
    keep_diagnostics = TRUE,
    residual_pca = "facet",
    nsim = 4L,
    threads = 2L,
    seed = 2026L
  )
  stopifnot(
    identical(sim_t2$replicates, sim_t1$replicates),
    identical(sim_t2$summary, sim_t1$summary),
    identical(sim_t2$contrast_intervals, sim_t1$contrast_intervals),
    identical(sim_t2$bias_screen, sim_t1$bias_screen),
    identical(sim_t2$diagnostics$measures, sim_t1$diagnostics$measures),
    identical(sim_t2$diagnostics$residual_pca, sim_t1$diagnostics$residual_pca)
  )
}

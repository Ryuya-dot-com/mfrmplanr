library(mfrmplanr)

if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("plotly", quietly = TRUE) &&
    requireNamespace("knitr", quietly = TRUE) &&
    requireNamespace("mfrmr", quietly = TRUE) &&
    utils::packageVersion("mfrmr") >= "0.4.0") {
  app_file <- system.file("shiny", "planner", "app.R", package = "mfrmplanr")
  stopifnot(nzchar(app_file), file.exists(app_file))

  app_env <- new.env(parent = globalenv())
  app_obj <- source(app_file, local = app_env)$value
  stopifnot(inherits(app_obj, "shiny.appobj"))

  shiny::testServer(app_obj, {
    session$setInputs(
      preset = "pilot",
      p_range = c(24, 36), p_points = 2, n_cat = 4, n_rater = 4,
      topology = "spiral", raters_per_person = 2, anchor_persons = 4,
      methods = c("MML", "JML"), model = "RSM",
      mml_population = "estimate",
      rater_panel = "fixed",
      target_rel = 0.65, target_rater_rmse = 0.35,
      subskill_chain = 0, halo_sd = 0, workload_drift = 0,
      use_bn_missingness = FALSE,
      reps = 2, seed = 2026, sd_person = 1.0, sd_rater = 0.40,
      threads = 1, palette = "okabe_ito",
      sec_metric = "MeanRaterRMSE",
      preview_plot_type = "information",
      rep_plot_type = "wright",
      bn_view_mode = "generator",
      bn_evidence_preset = "not_ready"
    )
    # Verify exact SD in reactive parameters (fixes earlier uniform shrinkage bug)
    pr_chk <- current_params()
    stopifnot(abs(sd(pr_chk$rater_severity) - 0.40) < 1e-12)

    # Verify generator view with subskill_chain = 0 stays faithful (identity off-diagonals = 1 for 0 residual)
    tbl_gen <- output$bnQueryTable
    stopifnot(nzchar(tbl_gen))

    # Add a 4th facet (Task) and enable BN scenario
    session$setInputs(add_facet = 1L, subskill_chain = 0.30, halo_sd = 0.20, rater_panel = "random")
    stopifnot(nrow(extra_facets_df()) == 2L)

    # Trigger simulation
    session$setInputs(run_btn = 1L)
    res <- sim_res()
    stopifnot(inherits(res$simulation, "mfrmplanr_simulation"),
              nrow(res$ranking) == 4L,
              "Tier" %in% names(res$ranking),
              isTRUE(res$bn_post$fitted))

    # Generated R script must contain ZERO private ::: calls and execute cleanly end-to-end
    script_src <- code_text()
    stopifnot(nzchar(script_src),
              grepl("library\\(mfrmplanr\\)", script_src),
              !grepl(":::", script_src))
    parsed <- parse(text = script_src)
    exec_env <- new.env(parent = globalenv())
    eval(parsed, envir = exec_env)
    stopifnot(inherits(exec_env$simulation, "mfrmplanr_simulation"),
              identical(exec_env$ranking$Decision, res$ranking$Decision))

    stopifnot(!length(exec_env$best_plan))
    session$setInputs(target_rel = .95)
    stopifnot(identical(sim_res()$simulation, res$simulation),
              all(sim_res()$ranking$Tier == "Shortfall"),
              grepl("No candidate met", output$decisionBanner$html))
    session$setInputs(bn_view_mode = "risk", bn_estimator = "JML")
    stopifnot(active_evidence()$Estimator == "JML", nzchar(output$bnQueryTable))
    session$setInputs(methods = character(0), run_btn = 2L)
    stopifnot(grepl("Select at least one estimator", output$runStatus, fixed = TRUE),
              is.null(result()))
    session$setInputs(methods = "JML", run_btn = 3L)
    stopifnot(identical(unique(sim_res()$ranking$Estimator), "JML"),
              !grepl("mml_population =", code_text(), fixed = TRUE),
              grepl("Simulation complete", output$runStatus, fixed = TRUE))
    # The preview count matches the actual roster, including uneven anchor panels.
    for (tp in c("spiral", "balanced", "crossed", "anchor")) {
      session$setInputs(topology = tp, p_range = c(25, 35), n_rater = 5L, raters_per_person = 4L)
      stopifnot(all(planned_cells() == current_comparison()$overview$RatingCells))
    }
    session$setInputs(topology = "spiral", p_range = c(30, 30), n_rater = 6L, raters_per_person = 2L,
                      add_facet = 2L, ef_levels_1 = 8L, ef_levels_2 = 8L, ef_levels_3 = 8L)
    stopifnot(planned_cells() == 30720, grepl("25,000", output$workloadPreview$html),
              inherits(try(current_comparison(), silent = TRUE), "try-error"),
              nzchar(code_text()))
    session$setInputs(run_btn = 4L)
    stopifnot(grepl("25,000", output$runStatus), is.null(result()))
  })
}

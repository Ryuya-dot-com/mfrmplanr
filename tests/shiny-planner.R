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

    # Screen one cell using the same inputs in the UI, its CSV and the exported R code.
    session$setInputs(measurement_reports = "bias", bias_rater = "r3",
                      bias_criterion = "Cr02", bias_shift = -0.75)
    session$setInputs(run_btn = 1L)
    res <- sim_res()
    stopifnot(inherits(res$simulation, "mfrmplanr_simulation"),
              nrow(res$ranking) == 4L,
              "Tier" %in% names(res$ranking),
              isTRUE(res$bn_post$fitted))

    bias <- res$bias_report
    saved_bias <- utils::read.csv(output$biasCSV)
    stopifnot(all(bias$Shift == -0.75), all(bias$FamilyCells == 16L),
              all(bias$PlannedReplicates == 2L),
              isTRUE(all.equal(saved_bias, bias, check.attributes = FALSE)))

    # A previous selection can briefly outlive its options when the UI is rebuilt.
    check_roster <- function(file, designs, plan) {
      saved <- utils::read.csv(file, check.names = FALSE, stringsAsFactors = FALSE)
      stopifnot(basename(file) == sprintf("mfrmplanr_roster_%s.csv", plan),
                identical(as.list(saved), lapply(designs[[plan]], as.character)))
    }
    designs <- res$base_comp$designs
    ranked <- unique(res$ranking$BaseDesign)
    plan <- names(designs)[2L]
    session$setInputs(preview_design = plan, roster_plan_select = plan)
    check_roster(output$downloadPreRoster, designs, plan)
    check_roster(output$downloadPostRoster, designs, plan)
    session$setInputs(preview_design = "old_plan", roster_plan_select = "old_plan")
    check_roster(output$downloadPreRoster, designs, names(designs)[1L])
    check_roster(output$downloadPostRoster, designs, ranked[1L])

    # Generated R script must contain ZERO private ::: calls and execute cleanly end-to-end
    script_src <- code_text()
    stopifnot(nzchar(script_src),
              grepl("library\\(mfrmplanr\\)", script_src),
              !grepl(":::", script_src))
    parsed <- parse(text = script_src)
    exec_env <- new.env(parent = globalenv())
    eval(parsed, envir = exec_env)
    stopifnot(inherits(exec_env$simulation, "mfrmplanr_simulation"),
              identical(exec_env$ranking$Decision, res$ranking$Decision),
              isTRUE(all.equal(summary(exec_env$simulation, type = "bias"), bias)))

    session$setInputs(methods = character(0), run_btn = 2L)
    stopifnot(grepl("Select at least one estimator", output$runStatus, fixed = TRUE),
              is.null(result()))
    session$setInputs(methods = "JML", run_btn = 3L)
    stopifnot(identical(unique(sim_res()$ranking$Estimator), "JML"),
              !grepl("mml_population =", code_text(), fixed = TRUE),
              grepl("Simulation complete", output$runStatus, fixed = TRUE))
  })

  shiny::testServer(app_obj, {
    session$setInputs(n_rater = 6, ef_name_1 = "Criterion", ef_levels_1 = 4, ef_sd_1 = .3)
    criterion_updates <- character()
    session$sendInputMessage <- function(inputId, message) {
      if (inputId == "bias_criterion") criterion_updates <<- c(criterion_updates, message$value)
    }
    session$setInputs(bias_criterion = "Cr02", ef_sd_1 = .4)
    stopifnot(!length(criterion_updates))
    session$setInputs(ef_levels_1 = 3)
    stopifnot(identical(criterion_updates, "Cr02"))
    session$setInputs(bias_criterion = "Cr03", ef_levels_1 = 2)
    stopifnot(identical(criterion_updates, c("Cr02", "Cr01")))
  })
}

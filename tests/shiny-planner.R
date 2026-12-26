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

  # MockShinySession omits the HTTP data-object registry. Exercise the same
  # registered callback with the query a browser sends for each download link.
  mock <- shiny::MockShinySession$new()
  routes <- new.env(parent = emptyenv())
  mock$registerDataObj <- function(name, data, filterFunc) {
    routes[[name]] <- function(query) filterFunc(data, list(QUERY_STRING = query))
    paste0("/dataobj/", name, "?w=")
  }
  shiny::testServer(app_obj, session = mock, {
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

    check_roster <- function(id, url, designs, plan) {
      query <- paste0(sub("^[^?]*[?]", "", url), "&plan=", plan)
      response <- routes[[id]](query)
      csv <- utils::read.csv(text = rawToChar(response$content), stringsAsFactors = FALSE)
      expected_header <- sprintf('attachment; filename="mfrmplanr_roster_%s.csv"', plan)
      stopifnot(response$status == 200L, response$headers[["Content-Disposition"]] == expected_header,
                identical(as.list(csv), lapply(designs[[plan]], as.character)),
                routes[[id]](paste0(sub("&plan=.*", "", query), "&plan=old_plan"))$status == 409L)
    }
    designs <- res$base_comp$designs
    plan <- names(designs)[2L]
    check_roster("downloadPreRoster", output$downloadPreRoster, designs, plan)
    check_roster("downloadPostRoster", output$downloadPostRoster, designs, plan)

    before_sd <- output$downloadPreRoster
    session$setInputs(ef_sd_1 = 0.55)
    stopifnot(identical(before_sd, output$downloadPreRoster))
    session$setInputs(ef_sd_1 = 0.30)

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
    session$setInputs(roster_plan_select = plan, target_rel = .95)
    stopifnot(identical(sim_res()$simulation, res$simulation),
              all(sim_res()$ranking$Tier == "Shortfall"),
              grepl("No candidate met", output$decisionBanner$html))
    csv <- utils::read.csv(output$downloadCSV)
    stopifnot(identical(csv$Tier, sim_res()$ranking$Tier),
              identical(csv$BaseDesign, sim_res()$ranking$BaseDesign),
              identical(sim_res()$bn_post$cpts, fit_bn_from_simulation(res$simulation,
                        min_person_r2 = .95, max_rater_rmse = .35)$cpts))
    session$setInputs(bn_view_mode = "risk", bn_estimator = "JML")
    stopifnot(active_evidence()$Estimator == "JML", nzchar(output$bnQueryTable),
              grepl("Simulation-updated forecast", output$bnPlot$html, fixed = TRUE),
              grepl("Estimator=JML", output$bnPlot$html, fixed = TRUE))
    session$setInputs(methods = character(0), run_btn = 2L)
    stopifnot(grepl("Select at least one estimator", output$runStatus, fixed = TRUE),
              is.null(result()),
              inherits(tryCatch(code_text(), validation = identity), "validation"))
    session$setInputs(methods = "JML", run_btn = 3L)
    stopifnot(identical(unique(sim_res()$ranking$Estimator), "JML"),
              !grepl("mml_population =", code_text(), fixed = TRUE),
              grepl("Simulation complete", output$runStatus, fixed = TRUE))
    session$setInputs(report_criterion=TRUE,criterion_first="Cr01",criterion_second="Cr02",
                      criterion_goal=.2,run_btn=5L)
    stopifnot(nrow(result()$simulation$contrast_intervals)>0L,
              grepl("criterion_contrasts",code_text(),fixed=TRUE),nzchar(output$criterionAttainment))
    session$setInputs(meta_k=3L,meta_ipd=2L,meta_n=24L,meta_raters=4L,meta_depth=2L,
      meta_reps=1L,meta_mu=.4,meta_tau=.3,meta_goal=.2,meta_selection="random",meta_run=1L)
    stopifnot(nrow(meta_result()$replicates)==3L,nzchar(output$metaPaired))
    stopifnot(identical(readRDS(output$metaRDS), meta_result()))

    session$setInputs(methods = "MML", mean_person = .5, sd_person = 1.4,
                      mml_population = "estimate_mean", mml_fixed_sd = .7, run_btn = 6L,
                      measurement_reports = c("fair","fit","bias"), fit_basis = "posterior",
                      bias_rater = "r2", bias_criterion = "Cr02", bias_shift = -.8)
    session$setInputs(screen_rater = "r2")
    stored <- sim_res()$simulation
    stopifnot(stored$settings$ability_mean == .5, stored$settings$ability_sd == 1.4,
              stored$settings$mml_fixed_sd == .7,
              all(sim_res()$ranking$AssumedPopulationSD == .7),
              grepl("SD fixed at 0.7", output$populationSummary, fixed = TRUE))
    screen <- summary(stored, type = "fit_screen", rater = "r2", fit_basis = "posterior",
                      mnsq_range = list(c(.7, 1.3), c(.5, 1.5)))
    stopifnot(identical(screen_report(), screen), grepl("r2", output$screenTable, fixed = TRUE),
              grepl('rater = "r2", mnsq_range', code_text(), fixed = TRUE),
              isTRUE(all.equal(read.csv(output$screenCSV), screen, check.attributes = FALSE)))
    replay <- new.env(parent = globalenv())
    eval(parse(text = code_text()), replay)
    stopifnot(isTRUE(all.equal(replay$simulation$replicates, stored$replicates)),
              isTRUE(all.equal(summary(replay$simulation, type = "diagnostics", fit_basis = "posterior"),
                               fit_report(), check.attributes = FALSE)),
              identical(summary(replay$simulation, type = "fair_average"), fair_report()),
              identical(replay$simulation$bias_screen, stored$bias_screen),
              identical(summary(stored,type="bias"), result()$bias_report),
              nrow(read.csv(output$biasCSV)) == nrow(result()$bias_report),
              identical(readRDS(output$measurementRDS)$settings, stored$settings))

    # The preview count matches the actual roster, including uneven anchor and panel_share panels.
    for (tp in c("spiral", "balanced", "crossed", "anchor")) {
      session$setInputs(topology = tp, p_range = c(25, 35), n_rater = 5L, raters_per_person = 4L)
      stopifnot(all(planned_cells() == current_comparison()$overview$RatingCells))
    }
    session$setInputs(topology = "anchor", p_range = c(24, 34), anchor_persons = 3L)
    stopifnot(all(planned_cells() == current_comparison()$overview$RatingCells))
    session$setInputs(topology = "panel_share", p_range = c(25, 35), n_rater = 5L, raters_per_person = 4L)
    stopifnot(inherits(tryCatch(current_comparison(), validation = identity), "validation"))
    session$setInputs(topology = "panel_share", p_range = c(25, 35), n_rater = 5L, raters_per_person = 2L)
    stopifnot(all(planned_cells() == current_comparison()$overview$RatingCells))
    session$setInputs(topology = "anchor")
    old_query <- sub("^[^?]*[?]", "", output$downloadPreRoster)
    session$setInputs(topology = "spiral", p_range = c(30, 30), n_rater = 6L, raters_per_person = 2L,
                      add_facet = 2L, ef_levels_1 = 8L, ef_levels_2 = 8L, ef_levels_3 = 8L)
    stopifnot(planned_cells() == 30720, grepl("25,000", output$workloadPreview$html),
              inherits(try(current_comparison(), silent = TRUE), "try-error"),
              nzchar(code_text()), !nzchar(output$downloadPreRoster),
              routes$downloadPreRoster(paste0(old_query, "&plan=", plan))$status == 409L)
    session$setInputs(run_btn = 4L)
    stopifnot(grepl("25,000", output$runStatus), is.null(result()))
  })

  # Exercise Two-Panel Severity Equivalence & Review (CML) preset + exported script replay:
  shiny::testServer(app_obj, {
    session$setInputs(
      preset = "panel_cml",
      p_range = c(30, 30), p_points = 1L, n_cat = 5L, n_rater = 6L,
      topology = "panel_share", raters_per_person = 2L,
      share_range = c(3L, 15L), share_points = 2L,
      methods = "CML", model = "RSM",
      ef_name_1 = "Criterion", ef_levels_1 = 4L, ef_sd_1 = 0.39,
      mean_person = 0, sd_person = 1.0, sd_rater = 0.20,
      rater_panel = "fixed", target_rel = 0.80, target_rater_rmse = 0.20,
      subskill_chain = 0, halo_sd = 0, workload_drift = 0, use_bn_missingness = FALSE,
      report_panel = TRUE, report_criterion = FALSE,
      measurement_reports = character(0),
      panel_gap = 0.70, panel_tol = 0.30, cohort_gap = 1.00,
      reps = 2L, seed = 2026L, threads = 1L, run_btn = 1L
    )
    stopifnot(
      grepl("1.02 reporting points", output$panelScaleHint$html, fixed = TRUE),
      grepl("shared k = {3, 15}", output$workloadPreview$html, fixed = TRUE),
      nrow(panel_report_df()) == 2L,
      nzchar(output$panelTable),
      nrow(read.csv(output$panelCSV)) == 2L
    )
    panel_script <- code_text()
    stopifnot(
      !grepl(":::", panel_script),
      grepl("topology = 'panel_share'", panel_script, fixed = TRUE),
      grepl("panel_gap = 0.7", panel_script, fixed = TRUE),
      grepl("cohort_gap = 1", panel_script, fixed = TRUE),
      grepl("tolerance = 0.3", panel_script, fixed = TRUE)
    )
    panel_replay <- new.env(parent = globalenv())
    eval(parse(text = panel_script), panel_replay)
    stopifnot(identical(
      summary(panel_replay$simulation, type = "contrasts", tolerance = 0.30),
      panel_report_df()
    ))
    # Changing n_rater preserves static panel inputs; NA numeric inputs trigger clean validation:
    session$setInputs(n_rater = 8L)
    stopifnot(isTRUE(panel_active()), grepl("1.02 reporting points", output$panelScaleHint$html, fixed = TRUE))
    session$setInputs(panel_tol = NA_real_)
    stopifnot(
      inherits(tryCatch(output$panelScaleHint, validation = identity), "validation"),
      inherits(tryCatch(code_text(), validation = identity), "validation")
    )
    session$setInputs(panel_tol = 0.30)
    # Verify ADEMP stage switching and sidebar badges on completed run:
    stopifnot(
      is.null(output$bnActiveBadge),
      grepl("Fixed", output$advActiveBadge$html, fixed = TRUE),
      isTRUE(ademp_bundle()$completed),
      grepl("Completed Monte Carlo simulation report", ademp_bundle()$md, fixed = TRUE),
      inherits(output$panelPlotly, "json") || is.character(output$panelPlotly)
    )
    session$setInputs(ademp_stage = "prereg", halo_sd = 0.25)
    stopifnot(
      grepl("BN active", output$bnActiveBadge$html, fixed = TRUE),
      !isTRUE(ademp_bundle()$completed),
      grepl("Pre-simulation preregistration protocol", ademp_bundle()$md, fixed = TRUE)
    )
    session$setInputs(ademp_stage = "auto", halo_sd = 0)
    # Random rater panel cannot be combined with fixed panel_gap in UI or exported code:
    session$setInputs(rater_panel = "random")
    stopifnot(
      grepl("Random panel", output$advActiveBadge$html, fixed = TRUE),
      inherits(tryCatch(current_params(), validation = identity), "validation"),
      inherits(tryCatch(code_text(), validation = identity), "validation")
    )
    session$setInputs(run_btn = 2L)
    stopifnot(grepl("Fixed representative panel", output$runStatus, fixed = TRUE), is.null(result()))
    session$setInputs(rater_panel = "fixed")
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

  # Exercise beginner onboarding goal cards, bias_screen preset, and live nextStepBanner:
  shiny::testServer(app_obj, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      sent[[inputId]] <<- message
    }
    session$setInputs(methods = c("MML", "CML"))
    stopifnot(
      grepl("Next step:", output$nextStepBanner$html, fixed = TRUE),
      grepl("Run Simulation", output$nextStepBanner$html, fixed = TRUE)
    )
    session$setInputs(methods = character(0))
    stopifnot(grepl("Select at least one", output$nextStepBanner$html, fixed = TRUE))

    sent <- list()
    session$setInputs(goal_bias = 1L)
    stopifnot(
      identical(n_extra(), 1L),
      identical(sent$preset$value, "bias_screen"),
      identical(sent$measurement_reports$value, "bias"),
      isTRUE(all.equal(as.numeric(sent$bias_shift$value), 0.50)),
      identical(sent$tabs$value, "Design Audit & BN Risk")
    )

    sent <- list()
    session$setInputs(goal_panel = 1L)
    stopifnot(
      identical(sent$preset$value, "panel_cml"),
      identical(sent$topology$value, "panel_share"),
      identical(sent$methods$value, "CML"),
      isTRUE(sent$report_panel$value),
      identical(sent$preview_plot_type$value, "assignment")
    )

    sent <- list()
    session$setInputs(goal_stress = 1L)
    stopifnot(
      identical(sent$preset$value, "stress_bn"),
      isTRUE(sent$use_bn_missingness$value),
      identical(sent$tabs$value, "Bayesian Network Studio")
    )

    sent <- list()
    session$setInputs(goal_pilot = 1L)
    stopifnot(identical(sent$preset$value, "pilot"))

    session$setInputs(
      p_range = c(18L, 18L), p_points = 1L, n_cat = 4L, n_rater = 4L,
      topology = "spiral", raters_per_person = 2L, methods = "CML",
      model = "RSM", ef_name_1 = "Criterion", ef_levels_1 = 2L, ef_sd_1 = 0.25,
      mean_person = 0, sd_person = 1.0, sd_rater = 0.30, rater_panel = "fixed",
      target_rel = 0.75, target_rater_rmse = 0.35,
      subskill_chain = 0, halo_sd = 0, workload_drift = 0, use_bn_missingness = FALSE,
      report_panel = FALSE, report_criterion = FALSE, measurement_reports = character(0),
      reps = 2L, seed = 2026L, threads = 1L, run_btn = 1L
    )
    stopifnot(
      grepl("Simulation complete", output$nextStepBanner$html, fixed = TRUE),
      nzchar(output$analyticalScreenTable)
    )

    # Verify analytical top-K funnel, cluster_adjusted halo SE mode, and Fair RMSE target parity:
    session$setInputs(
      p_range = c(18L, 30L), p_points = 2L,
      screen_top_k = 1L, halo_se_mode = "cluster_adjusted",
      measurement_reports = "fair", target_fair_rmse = 0.35,
      run_btn = 2L
    )
    stopifnot(
      nrow(result()$simulation$summary) == 1L,
      !is.null(result()$simulation$analytical_screen),
      grepl("screen_top_k = 1L", code_text(), fixed = TRUE),
      grepl("se_type = 'cluster_adjusted'", code_text(), fixed = TRUE),
      grepl("max_fair_rmse = 0.35", code_text(), fixed = TRUE)
    )
    funnel_replay <- new.env(parent = globalenv())
    eval(parse(text = code_text()), funnel_replay)
    stopifnot(identical(funnel_replay$ranking$Decision, sim_res()$ranking$Decision))

    if ("fit_mfrm_testlet" %in% getNamespaceExports("mfrmr")) {
      session$setInputs(
        methods = "MML", halo_se_mode = "testlet_mml",
        reps = 2L, run_btn = 3L
      )
      stopifnot(
        identical(result()$simulation$settings$halo_remedy, "testlet_mml"),
        grepl("halo_remedy = 'testlet_mml'", code_text(), fixed = TRUE)
      )
    }
  })
}

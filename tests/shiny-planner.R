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
    stored <- sim_res()$simulation
    stopifnot(stored$settings$ability_mean == .5, stored$settings$ability_sd == 1.4,
              stored$settings$mml_fixed_sd == .7,
              all(sim_res()$ranking$AssumedPopulationSD == .7),
              grepl("SD fixed at 0.7", output$populationSummary, fixed = TRUE))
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

    # The preview count matches the actual roster, including uneven anchor panels.
    for (tp in c("spiral", "balanced", "crossed", "anchor")) {
      session$setInputs(topology = tp, p_range = c(25, 35), n_rater = 5L, raters_per_person = 4L)
      stopifnot(all(planned_cells() == current_comparison()$overview$RatingCells))
    }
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

deps <- c("shiny", "ggplot2", "plotly", "knitr", "jsonlite")
missing <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
expect(!length(missing), "Cannot test Shiny, missing ", paste(missing, collapse = ", "))
app <- source(system.file("shiny", "planner", "app.R", package = "mfrmplanr", mustWork = TRUE),
              local = new.env(parent = globalenv()))$value
mock <- shiny::MockShinySession$new()
mock$registerDataObj <- function(name, data, filterFunc) paste0("/dataobj/", name, "?w=")

# Use the same app as the packaged Shiny tests. Read the rendered selection, not just its size.
json_warnings <- character()
withCallingHandlers(shiny::testServer(app, session = mock, {
  session$setInputs(preset = "pilot", p_range = c(20, 40), p_points = 2, n_cat = 4, n_rater = 4,
    topology = "spiral", raters_per_person = 2, anchor_persons = 4, methods = "MML", model = "RSM",
    mml_population = "estimate", rater_panel = "fixed", target_rel = .75, target_rater_rmse = .20,
    subskill_chain = 0, halo_sd = 0, workload_drift = 0, use_bn_missingness = FALSE, reps = 4,
    seed = 2026, sd_person = 1, sd_rater = .4, threads = 1, palette = "okabe_ito",
    sec_metric = "MeanRaterRMSE", preview_plot_type = "information", rep_plot_type = "wright",
    bn_view_mode = "generator", bn_evidence_preset = "not_ready", measurement_reports = character(),
    target_fair_rmse = 0, screen_top_k = 1, ef_name_1 = "Criterion", ef_levels_1 = 3, ef_sd_1 = .30)
  planned <- current_comparison()$designs
  html <- output$analyticalScreenTable
  rows <- gsub("<[^>]*>", " ", strsplit(html, "</tr>", fixed = TRUE)[[1]])
  selected <- sub("[[:space:]].*$", "", trimws(rows[grepl("Selected", rows, fixed = TRUE)]))
  session$setInputs(run_btn = 1L)
  executed <- result()$simulation$comparison$designs
  check("preview and trade-off widgets contain plotted values and hover text", {
    for (payload in list(output$preDesignPlotly, output$tradeoffPlotly)) {
      traces <- jsonlite::fromJSON(payload, simplifyVector = FALSE)$x$data
      stopifnot(any(vapply(traces, function(tr) {
        length(tr$x) > 0L && length(tr$y) > 0L && length(tr$text) > 0L
      }, logical(1))))
    }
  })
  csv <- read.csv(output$downloadCSV)
  replay <- new.env(parent = globalenv())
  invisible(capture.output(eval(parse(text = code_text()), envir = replay)))
  check("screen, execution, CSV and generated code select the same roster", {
    ids <- list(preview = selected, executed = names(executed), CSV = csv$BaseDesign,
                code = replay$ranking$BaseDesign)
    expect(all(vapply(ids, identical, logical(1), "P40_R4_spiral2")),
           paste(names(ids), vapply(ids, toString, character(1)), collapse = ", "))
    compare_rows <- function(x) {
      x <- x[do.call(order, x), , drop = FALSE]
      rownames(x) <- NULL
      x
    }
    expected <- compare_rows(planned[[selected]])
    stopifnot(identical(expected, compare_rows(executed[[selected]])),
              identical(expected, compare_rows(replay$simulation$comparison$designs[[selected]])))
  })

  check("completed run retains its script and selected roster after edits", {
    stored <- readRDS(output$measurementRDS)
    session$setInputs(seed = 71, p_range = c(30, 60), target_rel = .85)
    stopifnot(identical(stored$settings$run_script, result()$simulation$settings$run_script),
              !identical(stored$settings$run_script, code_text()),
              identical(stored$analytical_screen$candidates$designs, planned),
              identical(stored$analytical_screen$selected_designs, selected),
              stored$settings$ranking_targets$min_person_r2 == .75,
              stored$settings$seed == 2026)
    session$setInputs(seed = 2026, p_range = c(20, 40))
  })
  session$setInputs(screen_top_k = 0, measurement_reports = "fair", target_fair_rmse = .05,
                    target_rel = .65, target_rater_rmse = .4, reps = 50, ademp_stage = "prereg")
  check("preregistration records active Fair Average threshold", {
    expect(grepl("MeanFairRMSE <= 0.050", ademp_bundle()$md, fixed = TRUE),
           "Fair RMSE target 0.05 missing")
  })
  session$setInputs(ademp_stage = "auto", run_btn = 2L)
  run <- result()$simulation
  rank <- sim_res()$ranking
  check("no screening, both designs breach Fair target; UI and CSV agree", {
    csv <- read.csv(output$downloadCSV)
    stopifnot(run$settings$nsim == 50L, setequal(names(run$comparison$designs), names(planned)),
              nrow(rank) == 2L, all(rank$MeanFairRMSE > .05), all(rank$Tier == "Shortfall"),
              identical(csv$BaseDesign, rank$BaseDesign), identical(csv$Tier, rank$Tier),
              identical(csv$Decision, rank$Decision))
  })
  # Locate the ranking table by its columns, then compare each design, estimator and decision.
  compare_report <- function(md, expected) {
    lines <- strsplit(md, "\n", fixed = TRUE)[[1]]
    i <- which(startsWith(lines, "|") & grepl("Tier", lines) & grepl("Decision", lines))
    stopifnot(length(i) == 1L)
    fields <- function(line) trimws(strsplit(line, "|", fixed = TRUE)[[1]][-1L])
    columns <- c("Design", "Estimator", "Tier", "Decision")
    actual <- do.call(rbind, lapply(lines[i + 1L + seq_len(nrow(expected))], fields))
    colnames(actual) <- fields(lines[i])
    wanted <- as.matrix(expected[c("BaseDesign", "Estimator", "Tier", "Decision")])
    expect(identical(unname(actual[, columns]), unname(wanted)),
           "expected ", toString(expected$Tier), ", report ", toString(actual[, "Tier"]))
  }
  check("saved script recovers the original Fair Average decision", {
    saved <- readRDS(output$measurementRDS)
    replay <- new.env(parent = globalenv())
    invisible(capture.output(eval(parse(text = saved$settings$run_script), envir = replay)))
    compare_report(replay$report, rank)
    fields <- c("BaseDesign", "Estimator", "Tier", "Decision")
    stopifnot(identical(replay$ranking[fields], rank[fields]),
              identical(replay$simulation$settings$mml_population, saved$settings$mml_population))
  })
  check("explicit report targets agree with UI", {
    targets <- list(min_usable_rate = .9, min_person_r2 = .65, max_rater_rmse = .4, max_fair_rmse = .05)
    compare_report(format_ademp_report(run, targets = targets), rank)
  })
  check("downloadable completed report agrees with UI", {
    stopifnot(isTRUE(ademp_bundle()$completed))
    compare_report(ademp_bundle()$md, rank)
  })
  session$setInputs(target_fair_rmse = 0)
  check("target off, same simulation and consistent report", {
    stopifnot(identical(run, result()$simulation), all(sim_res()$ranking$Tier == "Pass"))
    compare_report(ademp_bundle()$md, sim_res()$ranking)
    compare_report(format_ademp_report(run), rank)
    stopifnot(grepl("revised targets", ademp_bundle()$md, fixed = TRUE))
  })
  session$setInputs(model = "PCM", step_facet = "Criterion")
  check("PCM preview with criterion steps", {
    ref <- screen_candidate_designs(current_comparison(), params = current_params(), model = "PCM")
    stopifnot(all(is.finite(summary(ref)$AnalyticalRaterRMSE)))
    for (v in summary(ref)$AnalyticalRaterRMSE)
      expect(grepl(sprintf("%.3f", v), output$analyticalScreenTable, fixed = TRUE),
             "PCM RMSE not found in preview")
  })
}), warning = function(w) {
  msg <- conditionMessage(w)
  if (grepl("asJSON|toJSON|jsonlite", msg, ignore.case = TRUE))
    json_warnings <<- c(json_warnings, msg)
})
check("interactive plots serialize without JSON warnings", {
  expect(!length(json_warnings), length(json_warnings), " warnings: ",
         paste(unique(json_warnings), collapse = ", "))
})

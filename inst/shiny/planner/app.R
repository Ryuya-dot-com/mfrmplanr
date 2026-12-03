# Unified MFRM Sample-Size & Rating-Design Planner (Shiny Application)
# Powered by mfrmplanr (>= 0.2.0) and mfrmr (>= 0.4.0)

for (pkg in c("mfrmplanr", "mfrmr", "shiny", "ggplot2", "plotly", "knitr")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package '", pkg, "' is not installed.", call. = FALSE)
  }
}

# mfrmr is added after Shinylive resolves dependencies during export.
# Declare its numerical backends so the browser bundle includes them.
if (!requireNamespace("lpSolve", quietly = TRUE) || !requireNamespace("Matrix", quietly = TRUE)) {
  stop("The planner requires the lpSolve and Matrix packages.", call. = FALSE)
}
library(shiny)
library(ggplot2)
library(plotly)
library(mfrmplanr)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
is_webr <- grepl("emscripten|wasm", paste(R.version$os, R.version$platform), ignore.case = TRUE)

# Run model fits after the Shiny callback returns. In webR, fitting inside
# the nested render/observer stack can stop the entire session.
planner_plot <- function(fun, ...) {
  args <- list(...)
  if (!is_webr) return(do.call(fun, args))
  promises::promise(function(resolve, reject) {
    later::later(function() tryCatch(resolve(do.call(fun, args)), error = reject))
  })
}

# Render outside the nested Shiny graphics callback in webR (WebKit stack limit).
planner_bn_image <- function(model, alt, ...) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  graph <- graphics::plot(model, ...)
  shiny::plotPNG(function() print(graph), filename = file, width = 900, height = 410, res = 96)
  notes <- attr(graph, "mfrmplanr_notes")
  label <- "Generating model details"
  if (inherits(model, "mfrmplanr_bn_risk")) {
    label <- if (isTRUE(model$fitted)) "Simulation-updated forecast" else "Heuristic prior forecast"
    notes <- c(notes, "The assignment fixes workload. MutualInfoTarget measures each node's association with TargetPrecisionMet.")
  }
  tagList(
    tags$img(src = knitr::image_uri(file), alt = alt, style = "max-width:100%; height:auto;"),
    tags$details(tags$summary(label), tags$ul(lapply(notes, tags$li)))
  )
}

# Keep one roster snapshot per output. A request carries the revision and plan
# visible at click time, so a reused plan name cannot export a different roster.
planner_roster_download <- function(session, id, get_designs) {
  registered <- list(designs = NULL, revision = 0L, url = "")
  renderText({
    designs <- tryCatch(get_designs(), shiny.silent.error = function(e) NULL)
    if (identical(designs, registered$designs)) return(registered$url)
    revision <- registered$revision + 1L
    snapshot <- list(designs = designs, revision = as.character(revision))
    url <- session$registerDataObj(id, snapshot, function(snapshot, request) {
      query <- parseQueryString(request$QUERY_STRING)
      plan <- query$plan
      if (!identical(query$revision, snapshot$revision) ||
          length(plan) != 1L || !plan %in% names(snapshot$designs)) {
        return(httpResponse(409L, "text/plain", "The selected roster has changed."))
      }
      con <- rawConnection(raw(), "wb")
      on.exit(close(con))
      utils::write.csv(snapshot$designs[[plan]], con, row.names = FALSE)
      filename <- sprintf("mfrmplanr_roster_%s.csv", plan)
      httpResponse(200L, "text/csv", rawConnectionValue(con),
                   list(`Content-Disposition` = sprintf('attachment; filename="%s"', filename),
                        `Cache-Control` = "no-store"))
    })
    url <- if (length(designs)) paste0(url, "&revision=", revision) else ""
    registered <<- list(designs = designs, revision = revision, url = url)
    url
  })
}

label_with_tip <- function(label_txt, tip_txt) {
  tagList(
    span(label_txt),
    tags$span(class = "help-tip", `data-tip` = tip_txt, "?")
  )
}

initial_bias_choices <- list(
  bias_rater = paste0("r", 1:6),
  bias_criterion = sprintf("Cr%02d", 1:4)
)

default_facet_catalog <- list(
  list(name = "Criterion", levels = 4L, sd = 0.30),
  list(name = "Task",      levels = 2L, sd = 0.30),
  list(name = "Occasion",  levels = 2L, sd = 0.25),
  list(name = "Domain",    levels = 2L, sd = 0.25)
)

planner_progress_ui <- function(id) {
  div(id = paste0(id, "_progress"), class = "planner-progress", hidden = NA,
      span(class = "progress-detail", role = "status", `aria-live` = "polite"),
      tags$progress(`aria-label` = "Estimation progress"),
      span(class = "progress-time", role = "timer", `aria-live` = "off"))
}

ui <- fluidPage(
  tags$head(tags$script(src = "planner-download.js"), tags$script(src = "planner-progress.js")),
  # Load Plotly before the first asynchronous widget can render.
  plotly::plot_ly()$dependencies,
  tags$head(tags$style(HTML("
    body { background-color: #fcfcfc; }
    .well { background-color: #ffffff; border: 1px solid #e3e6ea; box-shadow: none; }
    .workload-box { background: #f4f7fb; border-left: 4px solid #0072B2; padding: 8px 10px; margin: 8px 0 10px 0; font-size: 0.92em; }
    .workload-warn { background: #fff4ec; border-left: 4px solid #D55E00; padding: 8px 10px; margin: 8px 0 10px 0; font-size: 0.92em; }
    .scale-hint { background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 4px; padding: 6px 9px; margin-bottom: 10px; font-size: 0.86em; color: #334155; }
    .rec-pass { background: #eef9f3; border-left: 4px solid #009E73; padding: 11px 14px; margin-bottom: 14px; }
    .rec-border { background: #fffbeb; border-left: 4px solid #d97706; padding: 11px 14px; margin-bottom: 14px; }
    .rec-warn { background: #fff6f0; border-left: 4px solid #D55E00; padding: 11px 14px; margin-bottom: 14px; }
    .facet-card { background: #f8f9fb; border: 1px solid #e5e8ec; border-radius: 5px; padding: 8px 10px; margin-bottom: 8px; }
    details summary { cursor: pointer; font-weight: 600; color: #333; margin: 6px 0; }
    .compact-row { display: flex; gap: 10px; align-items: flex-end; }
    .compact-row > div { flex: 1; }
    /* Keep the binding measurable so Shiny can enable it when a roster is ready. */
    a[data-roster-select][href=''] { visibility: hidden; }
    .planner-progress { margin: 8px 0; padding: 8px 12px; background: #eef5fb; border-left: 3px solid #0072b2; }
    .planner-progress:not([hidden]) + [role=status] { visibility: hidden; }
    .planner-progress progress { display: block; width: 100%; margin: 5px 0 2px; accent-color: #0072b2; }
    .progress-time { font-variant-numeric: tabular-nums; }
    .action-bar { display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap; margin-top: 8px; }
    #summaryKable table { width: 100%; border-collapse: collapse; font-size: 13.2px; margin-bottom: 10px; }
    #summaryKable th, #summaryKable td { padding: 6px 8px; border-bottom: 1px solid #e2e8f0; }
    #summaryKable thead th { border-bottom: 2px solid #cbd5e1; background: #f8fafc; }
    #summaryKable tbody tr:hover { background-color: #f1f5f9; }
    .top-header-bar { display: flex; justify-content: space-between; align-items: baseline; flex-wrap: wrap; margin: 12px 0 14px 0; }
    .top-header-bar h2 { margin: 0; font-size: 24px; }
    .docs-link { font-size: 13px; font-weight: 600; color: #0072B2; text-decoration: none; padding: 4px 10px; border: 1px solid #cbd5e1; border-radius: 5px; background: #ffffff; }
    .docs-link:hover { background: #f1f5f9; text-decoration: none; }
    .help-tip {
      display: inline-block; position: relative; margin-left: 5px;
      width: 16px; height: 16px; line-height: 15px; text-align: center;
      border-radius: 50%; background: #e2e8f0; color: #334155;
      font-size: 11px; font-weight: 700; cursor: help;
    }
    .help-tip:hover::after {
      content: attr(data-tip);
      position: absolute; left: 22px; top: -6px; z-index: 9999;
      width: 260px; padding: 8px 10px; border-radius: 5px;
      background: #1e293b; color: #f8fafc; font-size: 12px; font-weight: 400;
      line-height: 1.38; text-align: left; box-shadow: 0 4px 12px rgba(0,0,0,0.18);
      pointer-events: none; white-space: normal;
    }
  "))),

  div(
    class = "top-header-bar",
    tags$h2("MFRM Sample-Size, Rating-Design & Bayesian-Network Planner"),
    tags$a(
      href = "https://ryuya-dot-com.github.io/mfrmplanr/",
      target = "_blank",
      rel = "noopener",
      class = "docs-link",
      "mfrmplanr Docs & Reference \u2197"
    )
  ),

  sidebarLayout(
    sidebarPanel(
      width = 4,
      selectInput(
        "preset",
        label_with_tip(
          "Quick-start scenario preset",
          "Load realistic starter settings for common testing programs, then fine-tune any slider below."
        ),
        choices = c(
          "Custom (manual settings)" = "custom",
          "Small Classroom Pilot (P = 20-40, R = 4, 3 criteria)" = "pilot",
          "University Writing Exam (P = 60-150, R = 8, Criterion x Task)" = "writing",
          "Two-Panel Cohort with Shared Anchors (P = 80-160, R = 10, k = 8)" = "anchor_cohort",
          "Halo & Rater-Dropout Stress Test (BN Scenario)" = "stress_bn"
        ),
        selected = "custom"
      ),
      hr(style = "margin: 8px 0;"),
      h4("1. Sample Size & Rater Linking"),
      sliderInput(
        "p_range",
        label_with_tip(
          "Examinees P (candidate range)",
          "Range of total examinees (performances/essays) to compare side by side."
        ),
        min = 15, max = 200, value = c(30, 90), step = 5
      ),
      div(
        class = "compact-row",
        div(sliderInput("p_points", "Candidate P steps", min = 1, max = 5, value = 3, step = 1)),
        div(sliderInput(
          "n_cat",
          label_with_tip("Categories K", "Number of ordered score levels on the rubric (e.g., 5 for a 1-5 scale)."),
          min = 2, max = 9, value = 5, step = 1
        ))
      ),
      sliderInput("n_rater", "Total raters R", min = 2, max = 20, value = 6, step = 1),
      selectInput(
        "topology",
        label_with_tip(
          "Rater assignment topology",
          "How raters share examinees so severity differences can be separated from examinee ability. Spiral/Balanced link all raters in one ring; Anchor links two separate panels via k common performances."
        ),
        choices = c(
          "Balanced spiral rotation (m raters / examinee)" = "spiral",
          "Degree-balanced forest link (m raters / examinee)" = "balanced",
          "Two panels linked by k shared anchor examinees" = "anchor",
          "Fully crossed (all raters score all)" = "crossed"
        ),
        selected = "spiral"
      ),
      conditionalPanel(
        condition = "input.topology == 'spiral' || input.topology == 'balanced' || input.topology == 'anchor'",
        sliderInput("raters_per_person", "Raters per examinee (m)", min = 1, max = 6, value = 2, step = 1)
      ),
      conditionalPanel(
        condition = "input.topology == 'anchor'",
        sliderInput(
          "anchor_persons",
          label_with_tip(
            "Shared anchor examinees (k)",
            "Number of common benchmark examinees scored by every rater to bridge the two panels. Setting k = 0 disconnects the panels."
          ),
          min = 0, max = 30, value = 6, step = 1
        )
      ),

      hr(),
      div(
        style = "display:flex; justify-content:space-between; align-items:center;",
        h4("2. Additional Facets (2..K)", style = "margin:0;"),
        div(
          actionButton("add_facet", "+ Add", class = "btn-xs btn-default"),
          actionButton("rem_facet", "- Remove", class = "btn-xs btn-default")
        )
      ),
      helpText("Person and Rater are always modeled. Add 0+ extra facets (Criterion, Task, Occasion, ...)."),
      uiOutput("extraFacetsUI"),
      uiOutput("workloadPreview"),

      hr(),
      h4("3. Estimator, Scale & Thresholds"),
      div(
        class = "compact-row",
        div(checkboxGroupInput(
          "methods",
          label_with_tip(
            "Estimator (mfrmr 0.4.0)",
            "MML integrates over the examinee distribution (avoids small-sample scale inflation); JML is traditional FACETS joint estimation; JML_jeffreys applies bias-reducing Jeffreys penalization."
          ),
          choices = c("MML", "JML", "JML_jeffreys"),
          selected = c("MML", "JML"), inline = TRUE
        )),
        div(radioButtons(
          "model",
          label_with_tip(
            "Scale model",
            "RSM shares step thresholds across criteria/tasks; PCM estimates separate step thresholds per level of the chosen facet."
          ),
          choices = c("RSM", "PCM"), selected = "RSM", inline = TRUE
        ))
      ),
      conditionalPanel(
        condition = "input.model == 'PCM'",
        selectInput("step_facet", "PCM step-varying facet", choices = c("Criterion", "Rater"), selectize = FALSE)
      ),
      div(class = "compact-row",
          div(sliderInput("mean_person", "Generating ability mean (logits)", min = -2, max = 2, value = 0, step = 0.1)),
          div(sliderInput("sd_person", "Generating ability SD (logits)", min = 0.3, max = 2.5, value = 1, step = 0.1))),
      conditionalPanel(
        condition = "input.methods && input.methods.indexOf('MML') >= 0",
        selectInput("mml_population", "Ability distribution used for MML",
                    choices = c("Estimate mean and SD" = "estimate",
                                "Estimate mean, fix SD" = "estimate_mean",
                                "Fix mean at zero, estimate SD" = "estimate_sd",
                                "Fix mean at zero and fix SD" = "fixed_normal"),
                    selected = "estimate", selectize = FALSE),
        conditionalPanel(condition = "['fixed_normal','estimate_mean'].includes(input.mml_population)",
                         sliderInput("mml_fixed_sd", "Assumed MML SD (logits)", min = 0.3, max = 2.5,
                                     value = 1, step = 0.1)),
        helpText("MML integrates over this normal ability distribution. Keep the design, generating values and seed unchanged to fit different assumptions to the same ratings.")
      ),
      sliderInput(
        "target_rel",
        label_with_tip(
          "Target person reliability (r\u00b2)",
          "Squared correlation between estimated and true examinee ability. Common benchmarks: >= 0.80 for high-stakes decisions, >= 0.70 for low-stakes or formative use."
        ),
        min = 0.50, max = 0.95, value = 0.80, step = 0.05
      ),
      sliderInput(
        "target_rater_rmse",
        label_with_tip(
          "Max. rater RMSE (logits)",
          "Maximum acceptable root-mean-square error in rater severity estimates on the logit scale (lower = tighter rater calibration)."
        ),
        min = 0.05, max = 0.50, value = 0.20, step = 0.05
      ),
      uiOutput("logitScaleHint"),

      tags$details(
        tags$summary("4. Bayesian Network & Missingness Scenarios"),
        sliderInput(
          "subskill_chain",
          label_with_tip(
            "Subskill DAG chain weight (Use Case A)",
            "Introduces directed dependency across adjacent rubric criteria (0 = standard conditional independence; > 0 tests robustness to correlated subskills)."
          ),
          min = 0, max = 0.85, value = 0, step = 0.05
        ),
        div(
          class = "compact-row",
          div(sliderInput(
            "halo_sd",
            label_with_tip("Rater Halo SD", "Shared overall impression variance within each Examinee x Rater pair across criteria."),
            min = 0, max = 0.80, value = 0, step = 0.05
          )),
          div(sliderInput(
            "workload_drift",
            label_with_tip("Workload drift", "Cumulative rater severity shift as assigned scoring queue grows."),
            min = -0.40, max = 0.40, value = 0, step = 0.05
          ))
        ),
        checkboxInput(
          "use_bn_missingness",
          "Enable BN operational dropout & fatigue missingness (Use Case B)",
          value = FALSE
        )
      ),

      tags$details(
        tags$summary("5. Advanced (panel mode, replications, threads & SDs)"),
        radioButtons(
          "rater_panel",
          label_with_tip(
            "Rater panel generation",
            "Fixed panel uses exact-SD normal quantiles for your chosen Rater SD; Random panel resamples a new rater cohort from N(0, SD^2) on every replication."
          ),
          choices = c(
            "Fixed representative panel (exact SD)" = "fixed",
            "Random rater panel per replication" = "random"
          ),
          selected = "fixed", inline = FALSE
        ),
        div(
          class = "compact-row",
          div(sliderInput(
            "reps",
            label_with_tip("Replications", "Use 15-25 for quick interactive exploration; increase to 50-100 to narrow Monte Carlo SE for final decisions."),
            min = 3, max = 100, value = if (is_webr) 15 else 20, step = 1
          )),
          div(numericInput("seed", "Seed", value = 2026, min = 1, max = 999999, step = 1))
        ),
        div(
          class = "compact-row",
          div(sliderInput("sd_rater", "Rater SD", min = 0.1, max = 1.5, value = 0.40, step = 0.05))
        ),
        div(
          class = "compact-row",
          div(sliderInput("threads", "C++ threads", min = 1, max = if (is_webr) 1 else 8, value = if (is_webr) 1 else 2, step = 1)),
          div(selectInput("palette", "Color palette", choices = c("okabe_ito", "viridis", "monochrome"), selected = "okabe_ito"))
        )
      ),

      uiOutput("criterionOptions"),
      checkboxGroupInput("measurement_reports", "Additional results",
                         choices = c("Fair Average (common reference)" = "fair",
                                     "Separation, Infit and Outfit" = "fit",
                                     "Rater by criterion bias" = "bias")),
      conditionalPanel("input.measurement_reports && input.measurement_reports.indexOf('bias') >= 0",
        div(class = "compact-row",
          div(selectInput("bias_rater", "Rater", choices = initial_bias_choices$bias_rater, selectize = FALSE)),
          div(selectInput("bias_criterion", "Criterion", choices = initial_bias_choices$bias_criterion, selectize = FALSE))),
        numericInput("bias_shift", "Target severity shift (logits; positive = harsher)", value = 0.5, step = 0.1)),
      actionButton("run_btn", "Run Simulation", class = "btn-primary", disabled = TRUE,
                   `data-planner-run` = "ratings",
                   style = "width:100%; font-weight:600; margin-top:8px;"),
      planner_progress_ui("run_btn"),
      div(role = "status", textOutput("runStatus"))
    ),

    mainPanel(
      width = 8,
      tabsetPanel(
        id = "tabs",
        tabPanel(
          "Design Audit & BN Risk",
          br(),
          h4("Pre-Simulation Connectivity & Heuristic BN Risk Forecast"),
          p(
            style = "color:#475569; font-size:0.9em; margin-bottom:8px;",
            tags$strong("How to read: "),
            tags$code("Fiedler"), " measures graph link strength (> 0 = connected; < 0.15 = fragile if a rater drops out; >= 0.30 = robust). ",
            "Probabilities below are fast heuristic prior forecasts; click ", tags$strong("Run Simulation"),
            " to evaluate actual Monte Carlo precision and update the Bayesian network."
          ),
          tableOutput("preAuditTable"),
          div(
            class = "action-bar",
            div(uiOutput("previewDesignUI")),
            div(selectInput(
              "preview_plot_type", "Pre-collection plot (mfrmr / mfrmplanr)",
              choices = c(
                "Theoretical Information & SE(theta) [mfrmr]" = "information",
                "Theoretical Category Curves (CCC) [mfrmr]" = "ccc",
                "Examinee x Rater Assignment Matrix" = "assignment",
                "Shared Examinees Heatmap" = "shared",
                "Rater Workload Bars" = "workload"
              ),
              selected = "information"
            )),
            div(style = "margin-bottom: 15px;",
                downloadButton("downloadPreRoster", "Download Assignment Roster (.csv)", `data-planner-download` = "csv",
                               `data-roster-select` = "preview_design"))
          ),
          plotlyOutput("preDesignPlotly", height = "420px")
        ),
        tabPanel(
          "Decision Summary",
          br(),
          uiOutput("decisionBanner"),
          p(
            style = "color:#475569; font-size:0.88em;",
            tags$strong("3-Tier Decision Guide: "),
            tags$strong("Pass"), " = clears all targets including the exact 95% intervals for all-person and full-panel availability and 95% Monte Carlo intervals for precision; ",
            tags$strong("Borderline"), " = point estimate passes, but 95% MC interval crosses a threshold (or < 15 reps — increase Replications to confirm); ",
            tags$strong("Scale Ratio"), " near 1.00 indicates unbiased logit scaling (> 1.10 signals small-sample JML expansion)."
          ),
          textOutput("populationSummary"),
          htmlOutput("summaryKable"),
          uiOutput("criterionSummary"),
          uiOutput("biasSummary"),
          br(),
          uiOutput("downloadSummaryUI")
        ),
        tabPanel(
          "Fair Average & fit",
          uiOutput("measurementReports")
        ),
        tabPanel(
          "Trade-off & mfrmr Diagnostics",
          br(),
          radioButtons(
            "sec_metric", "Lower-panel metric",
            choices = c(
              "Rater RMSE (logits)" = "MeanRaterRMSE",
              "Person RMSE (logits)" = "MeanPersonRMSE",
              "Structural scale ratio (1.0 = unbiased)" = "MeanScaleRatio",
              "Usable calibration rate" = "UsableRate"
            ),
            selected = "MeanRaterRMSE", inline = TRUE
          ),
          plotlyOutput("tradeoffPlotly", height = "460px"),
          downloadButton("downloadPlot", "Download Publication PNG (300 dpi)", `data-planner-download` = "png"),
          hr(),
          h4("Representative Replicate Diagnostic Wrapper (mfrmr 0.4.0)"),
          div(
            class = "compact-row",
            div(uiOutput("repDesignUI")),
            div(selectInput(
              "rep_plot_type", "mfrmr plot type",
              choices = c(
                "Wright Map" = "wright",
                "Rater Pathway (Infit MnSq vs Estimate)" = "raters",
                "All-Facet Pathway" = "pathway",
                "Step / Category Curves" = "steps",
                "Fit Threshold Sensitivity" = "fit_sensitivity",
                "Cut-Score Sensitivity" = "cut_sensitivity"
              ),
              selected = "wright"
            ))
          ),
          plotlyOutput("repFitPlotly", height = "450px")
        ),
        tabPanel(
          "Bayesian Network Studio",
          br(),
          div(
            class = "compact-row",
            div(radioButtons(
              "bn_view_mode", "Network view",
              choices = c(
                "Operational risk" = "risk",
                "Rating generation" = "generator"
              ),
              selected = "risk", inline = TRUE
            )),
            div(selectInput(
              "bn_evidence_preset", "Condition on operational evidence (Bayes posterior)",
              choices = c(
                "None (unconditional forecast)" = "none",
                "Given CalibrationReady = not_ready (diagnose failure root cause)" = "not_ready",
                "Given RaterDropout = present (impact of absent raters)" = "dropout",
                "Given TargetPrecisionMet = met (required conditions)" = "met"
              ),
              selected = "none"
            ))
          ),
          uiOutput("bnEstimatorUI"),
          uiOutput("bnPlot"),
          tableOutput("bnQueryTable")
        ),
        tabPanel(
          "Meta-analysis design",
          p("Each independent study uses a common task, two criteria (A and B) and known steps -1, 0, 1. Each assigned rater scores both criteria on one response per person."),
          fluidRow(column(4, numericInput("meta_k", "Studies", 8, min=2, step=1)),
                   column(4, numericInput("meta_ipd", "Studies supplying IPD", 4, min=2, step=1)),
                   column(4, numericInput("meta_n", "Persons per study", 32, min=2, step=1))),
          fluidRow(column(4, numericInput("meta_raters", "Raters per study", 4, min=1, step=1)),
                   column(4, numericInput("meta_depth", "Raters per response", 2, min=1, step=1)),
                   column(4, numericInput("meta_reps", "Meta-analysis replications", 5, min=1, step=1))),
          fluidRow(column(4, numericInput("meta_mu","Mean A minus B (logits)",0.4,step=.1)),
                   column(4, numericInput("meta_tau","Between-study SD (logits)",0.3,min=0,step=.1)),
                   column(4, numericInput("meta_goal","Target half-width (logits)",0.2,min=0,step=.05))),
          selectInput("meta_selection","IPD availability",c("Random"="random","Related to the true study effect"="effect_related")),
          p("95% equal-tailed intervals. Priors on the mean and SD are normal(0, 1) and half-normal(0, 0.5). Uses the sidebar seed. Positive A minus B means A is harder."),
          actionButton("meta_run","Run meta-analysis simulation", disabled = TRUE, `data-planner-run` = "meta"),
          planner_progress_ui("meta_run"),
          div(role="status",textOutput("metaStatus")), tableOutput("metaSummary"),
          tableOutput("metaPaired"), uiOutput("metaDownload")
        ),
        tabPanel(
          "Reproducible R Code",
          br(),
          p(
            style = "color:#475569; font-size:0.9em;",
            "Standalone script using 100% public ", tags$code("mfrmplanr"),
            " functions (suitable for OSF/Zenodo preregistrations, supplements, or high-replication batch runs)."
          ),
          uiOutput("scriptExport")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  n_extra <- reactiveVal(1L)
  facet_override <- reactiveVal(NULL)

  observeEvent(input$preset, {
    pr <- input$preset
    if (is.null(pr) || pr == "custom") return()
    if (pr == "pilot") {
      n_extra(1L)
      facet_override(list(list(name = "Criterion", levels = 3L, sd = 0.30)))
      updateSliderInput(session, "p_range", value = c(20, 40))
      updateSliderInput(session, "p_points", value = 3)
      updateSliderInput(session, "n_cat", value = 4)
      updateSliderInput(session, "n_rater", value = 4)
      updateSelectInput(session, "topology", selected = "spiral")
      updateSliderInput(session, "raters_per_person", value = 2)
      updateSliderInput(session, "target_rel", value = 0.75)
      updateSliderInput(session, "target_rater_rmse", value = 0.25)
      updateSliderInput(session, "subskill_chain", value = 0)
      updateSliderInput(session, "halo_sd", value = 0)
      updateCheckboxInput(session, "use_bn_missingness", value = FALSE)
    } else if (pr == "writing") {
      n_extra(2L)
      facet_override(list(
        list(name = "Criterion", levels = 4L, sd = 0.30),
        list(name = "Task", levels = 2L, sd = 0.30)
      ))
      updateSliderInput(session, "p_range", value = c(60, 150))
      updateSliderInput(session, "p_points", value = 3)
      updateSliderInput(session, "n_cat", value = 5)
      updateSliderInput(session, "n_rater", value = 8)
      updateSelectInput(session, "topology", selected = "spiral")
      updateSliderInput(session, "raters_per_person", value = 2)
      updateSliderInput(session, "target_rel", value = 0.85)
      updateSliderInput(session, "target_rater_rmse", value = 0.20)
      updateSliderInput(session, "subskill_chain", value = 0)
      updateSliderInput(session, "halo_sd", value = 0)
      updateCheckboxInput(session, "use_bn_missingness", value = FALSE)
    } else if (pr == "anchor_cohort") {
      n_extra(1L)
      facet_override(list(list(name = "Criterion", levels = 4L, sd = 0.30)))
      updateSliderInput(session, "p_range", value = c(80, 160))
      updateSliderInput(session, "p_points", value = 3)
      updateSliderInput(session, "n_cat", value = 5)
      updateSliderInput(session, "n_rater", value = 10)
      updateSelectInput(session, "topology", selected = "anchor")
      updateSliderInput(session, "raters_per_person", value = 2)
      updateSliderInput(session, "anchor_persons", value = 8)
      updateSliderInput(session, "target_rel", value = 0.80)
      updateSliderInput(session, "target_rater_rmse", value = 0.20)
      updateSliderInput(session, "subskill_chain", value = 0)
      updateSliderInput(session, "halo_sd", value = 0)
      updateCheckboxInput(session, "use_bn_missingness", value = FALSE)
    } else if (pr == "stress_bn") {
      n_extra(1L)
      facet_override(list(list(name = "Criterion", levels = 3L, sd = 0.30)))
      updateSliderInput(session, "p_range", value = c(40, 100))
      updateSliderInput(session, "p_points", value = 3)
      updateSliderInput(session, "n_cat", value = 5)
      updateSliderInput(session, "n_rater", value = 6)
      updateSelectInput(session, "topology", selected = "spiral")
      updateSliderInput(session, "raters_per_person", value = 2)
      updateSliderInput(session, "subskill_chain", value = 0.40)
      updateSliderInput(session, "halo_sd", value = 0.35)
      updateCheckboxInput(session, "use_bn_missingness", value = TRUE)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$add_facet, {
    facet_override(NULL)
    if (n_extra() < 6L) n_extra(n_extra() + 1L)
  })
  observeEvent(input$rem_facet, {
    facet_override(NULL)
    if (n_extra() > 0L) n_extra(n_extra() - 1L)
  })

  observeEvent(input$n_rater, {
    cur <- input$raters_per_person %||% 2L
    updateSliderInput(session, "raters_per_person", max = input$n_rater, value = min(cur, input$n_rater))
  })
  observeEvent(input$p_range, {
    min_p <- min(input$p_range)
    cur_k <- input$anchor_persons %||% 6L
    updateSliderInput(session, "anchor_persons", max = min_p, value = min(cur_k, min_p))
  })

  output$logitScaleHint <- renderUI({
    k_cat <- input$n_cat %||% 5L
    r_tol <- input$target_rater_rmse %||% 0.20
    # Approximate mid-scale expected-score slope dE[Y]/dtheta ~ (K - 1) * 0.22 for span 2.4
    raw_equiv <- round(r_tol * (k_cat - 1) * 0.22, 2)
    div(
      class = "scale-hint",
      tags$strong("Plain-English scale note: "),
      sprintf(
        "On a %d-point rubric, %.2f logits equals roughly ~%.2f raw rubric points near the center of the scale.",
        k_cat, r_tol, raw_equiv
      )
    )
  })

  output$extraFacetsUI <- renderUI({
    k <- n_extra()
    if (k == 0L) return(NULL)
    ovr <- facet_override()
    cards <- lapply(seq_len(k), function(i) {
      cat_def <- if (!is.null(ovr) && i <= length(ovr)) {
        ovr[[i]]
      } else if (i <= length(default_facet_catalog)) {
        default_facet_catalog[[i]]
      } else {
        list(name = paste0("Facet", i + 2L), levels = 2L, sd = 0.25)
      }
      cur_nm  <- if (!is.null(ovr)) cat_def$name else (isolate(input[[paste0("ef_name_", i)]]) %||% cat_def$name)
      cur_lvl <- if (!is.null(ovr)) cat_def$levels else (isolate(input[[paste0("ef_levels_", i)]]) %||% cat_def$levels)
      cur_sd  <- if (!is.null(ovr)) cat_def$sd else (isolate(input[[paste0("ef_sd_", i)]]) %||% cat_def$sd)
      div(
        class = "facet-card",
        div(
          class = "compact-row",
          div(textInput(paste0("ef_name_", i), sprintf("Facet %d name", i + 2L), value = cur_nm)),
          div(sliderInput(paste0("ef_sd_", i), "SD (logits)", min = 0.10, max = 1.20, value = cur_sd, step = 0.05))
        ),
        sliderInput(paste0("ef_levels_", i), "Number of levels", min = 2, max = 12, value = cur_lvl, step = 1)
      )
    })
    do.call(tagList, cards)
  })

  extra_facets_df <- reactive({
    k <- n_extra()
    if (k == 0L) return(mfrmplanr:::planner_normalize_facets(NULL))
    rows <- lapply(seq_len(k), function(i) {
      cat_def <- if (i <= length(default_facet_catalog)) default_facet_catalog[[i]] else list(name = paste0("Facet", i + 2L), levels = 2L, sd = 0.25)
      data.frame(
        name   = input[[paste0("ef_name_", i)]]   %||% cat_def$name,
        levels = input[[paste0("ef_levels_", i)]] %||% cat_def$levels,
        sd     = input[[paste0("ef_sd_", i)]]     %||% cat_def$sd,
        stringsAsFactors = FALSE
      )
    })
    mfrmplanr:::planner_normalize_facets(do.call(rbind, rows))
  })

  step_facet_choices <- reactiveVal(c("Criterion", "Rater"))
  observe({ step_facet_choices(c(extra_facets_df()$name, "Rater")) })
  selected_step_facet <- function(choices) {
    selected <- input$step_facet
    if (length(selected) == 1L && selected %in% choices) selected else choices[1L]
  }
  observeEvent(step_facet_choices(), {
    choices <- step_facet_choices()
    updateSelectInput(session, "step_facet", choices = choices, selected = selected_step_facet(choices))
  }, ignoreInit = TRUE)

  current_p_vals <- reactive({
    mfrmplanr:::planner_p_candidates(input$p_range %||% c(30L, 90L), input$p_points %||% 3L)
  })

  # A nested reactive here can exhaust WebKit's stack during the first preview.
  planned_cells <- function(p_vals = current_p_vals(), facets = extra_facets_df()) {
    p <- as.double(p_vals)
    r <- input$n_rater %||% 6L
    k <- min(input$raters_per_person %||% 2L, r)
    assignments <- switch(input$topology %||% "spiral",
      crossed = p * r,
      anchor = {
        anchors <- pmin(input$anchor_persons %||% 6L, p)
        remaining <- p - anchors
        panel1 <- max(1L, floor(r / 2))
        panel2 <- max(1L, r - panel1)
        anchors * r + ceiling(remaining / 2) * min(k, panel1) +
          floor(remaining / 2) * min(k, panel2)
      },
      p * k
    )
    assignments * prod(as.double(facets$levels))
  }
  limit_message <- "Candidate exceeds 25,000 ratings/replicate. Reduce facet levels or use Reproducible R Code."
  current_comparison <- reactive({
    p_vals <- current_p_vals()
    facets <- extra_facets_df()
    sizes <- planned_cells(p_vals, facets)
    validate(need(max(sizes) <= 25000, limit_message))
    mfrmplanr:::planner_build_comparison(
      p_vals = p_vals,
      n_rater = input$n_rater %||% 6L,
      topology = input$topology %||% "spiral",
      raters_per_examinee = input$raters_per_person %||% 2L,
      anchor_examinees = input$anchor_persons %||% 6L,
      extra_df = facets
    )
  })

  criterion_levels <- reactive({
    ef <- extra_facets_df()
    n <- ef$levels[ef$name == "Criterion"]
    if (length(n) && n >= 2L) sprintf("Cr%02d",seq_len(n)) else character()
  })
  # An unnecessary update can arrive after a user has already picked another cell.
  sent_bias_choices <- initial_bias_choices
  update_bias_choices <- function(id, choices) {
    if (identical(choices, sent_bias_choices[[id]])) return()
    sent_bias_choices[[id]] <<- choices
    selected <- input[[id]]
    if (length(selected) != 1L || !selected %in% choices) selected <- head(choices, 1L)
    updateSelectInput(session, id, choices = choices, selected = selected)
  }
  observeEvent(input$n_rater, {
    update_bias_choices("bias_rater", paste0("r", seq_len(input$n_rater)))
  })
  observeEvent(criterion_levels(), {
    update_bias_choices("bias_criterion", criterion_levels())
  }, ignoreNULL = FALSE)
  selected_bias <- function() {
    if (!"bias" %in% input$measurement_reports) return(NULL)
    validate(need(length(input$bias_rater) && length(input$bias_criterion) && nzchar(input$bias_criterion),
                  "Select a rater and a criterion for bias screening."),
             need(isTRUE(is.finite(input$bias_shift) && input$bias_shift != 0), "Enter a nonzero severity shift."))
    list(rater = input$bias_rater, criterion = input$bias_criterion, shift = input$bias_shift)
  }
  output$biasSummary <- renderUI({
    x <- req(result())$bias_report
    if (is.null(x)) return(NULL)
    tagList(h4("Rater by criterion bias"),
      p(sprintf("%s × %s, severity shift %+.2f logits. Holm screening at 5%% across scheduled cells. Rates use complete, evaluable screens.", x$Rater[1], x$Criterion[1], x$Shift[1])),
      if (!is.null(result()$simulation$settings$bn_model))
        p("Both screening conditions use additive ratings with the same observed roster. The main simulation retains the selected BN effects."),
      div(style = "overflow-x:auto", tableOutput("biasTable")),
      downloadButton("biasCSV", "Bias comparison (.csv)", `data-planner-download` = "csv"))
  })
  output$biasTable <- renderTable({
    x <- req(result()$bias_report)
    rate <- function(events, eligible, value) ifelse(eligible > 0L, sprintf("%d/%d (%.1f%%)", events, eligible, 100 * value), "0/0 (unavailable)")
    data.frame(Design = x$Design, `Target ratings` = x$TargetRatings, `Family cells` = x$FamilyCells,
      `Planned reps` = x$PlannedReplicates,
      `Target detected (shifted)` = rate(x$TargetDetections, x$TargetEvaluable, x$DetectionRate),
      `Any false flag (null)` = rate(x$NullFalseFlags, x$NullEvaluable, x$FamilywiseError), check.names = FALSE)
  }, digits = 0)
  output$biasCSV <- downloadHandler("mfrmplanr_bias_comparison.csv",
    content = function(file) utils::write.csv(req(result()$bias_report), file, row.names = FALSE), contentType = "text/csv")
  output$criterionOptions <- renderUI({
    ids <- criterion_levels()
    if (!length(ids)) return(NULL)
    tagList(checkboxInput("report_criterion","Plan a criterion difficulty contrast",FALSE),
      conditionalPanel("input.report_criterion",
        selectInput("criterion_first","First criterion",ids,selected=ids[1L]),
        selectInput("criterion_second","Subtract criterion",ids,selected=ids[2L]),
        numericInput("criterion_goal","Target interval half-width (logits)",.2,min=0,step=.05)))
  })
  criterion_pair <- reactive({
    ids <- criterion_levels()
    if (!isTRUE(input$report_criterion) || !length(ids)) return(NULL)
    pair <- c(input$criterion_first %||% ids[1L],input$criterion_second %||% ids[2L])
    if (!all(pair %in% ids)) stop("Choose two levels in the current design.")
    pair
  })
  output$criterionSummary <- renderUI({
    sim <- req(result())$simulation
    if (is.null(sim$contrast_intervals)) return(NULL)
    tagList(h4("Criterion contrast precision"),tableOutput("criterionIntervals"),
            tableOutput("criterionAttainment"))
  })
  output$criterionIntervals <- renderTable({
    sim <- req(result())$simulation
    req(sim$contrast_intervals)
    summary(sim,type="contrasts")[c("Design","Contrast","Planned","Converged","Provided","Covered",
      "ConditionalCoverage","ProvidedAndCoveredRate","Bias","MeanHalfWidth")]
  }, digits=3)
  output$criterionAttainment <- renderTable({
    sim <- req(result())$simulation
    req(sim$contrast_intervals)
    summary(sim,type="precision",metric="contrast_half_width",targets=input$criterion_goal %||% .2)
  }, digits=3)

  current_params <- reactive({
    comp <- current_comparison()
    ef <- extra_facets_df()
    f_sds <- if (nrow(ef) > 0L) stats::setNames(ef$sd, ef$name) else NULL
    make_planning_parameters(
      comparison = comp,
      n_cat = input$n_cat %||% 5L,
      model = input$model %||% "RSM",
      step_facet = selected_step_facet(c(ef$name, "Rater")),
      rater_sd = input$sd_rater %||% 0.40,
      facet_sds = f_sds,
      seed = input$seed %||% 2026L
    )
  })

  output$workloadPreview <- renderUI({
    sizes <- planned_cells()
    ef <- extra_facets_df()
    fac_chain <- paste(c("Person", "Rater", ef$name), collapse = " x ")
    tot_rng <- range(sizes)
    rat_rng <- range(round(sizes / (input$n_rater %||% 6L), 1))
    tot_txt <- paste(unique(format(tot_rng, scientific = FALSE, trim = TRUE)), collapse = "-")
    rat_txt <- paste(unique(format(rat_rng, trim = TRUE)), collapse = "-")
    over <- max(sizes) > 25000
    cls <- if (over) "workload-warn" else "workload-box"
    warn_line <- if (over) tags$div(tags$strong(limit_message))

    div(
      class = cls,
      tags$strong(sprintf("%d-facet design (%s)", 2L + nrow(ef), fac_chain)),
      tags$br(),
      sprintf("Candidates P = {%s} | %s ratings (%s / rater)",
              paste(current_p_vals(), collapse = ", "), tot_txt, rat_txt),
      warn_line
    )
  })

  # Rebuilding the same options can reset a selection just before a download.
  preview_plans <- reactiveVal(NULL)
  observe({
    plans <- tryCatch(names(current_comparison()$designs), shiny.silent.error = function(e) NULL)
    preview_plans(plans)
  })
  output$previewDesignUI <- renderUI({
    plans <- req(preview_plans())
    selected <- isolate(input$preview_design) %||% plans[1L]
    if (!selected %in% plans) selected <- plans[1L]
    selectInput("preview_design", "Candidate design to inspect / export", choices = plans, selected = selected)
  })

  output$downloadPreRoster <- planner_roster_download(
    session, "downloadPreRoster",
    function() current_comparison()$designs
  )

  output$preAuditTable <- renderTable({
    comp <- current_comparison()
    risk <- predict_design_risk(comp)
    data.frame(
      Design = risk$Design,
      Examinees = risk$Examinees,
      Raters = risk$Raters,
      Cells = risk$RatingCells,
      Fiedler = round(risk$FiedlerValue, 3),
      `P(Connected)` = sprintf("%.0f%%", 100 * risk$P_Connected),
      `P(StepSupport)` = sprintf("%.0f%%", 100 * risk$P_StepSupport),
      `P(Ready)` = sprintf("%.0f%%", 100 * risk$P_CalibrationReady),
      `P(TargetMet)` = sprintf("%.0f%%", 100 * risk$P_TargetPrecisionMet),
      `Primary Risk` = risk$PrimaryRiskDriver,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })

  output$preDesignPlotly <- renderPlotly({
    comp <- current_comparison()
    dsn <- input$preview_design %||% names(comp$designs)[1L]
    if (!dsn %in% names(comp$designs)) dsn <- names(comp$designs)[1L]
    ptype <- input$preview_plot_type %||% "information"
    pal <- input$palette %||% "okabe_ito"

    if (ptype %in% c("information", "ccc")) {
      pr <- current_params()
      planner_plot(plot_design_information,
        comparison = comp,
        design = dsn,
        thresholds = pr$thresholds,
        rater_severity = pr$rater_severity,
        criterion_difficulty = pr$criterion_difficulty,
        facet_effects = pr$facet_effects,
        model = input$model %||% "RSM",
        step_facet = pr$step_facet,
        rating_min = pr$rating_min,
        type = ptype,
        palette = pal,
        interactive = TRUE
      )
    } else {
      plot(comp, type = ptype, design = dsn, palette = pal, interactive = TRUE)
    }
  })

  result <- reactiveVal(NULL)
  sim_res <- reactive({
    res <- req(result())
    t_rel <- input$target_rel %||% 0.80
    t_rrmse <- input$target_rater_rmse %||% 0.20
    res$ranking <- summary(res$simulation, type = "ranking", min_usable_rate = 0.90,
                           min_person_r2 = t_rel, max_rater_rmse = t_rrmse)
    res$bn_post <- fit_bn_from_simulation(res$simulation, min_person_r2 = t_rel,
                                          max_rater_rmse = t_rrmse)
    res
  })
  running <- reactiveVal(FALSE)
  session$onFlushed(function() {
    updateActionButton(session, "run_btn", disabled = FALSE)
    updateActionButton(session, "meta_run", disabled = FALSE)
  }, once = TRUE)
  progress_for <- function(id) {
    function(completed, total, detail) {
      session$sendCustomMessage("planner-progress", list(id = id, completed = completed,
                                                          total = total, detail = detail))
    }
  }
  end_progress <- function(id) session$sendCustomMessage("planner-progress", list(id = id, finished = TRUE))
  assumed_sd <- function() {
    if ("MML" %in% input$methods &&
        (input$mml_population %||% "estimate") %in% c("fixed_normal", "estimate_mean"))
      input$mml_fixed_sd %||% 1
  }
  run_status <- reactiveVal("")
  output$runStatus <- renderText(run_status())

  observeEvent(input$run_btn, {
    if (running()) return()
    result(NULL)
    failed <- function(e) {
      end_progress("run_btn")
      running(FALSE)
      run_status(paste("Simulation could not finish.", conditionMessage(e)))
      updateActionButton(session, "run_btn", label = "Run Simulation", disabled = FALSE)
    }
    tryCatch({
      if (max(planned_cells()) > 25000) stop(limit_message, call. = FALSE)
      comp <- current_comparison()
      if (!length(input$methods)) stop("Select at least one estimator.", call. = FALSE)
      pr <- current_params()
      bn_gen <- mfrmplanr:::planner_make_bn_generator(
        comp,
        subskill_chain_weight = input$subskill_chain %||% 0,
        halo_sd = input$halo_sd %||% 0,
        workload_drift = input$workload_drift %||% 0,
        include_baseline_dag = FALSE
      )
      bn_rsk <- if (isTRUE(input$use_bn_missingness)) bn_operational_risk() else NULL

      args <- list(
        comparison = comp,
        thresholds = pr$thresholds,
        rater_severity = pr$rater_severity,
        criterion_difficulty = pr$criterion_difficulty,
        facet_effects = pr$facet_effects,
        step_facet = pr$step_facet,
        criterion_contrasts = mfrmplanr:::planner_criterion_weights(criterion_pair()),
        nsim = as.integer(input$reps %||% 20L),
        progress = progress_for("run_btn"),
        ability_mean = input$mean_person %||% 0,
        mml_fixed_sd = assumed_sd(),
        ability_sd = input$sd_person %||% 1.0,
        rating_min = pr$rating_min,
        threads = if (is_webr) 1L else as.integer(input$threads %||% 2L),
        model = input$model %||% "RSM",
        method = input$methods,
        rater_panel = input$rater_panel %||% "fixed",
        seed = as.integer(input$seed %||% 2026L),
        bias_target = selected_bias(),
        reference_plan = if ("fair" %in% input$measurement_reports) "equal_common",
        keep_diagnostics = "fit" %in% input$measurement_reports,
        keep_scores = TRUE,
        bn_model = bn_gen,
        bn_risk = bn_rsk
      )
      if ("MML" %in% args$method) args$mml_population <- input$mml_population %||% "estimate"

      running(TRUE)
      run_status("Simulation running…")
      updateActionButton(session, "run_btn", label = "Running…", disabled = TRUE)
      run <- function() {
        if (session$isClosed()) return()
        tryCatch({
          sim <- do.call(simulate_rating_designs, args)
          # Summarize here, outside the nested WebKit/Shiny render callbacks.
          res <- list(simulation = sim, bn_gen = bn_gen, base_comp = comp)
          if (!is.null(sim$bias_screen)) res$bias_report <- summary(sim, type = "bias")
          if (!is.null(sim$settings$reference_plan)) res$fair_report <- summary(sim, type = "fair_average")
          if (!is.null(sim$diagnostics)) {
            plugin <- summary(sim, type = "diagnostics")
            posterior <- summary(sim, type = "diagnostics", fit_basis = "posterior")
            res$fit_metrics <- rbind(plugin, posterior[posterior$Metric %in% c("PostInfit", "PostOutfit"), ])
          }
          result(res)
          end_progress("run_btn")
          running(FALSE)
          run_status("Simulation complete. Results are in Decision Summary.")
          updateTabsetPanel(session, "tabs", selected = "Decision Summary")
          updateActionButton(session, "run_btn", label = "Run Simulation", disabled = FALSE)
        }, error = failed)
      }
      if (is_webr) later::later(run) else run()
    }, error = failed)
  })

  meta_result <- reactiveVal(NULL)
  meta_running <- reactiveVal(FALSE)
  meta_status <- reactiveVal("")
  output$metaStatus <- renderText(meta_status())
  observeEvent(input$meta_run, {
    if (meta_running()) return()
    k <- input$meta_k
    meta_result(NULL)
    fail <- function(e) {
      end_progress("meta_run")
      meta_running(FALSE)
      meta_status(paste("Simulation could not finish.", conditionMessage(e)))
      updateActionButton(session,"meta_run",label="Run meta-analysis simulation",disabled=FALSE)
    }
    tryCatch({
      if (!mfrmplanr:::whole_number(k) || k<2) stop("Enter at least two studies.")
      args <- list(studies=data.frame(persons=rep(input$meta_n,k),raters=input$meta_raters,
        raters_per_response=input$meta_depth),nsim=input$meta_reps,ipd_studies=input$meta_ipd,
        selection=input$meta_selection,mu=input$meta_mu,tau=input$meta_tau,
        target_half_width=input$meta_goal,seed=input$seed %||% 2026L, progress=progress_for("meta_run"))
      meta_running(TRUE)
      meta_status("Fitting independent studies and comparing AD and IPD…")
      updateActionButton(session,"meta_run",label="Running…",disabled=TRUE)
      run <- function() {
        if (session$isClosed()) return()
        tryCatch({
          meta_result(do.call(simulate_meta_design,args))
          meta_status("Simulation complete. Mu is the average difficulty contrast and Tau is its between-study SD.")
          end_progress("meta_run")
          meta_running(FALSE)
          updateActionButton(session,"meta_run",label="Run meta-analysis simulation",disabled=FALSE)
        },error=fail)
      }
      if (is_webr) later::later(run) else run()
    },error=fail)
  })
  output$metaSummary <- renderTable(req(meta_result())$summary[c("Method","Target","K","Planned",
    "Provided","Bias","ConditionalCoverage","ProvidedAndCoveredRate","MeanHalfWidth","AvailableAndMetRate")],digits=3)
  output$metaPaired <- renderTable(req(meta_result())$paired_summary,digits=3)
  output$metaDownload <- renderUI({
    req(meta_result())
    downloadButton("metaRDS", "Download settings, studies and results", `data-planner-download` = "rds")
  })
  output$metaRDS <- downloadHandler(
    filename = "meta-design.rds", contentType = "application/octet-stream",
    content = function(file) saveRDS(req(meta_result()), file)
  )
  output$decisionBanner <- renderUI({
    if (input$run_btn == 0L) {
      return(div(
        class = "workload-box",
        "Inspect instant connectivity & Bayesian risk under ", tags$strong("Design Audit & BN Risk"),
        ", or click ", tags$strong("Run Simulation"),
        " to evaluate Monte Carlo recovery via mfrmr 0.4.0."
      ))
    }
    res <- sim_res()
    rk <- res$ranking
    solid_rows <- rk[rk$Tier == "Pass", , drop = FALSE]
    border_rows <- rk[rk$Tier == "Borderline", , drop = FALSE]

    coverage <- function(row) sprintf("All persons: %d/%d planned runs. Full rater panel: %d/%d.",
      row$UsableReplicates, row$PlannedReplicates, row$RaterReplicates, row$PlannedReplicates)
    if (nrow(solid_rows) > 0L) {
      rec <- solid_rows[1L, , drop = FALSE]
      div(
        class = "rec-pass",
        tags$strong("Recommended minimum-workload passing plan: "),
        sprintf(
          "%s with %s (%d total ratings; %.0f per rater) \u2014 Person r\u00b2 = %.3f (\u00b1%.3f), Rater RMSE = %.3f (\u00b1%.3f) logits. %s",
          rec$BaseDesign, rec$Estimator, rec$RatingCells, rec$RatingsPerRater,
          rec$MeanPersonR2, rec$PersonR2MCSE, rec$MeanRaterRMSE, rec$RaterMCSE,
          coverage(rec)
        )
      )
    } else if (nrow(border_rows) > 0L) {
      rec <- border_rows[1L, , drop = FALSE]
      div(
        class = "rec-border",
        tags$strong("Lowest-workload candidate passes on point estimates, with borderline uncertainty: "),
        sprintf(
          "%s with %s (%d ratings; %.0f per rater) \u2014 %s. %s",
          rec$BaseDesign, rec$Estimator, rec$RatingCells, rec$RatingsPerRater, rec$Decision, coverage(rec)
        )
      )
    } else {
      div(
        class = "rec-warn",
        tags$strong("No candidate met all thresholds. "),
        sprintf("%s (%s): %s. %s", rk$BaseDesign[1L], rk$Estimator[1L], rk$Decision[1L], coverage(rk[1L, ]))
      )
    }
  })

  output$populationSummary <- renderText({
    settings <- req(result())$simulation$settings
    req("MML" %in% settings$method)
    assumption <- switch(settings$mml_population,
      estimate = "mean and SD estimated",
      estimate_sd = "mean fixed at zero, SD estimated",
      estimate_mean = sprintf("mean estimated, SD fixed at %g", settings$mml_fixed_sd),
      sprintf("mean fixed at zero, SD fixed at %g", settings$mml_fixed_sd))
    sprintf("Generated ability: normal, mean %g, SD %g. Fitted MML population: %s.",
            settings$ability_mean, settings$ability_sd, assumption)
  })

  output$measurementReports <- renderUI({
    sim <- result()$simulation
    fair <- !is.null(sim$settings$reference_plan)
    diagnostics <- sim$diagnostics
    if (!fair && is.null(diagnostics)) {
      return(p("Choose Fair Average or Separation, Infit and Outfit under Additional results, then run the simulation."))
    }
    tagList(
      if (fair) tagList(h4("Fair Average"),
        p(sprintf("Expected rubric scores for the same %d equally weighted reference cells in every candidate. Errors are in rubric points. Intervals condition on the fitted calibration.",
                  nrow(sim$settings$reference_plan))),
        if (!is.null(sim$settings$bn_model))
          p("The reference truth sets subskill, halo and workload offsets to zero."),
        div(style = "overflow-x:auto", tableOutput("fairTable")),
        downloadButton("fairCSV", "Fair Average summary (.csv)", `data-planner-download` = "csv")),
      if (!is.null(diagnostics)) tagList(h4("Separation, Infit and Outfit"),
        selectInput("diagnostic_facet", "Facet", choices = unique(diagnostics$measures$Facet),
                    selected = "Rater", selectize = FALSE),
        selectInput("fit_basis", "Infit and Outfit basis",
                    choices = c("Plug-in" = "plugin", "Posterior-integrated (MML)" = "posterior"),
                    selectize = FALSE),
        p("Person separation describes distinguishable ability differences. Rater separation describes distinguishable severity differences. Model uses model SEs, and Real uses misfit-adjusted SEs."),
        p("Separation is summarized per replicate. Fit means average levels within replicate. Outside counts use finite level values below 0.70 or above 1.30 in inference-ready fits."),
        div(style = "overflow-x:auto", tableOutput("diagnosticTable")),
        downloadButton("diagnosticCSV", "All facets and both fit bases (.csv)", `data-planner-download` = "csv")),
      p(downloadButton("measurementRDS", "Full simulation and level results (.rds)", `data-planner-download` = "rds"))
    )
  })
  fair_report <- function() req(result()$fair_report)
  fit_report <- function() {
    x <- req(result()$fit_metrics)
    basis <- input$fit_basis %||% "plugin"
    x[is.na(x$LowerLimit) | x$Basis == basis, , drop = FALSE]
  }
  output$fairTable <- renderTable({
    x <- fair_report()
    data.frame(Design = x$Design, `Complete / planned` = paste(x$CompleteReplicates, x$PlannedReplicates, sep = "/"),
      RMSE = x$MeanRMSE, Bias = x$MeanBias,
      `Intervals / scores planned` = paste(x$IntervalsProvided, x$PlannedScores, sep = "/"),
      `Covered / provided` = x$ConditionalCoverage, `Covered / planned` = x$ProvidedAndCoveredRate,
      check.names = FALSE)
  }, digits = 3, na = "—")
  output$diagnosticTable <- renderTable({
    x <- fit_report()
    x <- x[x$Facet == (input$diagnostic_facet %||% "Rater"), , drop = FALSE]
    data.frame(Design = x$Design, Metric = x$Metric,
      `Reps evaluated / planned` = paste(x$EvaluatedReplicates, x$PlannedReplicates, sep = "/"),
      `Values evaluated / planned` = paste(x$EvaluatedValues, x$PlannedValues, sep = "/"),
      Mean = x$Mean, MCSE = x$MCSE, `Outside fraction` = x$OutsideRate, check.names = FALSE)
  }, digits = 3, na = "—")
  output$fairCSV <- downloadHandler("mfrmplanr_fair_average.csv",
    content = function(file) utils::write.csv(fair_report(), file, row.names = FALSE), contentType = "text/csv")
  output$diagnosticCSV <- downloadHandler("mfrmplanr_diagnostics.csv",
    content = function(file) utils::write.csv(req(result()$fit_metrics), file, row.names = FALSE), contentType = "text/csv")
  output$measurementRDS <- downloadHandler("mfrmplanr_simulation.rds",
    content = function(file) saveRDS(req(result())$simulation, file), contentType = "application/octet-stream")

  output$summaryKable <- renderUI({
    req(input$run_btn > 0L)
    HTML(mfrmplanr:::planner_format_kable(sim_res()$ranking))
  })

  output$downloadSummaryUI <- renderUI({
    req(input$run_btn > 0L)
    res <- sim_res()
    base_plans <- unique(res$ranking$BaseDesign)
    selected <- isolate(input$roster_plan_select)
    if (length(selected) != 1L || !selected %in% base_plans) selected <- base_plans[1L]
    div(
      class = "action-bar",
      div(downloadButton("downloadCSV", "Download Summary Table (.csv)", `data-planner-download` = "csv")),
      div(selectInput("roster_plan_select", "Assignment roster plan", choices = base_plans, selected = selected)),
      div(style = "margin-bottom: 15px;",
          downloadButton("downloadPostRoster", "Download Selected Assignment Roster (.csv)", `data-planner-download` = "csv",
                               `data-roster-select` = "roster_plan_select"))
    )
  })

  output$downloadCSV <- downloadHandler(
    filename = function() sprintf("mfrmplanr_summary_%s.csv", format(Sys.Date(), "%Y%m%d")),
    content = function(file) utils::write.csv(sim_res()$ranking, file, row.names = FALSE),
    contentType = "text/csv"
  )

  output$downloadPostRoster <- planner_roster_download(
    session, "downloadPostRoster",
    function() req(result())$base_comp$designs
  )

  output$tradeoffPlotly <- renderPlotly({
    req(input$run_btn > 0L)
    res <- sim_res()
    p <- mfrmplanr:::planner_tradeoff_ggplot(
      res$simulation, res$ranking,
      secondary_metric = input$sec_metric %||% "MeanRaterRMSE",
      target_rel = input$target_rel %||% 0.80,
      target_rater_rmse = input$target_rater_rmse %||% 0.20,
      palette = input$palette %||% "okabe_ito"
    )
    mfrmplanr:::mfrmplanr_to_plotly(p, tooltip = "text")
  })

  output$downloadPlot <- downloadHandler(
    filename = function() sprintf("mfrmplanr_tradeoff_%s.png", format(Sys.Date(), "%Y%m%d")),
    contentType = "image/png",
    content = function(file) {
      res <- sim_res()
      p <- mfrmplanr:::planner_tradeoff_ggplot(
        res$simulation, res$ranking,
        secondary_metric = input$sec_metric %||% "MeanRaterRMSE",
        target_rel = input$target_rel %||% 0.80,
        target_rater_rmse = input$target_rater_rmse %||% 0.20,
        palette = input$palette %||% "okabe_ito"
      )
      ggplot2::ggsave(file, p, width = 7.6, height = 5.4, dpi = 300, bg = "white")
    }
  )

  output$repDesignUI <- renderUI({
    req(input$run_btn > 0L)
    sim <- sim_res()$simulation
    runs <- sim$replicates
    attempted <- runs[runs$Attempted, , drop = FALSE]
    first <- attempted[!duplicated(attempted$Design), , drop = FALSE]
    if (!nrow(first)) return(tags$p("No fit was attempted: ", paste(unique(runs$Status), collapse = ", ")))
    choices <- stats::setNames(first$Design, sprintf("%s (replicate %d)", first$Design, first$Replicate))
    selectInput("rep_design", "Simulated candidate", choices = choices, selected = first$Design[1L])
  })

  output$repFitPlotly <- renderPlotly({
    req(input$run_btn > 0L)
    sim <- sim_res()$simulation
    runs <- sim$replicates
    dsn <- input$rep_design
    chosen <- which(runs$Attempted & runs$Design %in% dsn)[1L]
    req(!is.na(chosen))
    planner_plot(plot_representative_fit,
      sim,
      design = runs$Design[chosen],
      replicate = runs$Replicate[chosen],
      type = input$rep_plot_type %||% "wright",
      palette = input$palette %||% "okabe_ito",
      interactive = TRUE
    )
  })

  output$bnEstimatorUI <- renderUI({
    if (identical(input$bn_view_mode, "generator") || is.null(result())) return(NULL)
    methods <- result()$simulation$settings$method
    if (length(methods) > 1L) selectInput("bn_estimator", "Estimator for risk forecast",
      choices = c("Average across estimators" = "", methods), selected = "")
  })

  active_evidence <- reactive({
    evidence <- switch(
      input$bn_evidence_preset %||% "none",
      not_ready = list(CalibrationReady = "not_ready"),
      dropout   = list(RaterDropout = "present"),
      met       = list(TargetPrecisionMet = "met"),
      list()
    )
    method <- input$bn_estimator %||% ""
    if (nzchar(method) && !is.null(result()) && length(result()$simulation$settings$method) > 1L &&
        method %in% result()$simulation$settings$method) evidence$Estimator <- method
    evidence
  })

  output$bnPlot <- renderUI({
    pal <- input$palette %||% "okabe_ito"
    if (identical(input$bn_view_mode, "generator")) {
      comp <- current_comparison()
      # Faithful representation of actual user slider values (never substituting fake non-zero weights)
      bn_g <- mfrmplanr:::planner_make_bn_generator(
        comp,
        subskill_chain_weight = input$subskill_chain %||% 0,
        halo_sd = input$halo_sd %||% 0,
        workload_drift = input$workload_drift %||% 0,
        include_baseline_dag = TRUE
      )
      return(planner_plot(planner_bn_image, bn_g, alt = "Psychometric and halo generating network", palette = pal))
    }
    res <- if (is.null(result())) NULL else sim_res()
    bn_obj <- if (is.null(res)) bn_operational_risk() else res$bn_post
    comp <- if (is.null(res)) current_comparison() else res$base_comp
    dsn <- input$preview_design %||% names(comp$designs)[1L]
    if (!dsn %in% names(comp$designs)) dsn <- names(comp$designs)[1L]
    planner_plot(planner_bn_image, bn_obj, alt = "Operational risk network",
                 evidence = active_evidence(), comparison = comp, design = dsn, palette = pal)
  })

  output$bnQueryTable <- renderTable({
    if (identical(input$bn_view_mode, "generator")) {
      comp <- current_comparison()
      bn_g <- mfrmplanr:::planner_make_bn_generator(
        comp,
        subskill_chain_weight = input$subskill_chain %||% 0,
        halo_sd = input$halo_sd %||% 0,
        workload_drift = input$workload_drift %||% 0,
        include_baseline_dag = TRUE
      )
      cor_mat <- round(implied_bn_correlation(bn_g, ability_sd = input$sd_person %||% 1.0)$same_rater_correlation, 3)
      df <- as.data.frame(cor_mat)
      df <- cbind(Node = rownames(cor_mat), df)
      rownames(df) <- NULL
      return(df)
    }
    res <- if (is.null(result())) NULL else sim_res()
    bn_obj <- if (is.null(res)) bn_operational_risk() else res$bn_post
    comp <- if (is.null(res)) current_comparison() else res$base_comp
    dsn <- input$preview_design %||% names(comp$designs)[1L]
    if (!dsn %in% names(comp$designs)) dsn <- names(comp$designs)[1L]
    q <- query_bn_risk(bn_obj, evidence = active_evidence(), comparison = comp, design = dsn)$table
    q$Prior <- sprintf("%.1f%%", 100 * q$Prior)
    q$Posterior <- sprintf("%.1f%%", 100 * q$Posterior)
    q$Shift <- sprintf("%+.1f%%", 100 * q$Shift)
    q$MutualInfoTarget <- round(q$MutualInfoTarget, 4)
    q[, c("Node", "State", "Prior", "Posterior", "Shift", "MutualInfoTarget")]
  })

  # Its sole output already tracks the inputs; another reactive layer can
  # exhaust webR's WebKit stack when a facet slider changes.
  code_text <- function() {
    validate(need(length(input$methods) > 0L, "Select at least one estimator."))
    ef <- extra_facets_df()
    mfrmplanr:::planner_generate_code(
      p_vals = current_p_vals(),
      n_rater = input$n_rater %||% 6L,
      topology = input$topology %||% "spiral",
      raters_per_examinee = input$raters_per_person %||% 2L,
      anchor_examinees = input$anchor_persons %||% 6L,
      extra_df = ef,
      n_cat = input$n_cat %||% 5L,
      methods = input$methods,
      model = input$model %||% "RSM",
      step_facet = selected_step_facet(c(ef$name, "Rater")),
      reps = input$reps %||% 20L,
      ability_mean = input$mean_person %||% 0,
      mml_fixed_sd = assumed_sd(),
      sd_person = input$sd_person %||% 1.0,
      sd_rater = input$sd_rater %||% 0.40,
      rater_panel = input$rater_panel %||% "fixed",
      mml_population = input$mml_population %||% "estimate",
      target_rel = input$target_rel %||% 0.80,
      target_rater_rmse = input$target_rater_rmse %||% 0.20,
      subskill_chain_weight = input$subskill_chain %||% 0,
      halo_sd = input$halo_sd %||% 0,
      workload_drift = input$workload_drift %||% 0,
      use_bn_missingness = isTRUE(input$use_bn_missingness),
      bias_target = selected_bias(), measurement_reports = input$measurement_reports, fit_basis = input$fit_basis %||% "plugin",
      criterion_pair = criterion_pair(), contrast_half_width = input$criterion_goal %||% .2,
      seed = input$seed %||% 2026L
    )
  }

  output$scriptExport <- renderUI({
    # A static Pages site has no Shiny session route for downloads.
    code <- code_text()
    script <- enc2utf8(paste0(code, "\n"))
    href <- paste0("data:text/plain;charset=utf-8,",
                   utils::URLencode(script, reserved = TRUE, repeated = TRUE))
    tagList(
      tags$pre(code, id = "codeBlock"),
      tags$a(id = "downloadCode", class = "btn btn-default", href = href,
             download = "run_mfrmplanr_design.R", icon("download"), "Download Script (.R)")
    )
  })
}

shinyApp(ui = ui, server = server)

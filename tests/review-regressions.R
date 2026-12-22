library(mfrmplanr)

d <- expand.grid(Person = paste0("p", 1:6), Rater = c("r1", "r2"),
                 Criterion = c("A", "B"), stringsAsFactors = FALSE)
S <- diag(c(1, 9))
dimnames(S) <- list(c("A", "B"), c("A", "B"))
project <- function(roster, variance, weights = c(A = .9, B = .1)) {
  project_incomplete_dstudy(roster, var_person = variance, weights = weights)
}
idx <- c("B", "A")
ref <- project(d, S)
stopifnot(isTRUE(all.equal(ref, project(d, S[idx, idx]))),
          isTRUE(all.equal(ref, project(d, c(B = 9, A = 1)))),
          abs(ref$UniverseVar - .9) < 1e-12)
partial <- subset(d, !(Person == "p1" & Criterion == "A"))
z <- project(partial, S)
stopifnot(z$MissingCompositePersons == 1L, all(is.na(z[c("G_Raw","Phi_Raw","G_Calibrated","AbsSEM_Calibrated")])),
          is.finite(project(partial, S, c(A=0, B=1))$G_Raw))

links <- plan_intervention_power(20, n_raters = 6, n_criteria = 4, panel_confounded = TRUE,
                                 bridge_examinees = 2)$summary
stopifnot(abs(links$AnalyticalPower - .11809632) < 1e-6, is.infinite(links$RequiredNPerGroup))
for (kind in c("two_group", "paired_pre_post")) {
  for (panel in c(FALSE, TRUE)) {
    call_power <- function(n) plan_intervention_power(n, design_type = kind, effect_size = .8,
      panel_confounded = panel, bridge_examinees = 12L)$summary
    minimum <- call_power(24L)$RequiredNPerGroup
    pair <- call_power(c(minimum - 1L, minimum))
    stopifnot(identical(pair$MeetsTargetPower, c(FALSE, TRUE)), all(pair$RequiredNPerGroup == minimum))
  }
}

scheduled <- data.frame(Person = c("p1","p2"), Rater = c("r1","r2"))
scored <- expand.grid(Person = scheduled$Person, Rater = scheduled$Rater, stringsAsFactors = FALSE)
scored$Score <- c(0, 2, 1, NA)
audit <- audit_scoring_progress(scheduled, scored)
stopifnot(audit$overview$CompletedAssignments == 1, audit$overview$AdditionalAssignments == 2,
          audit$overview$CompletionRate == .5, audit$overview$ConnectedNow,
          all(audit$raters$CompletionRate <= 1))

rows <- data.frame(Design="D", Replicate=1:2, Estimate=c(2,-2), Truth=c(2,-2),
                   Lower=c(1.995,-2.005), Upper=c(2.005,-1.995), SE=.005/1.96,
                   Provided=TRUE, Covered=TRUE)
settings <- list(thresholds=c(-1,0,1), ability_sd=1)
mapped <- mfrmplanr:::logit_contrast_to_reporting_rows(rows, list(settings=settings))
stopifnot(all(mapped$Covered), identical(mapped$Estimate, mapped$Truth),
          abs(mapped$Truth[1] - 1.211438) < 1e-5, all(mapped$SE > 0),
          abs(mapped$Truth[1] + mapped$Truth[2]) < 1e-12)

if (requireNamespace("mfrmr", quietly = TRUE) && utils::packageVersion("mfrmr") >= "0.4.1") {
  split <- rbind(transform(subset(d, Person %in% c("p1","p2","p3")), Rater = paste0(Rater,"A")),
                 transform(subset(d, !Person %in% c("p1","p2","p3")), Rater = paste0(Rater,"B")))
  sev <- c(r1A=-.3,r2A=-.1,r1B=.1,r2B=.3)
  grid <- compare_rating_designs(list(split=split))
  screen <- function(anchors) screen_candidate_designs(grid, thresholds = c(-1,0,1),
    criterion_difficulty=c(A=0,B=0), rater_severity=sev, rater_anchors=sev[anchors])$table
  stopifnot(!screen(c("r1A","r2A"))$AnalyticalPass, screen(c("r1A","r2B"))$AnalyticalPass)
  mc <- function(sd) plan_intervention_power(24L, n_raters=4L, n_criteria=3L,
    n_tasks=1L, sd_person_task=sd, nsim=2L, seed=55L)$monte_carlo
  stopifnot(!isTRUE(all.equal(mc(0)$MC_Bias_EAP, mc(2)$MC_Bias_EAP)))
  dr <- simulate_drift_design(nsim=1L)$summary
  stopifnot(identical(dr$DailyAnchors, c(0L,4L,8L)),
            all(dr$RatingCells == (24+dr$DailyAnchors)*4*2*3),
            identical(dr$DriftMaxIterations, rep(60L, 3L)),
            identical(dr$DriftEBMethod, rep("em_laplace", 3L)))

  # Seeds from the convergence study exercise each control independently.
  longer <- simulate_drift_design(daily_anchors = 0L, nsim = 1L, seed = 2208001L,
                                  maxit = 300)
  direct <- simulate_drift_design(daily_anchors = 0L, nsim = 1L, seed = 2208013L,
                                  eb_method = "full_laplace")
  stopifnot(longer$summary$DriftEvaluated == 1L, direct$summary$DriftEvaluated == 1L,
            identical(longer$settings$maxit, 300L), longer$summary$DriftMaxIterations == 300L,
            identical(direct$settings$eb_method, "full_laplace"),
            direct$summary$DriftEBMethod == "full_laplace")
  drift_boundary <- function(n, threshold) {
    simulate_drift_design(n_waves=4L, examinees_per_wave=12L, n_raters=4L,
      daily_anchors=2L, drift_mode="linear", drift_sd=.15, drifting_raters=n,
      drift_threshold=threshold, eb_method="full_laplace", nsim=1L, seed=2208001L)$summary
  }
  stable <- drift_boundary(0L, 0)
  at_cut <- drift_boundary(4L, .30)
  below_cut <- drift_boundary(4L, .30000001)
  stopifnot(is.na(stable$DriftDetectionRate), stable$DriftDetectionEvaluated==0L,
            stable$StableFalseFlagEvaluated==1L, is.finite(stable$StableRaterFalseFlagRate),
            at_cut$DriftDetectionEvaluated==1L, is.finite(at_cut$DriftDetectionRate),
            at_cut$StableFalseFlagEvaluated==0L, is.na(at_cut$StableRaterFalseFlagRate),
            below_cut$DriftDetectionEvaluated==0L, below_cut$StableFalseFlagEvaluated==1L)
  for (arg in list(list(daily_anchors=numeric(0)), list(daily_anchors=-.1), list(daily_anchors=1.5),
                   list(drifting_raters=-1), list(drifting_raters=7), list(n_cat=1L),
                   list(drift_threshold=-.01), list(drift_sd=NA_real_))) {
    stopifnot(inherits(try(do.call(simulate_drift_design,arg),silent=TRUE),"try-error"))
  }
  for (invalid in list(4L, 301L, 5.5, NA_integer_, c(60L, 90L))) {
    stopifnot(inherits(try(simulate_drift_design(maxit = invalid), silent = TRUE), "try-error"))
  }
  stopifnot(inherits(try(simulate_drift_design(eb_method = "unknown"), silent = TRUE), "try-error"))

  g <- create_candidate_grid(40L,4L,c("A","B","C"), topology="crossed")
  pars <- list(comparison=g,thresholds=c(-1,0,1), rater_severity=c(r1=-.3,r2=-.1,r3=.1,r4=.3),
    criterion_difficulty=c(A=-.5,B=0,C=.5),rater_contrasts=list(pair=c(r1=-1,r4=1)),
    keep_diagnostics=TRUE,method="MML",nsim=1L,seed=42L)
  for (remedy in c("bundle_sum","testlet_mml")) {
    sim <- do.call(simulate_rating_designs,c(pars,list(halo_remedy=remedy, cell_missing=.02)))
    fit <- fit_design_replicate(sim)
    people <- subset(sim$diagnostics$measures, Facet == "Person")
    stopifnot(max(abs(people$Estimate - fit$person$Estimate[match(people$Level,fit$person$Person)])) < 1e-6)
    if (remedy == "bundle_sum") {
      stopifnot(nrow(fit$encoding$retained_data) < 160L)
    } else {
      stopifnot(inherits(fit,"mfrm_testlet"), abs(fit$testlet_variance[1L]-sim$replicates$TestletVariance1)<1e-6,
                isTRUE(sim$settings$verify_quadrature), isTRUE(sim$replicates$QuadratureVerified),
                isTRUE(sim$replicates$QuadratureStable), isTRUE(fit$checks$QuadratureVerified),
                nrow(people) == 40L, all(is.finite(people$Estimate)))
      old <- sim
      old$settings$verify_quadrature <- NULL
      replay <- fit_design_replicate(old)
      stopifnot(!isTRUE(replay$checks$QuadratureVerified),
                "quadrature_not_verified" %in% replay$readiness$reason_codes)
      if (requireNamespace("ggplot2", quietly=TRUE)) {
        p <- plot_representative_fit(fit, type="wright")
        stopifnot(inherits(p,"ggplot"), nrow(p$data)==nrow(fit$person)+nrow(fit$facets),
                  is.null(p$labels$title), is.null(p$labels$subtitle), is.null(p$labels$caption),
                  identical(attr(p,"mfrmplanr_notes"), "Random-testlet MML"))
      }
    }
  }
  pars$nsim <- 3L
  sim_batch <- do.call(simulate_rating_designs,c(pars,list(halo_remedy="testlet_mml")))
  legacy <- sim_batch
  legacy$replicates$TestletBatchStart <- NULL
  for (saved in list(sim_batch, legacy)) {
    fit <- fit_design_replicate(saved, replicate=3L)
    stopifnot(abs(fit$testlet_variance[[1L]] - saved$replicates$TestletVariance1[3L]) < 1e-8,
              isTRUE(fit$checks$QuadratureVerified), all(saved$replicates$QuadratureVerified))
  }
  sim <- do.call(simulate_rating_designs,c(pars,list(se_type="sandwich")))
  stopifnot(grepl("sandwich_covariance",format_ademp_report(sim),fixed=TRUE))
}

# Extended rater-effect planning: GMFRM rater discrimination slopes, Rater-PCM
# threshold centrality/extremity, cut-score boundary distortion, and multi-wave
# session rater drift (linked to mfrmr::fit_mfrm and mfrmr::fit_mfrm_drift).

make_rater_slopes <- function(raters, slope_sd = 0.25) {
  # Exact geometric-mean-one rater discrimination slopes: sum(log(alpha_r)) = 0
  raters <- as.character(raters)
  if (!length(raters)) return(stats::setNames(numeric(0), character(0)))
  if (!is.numeric(slope_sd) || length(slope_sd) != 1L || !is.finite(slope_sd) || slope_sd < 0) {
    stop("`slope_sd` must be a nonnegative finite scalar (SD of log-slopes).", call. = FALSE)
  }
  log_a <- exact_sd_quantiles(raters, slope_sd)
  stats::setNames(exp(log_a), raters)
}

make_centrality_thresholds <- function(raters, base_thresholds, centrality_sd = 0.35) {
  # Rater-PCM interior-category pull (kappa_r > 0 widens outer thresholds so middle
  # categories expand; kappa_r < 0 produces extremity scoring) with sum_k tau_{rk} = 0.
  raters <- as.character(raters)
  base_t <- as.double(base_thresholds) - mean(base_thresholds)
  K <- length(base_t)
  if (K < 2L) {
    stop("`base_thresholds` must have at least 2 step thresholds (>= 3 categories) for centrality.",
         call. = FALSE)
  }
  if (!is.numeric(centrality_sd) || length(centrality_sd) != 1L || !is.finite(centrality_sd) || centrality_sd < 0) {
    stop("`centrality_sd` must be a nonnegative finite scalar.", call. = FALSE)
  }
  kappa <- exact_sd_quantiles(raters, centrality_sd)
  u_k <- seq(-1, 1, length.out = K)
  stats::setNames(lapply(raters, function(rn) {
    as.double(base_t + kappa[[rn]] * u_k)
  }), raters)
}

cut_boundary_warp <- function(theta_vec, cut_shift = NULL) {
  # Smooth localized leniency (shift > 0) or reluctance/strictness (shift < 0)
  # around a declared latent passing boundary `cut` within `bandwidth`.
  if (is.null(cut_shift)) return(numeric(length(theta_vec)))
  if (!is.list(cut_shift) || !all(c("cut", "shift") %in% names(cut_shift))) {
    stop("`cut_shift` must be NULL or `list(cut = ..., shift = ..., bandwidth = ...)`.", call. = FALSE)
  }
  c_val <- as.double(cut_shift$cut)[1L]
  s_val <- as.double(cut_shift$shift)[1L]
  bw <- as.double(cut_shift$bandwidth %||% 0.45)[1L]
  if (!is.finite(c_val) || !is.finite(s_val) || !is.finite(bw) || bw <= 0) {
    stop("`cut_shift` needs finite `cut`, finite `shift`, and positive `bandwidth`.", call. = FALSE)
  }
  if (s_val == 0) return(numeric(length(theta_vec)))
  s_val * exp(-0.5 * ((theta_vec - c_val) / bw)^2)
}

simulate_rater_effects <- function(comparison,
                                   n_cat = 5L,
                                   rating_min = 1L,
                                   ability_sd = 1.0,
                                   rater_sd = 0.40,
                                   criterion_sd = 0.30,
                                   rater_slope_sd = 0.0,
                                   centrality_sd = 0.0,
                                   cut_shift = NULL,
                                   cut = 0.0,
                                   borderline_band = 0.40,
                                   fit_models = c("RSM", "PCM_Rater", "GMFRM"),
                                   method = "MML",
                                   slope_prior_sd = 0.50,
                                   nsim = 10L,
                                   seed = 2026L) {
  # Paired Monte Carlo comparison of fitting RSM, Rater-PCM, and GMFRM
  # (`model = "GPCM", slope_facet = "Rater"`) when raters exhibit differential
  # discrimination, threshold centrality/extremity, or cut-boundary shifts.
  if (is.data.frame(comparison)) comparison <- compare_rating_designs(list(Design1 = comparison))
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs() or create_candidate_grid().", call. = FALSE)
  }
  if (!requireNamespace("mfrmr", quietly = TRUE) || utils::packageVersion("mfrmr") < "0.4.0") {
    stop("`simulate_rater_effects()` requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
  }
  fit_models <- unique(vapply(fit_models, match.arg, character(1), choices = c("RSM", "PCM_Rater", "GMFRM")))
  method <- match.arg(method, c("MML", "JML"))
  if (!whole_number(n_cat) || n_cat < 3L) stop("`n_cat` must be an integer >= 3.", call. = FALSE)
  if (!whole_number(nsim) || nsim < 1L) stop("`nsim` must be a positive integer.", call. = FALSE)

  old_seed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    } else assign(".Random.seed", old_seed, envir = globalenv())
  }, add = TRUE)
  set.seed(as.integer(seed))

  combined <- do.call(rbind, unname(comparison$designs))
  all_raters <- sort(unique(combined$Rater), method = "radix")
  ctx_facets <- comparison$context_facets

  base_steps <- seq(-1.2, 1.2, length.out = as.integer(n_cat) - 1L)
  base_steps <- base_steps - mean(base_steps)
  r_sev <- exact_sd_quantiles(all_raters, rater_sd)
  r_slopes <- make_rater_slopes(all_raters, rater_slope_sd)
  r_steps_list <- if (centrality_sd > 0) {
    make_centrality_thresholds(all_raters, base_steps, centrality_sd)
  } else {
    stats::setNames(replicate(length(all_raters), base_steps, simplify = FALSE), all_raters)
  }

  ctx_eff <- lapply(stats::setNames(ctx_facets, ctx_facets), function(f) {
    exact_sd_quantiles(sort(unique(combined[[f]]), method = "radix"), criterion_sd)
  })

  K <- as.integer(n_cat) - 1L
  k_seq <- 0:K
  r_min <- as.integer(rating_min)
  r_max <- r_min + K

  # True Fair Average at an idealized unit-slope, zero-centrality, zero-cut-warp reference rubric
  cum_base <- c(0, cumsum(base_steps))
  eval_true_fair <- function(theta_v) {
    logits <- outer(theta_v, k_seq) - matrix(cum_base, nrow = length(theta_v), ncol = K + 1L, byrow = TRUE)
    ex <- exp(logits - do.call(pmax, as.data.frame(logits)))
    as.double((ex / rowSums(ex)) %*% (r_min + k_seq))
  }
  fair_cut <- eval_true_fair(as.double(cut)[1L])

  summary_rows <- list()
  for (d_name in names(comparison$designs)) {
    d <- comparison$designs[[d_name]]
    p_ids <- sort(unique(d$Person), method = "radix")
    d_raters <- sort(unique(d$Rater), method = "radix")
    P <- length(p_ids)
    N <- nrow(d)
    p_idx <- match(d$Person, p_ids)
    r_idx_all <- match(d$Rater, all_raters)
    facets_fit <- c("Rater", ctx_facets)

    ctx_row_off <- numeric(N)
    for (f in ctx_facets) ctx_row_off <- ctx_row_off + unname(ctx_eff[[f]][d[[f]]])
    row_cum_steps <- t(vapply(d$Rater, function(rn) c(0, cumsum(r_steps_list[[rn]])), numeric(K + 1L)))
    row_alpha <- unname(r_slopes[d$Rater])

    # Generate all `nsim` datasets once so RSM, PCM_Rater, and GMFRM are evaluated on identical scores!
    sim_Y <- matrix(0L, nrow = N, ncol = as.integer(nsim))
    sim_theta <- matrix(0, nrow = P, ncol = as.integer(nsim))
    for (rep_i in seq_len(as.integer(nsim))) {
      th <- stats::rnorm(P, 0, ability_sd)
      sim_theta[, rep_i] <- th
      warp_p <- cut_boundary_warp(th, cut_shift)
      eta_base <- th[p_idx] + warp_p[p_idx] - unname(r_sev[r_idx_all]) - ctx_row_off
      # GMFRM full-predictor specification: log P(Y = k) propto alpha_r * (k * eta_base - cum_step_{rk})
      logits <- row_alpha * (outer(eta_base, k_seq) - row_cum_steps)
      ex <- exp(logits - do.call(pmax, as.data.frame(logits)))
      probs <- ex / rowSums(ex)
      u_v <- stats::runif(N)
      cdf <- matrix(0, nrow = N, ncol = K)
      acc <- numeric(N)
      for (k_i in seq_len(K)) {
        acc <- acc + probs[, k_i]
        cdf[, k_i] <- acc
      }
      sim_Y[, rep_i] <- r_min + rowSums(u_v > cdf)
    }

    for (fm in fit_models) {
      conv_v <- logical(nsim)
      p_rmse <- p_r2 <- r_rmse <- sl_rmse <- f_rmse <- numeric(nsim)
      cut_acc <- b_fpr <- b_fnr <- numeric(nsim)
      p_rmse[] <- p_r2[] <- r_rmse[] <- sl_rmse[] <- f_rmse[] <- cut_acc[] <- b_fpr[] <- b_fnr[] <- NA_real_

      for (rep_i in seq_len(as.integer(nsim))) {
        dat_i <- d
        dat_i$Score <- sim_Y[, rep_i]
        th_true <- sim_theta[, rep_i]
        f_true <- eval_true_fair(th_true)

        fit_i <- tryCatch(suppressWarnings({
          if (fm == "RSM") {
            mfrmr::fit_mfrm(dat_i, person = "Person", facets = facets_fit, score = "Score",
                            model = "RSM", method = method, rating_min = r_min, rating_max = r_max)
          } else if (fm == "PCM_Rater") {
            mfrmr::fit_mfrm(dat_i, person = "Person", facets = facets_fit, score = "Score",
                            model = "PCM", step_facet = "Rater", method = method,
                            rating_min = r_min, rating_max = r_max)
          } else {
            ctrl_g <- if (!is.null(slope_prior_sd)) list(slope_prior_sd = slope_prior_sd) else list()
            mfrmr::fit_mfrm(dat_i, person = "Person", facets = facets_fit, score = "Score",
                            model = "GPCM", slope_facet = "Rater", method = method,
                            rating_min = r_min, rating_max = r_max, control = ctrl_g)
          }
        }), error = function(e) NULL)

        if (is.null(fit_i) || !isTRUE(fit_i$converged) || (!is.null(fit_i$error) && nzchar(fit_i$error))) next
        conv_v[rep_i] <- TRUE
        mp <- match(p_ids, fit_i$person$Person)
        th_hat <- fit_i$person$Estimate[mp]
        ok_p <- is.finite(th_hat)
        if (sum(ok_p) >= 3L) {
          # Center shift for commensurability across models
          th_c <- th_hat[ok_p] - mean(th_hat[ok_p]) + mean(th_true[ok_p])
          p_rmse[rep_i] <- sqrt(mean((th_c - th_true[ok_p])^2))
          if (stats::sd(th_hat[ok_p]) > 0 && stats::sd(th_true[ok_p]) > 0) {
            p_r2[rep_i] <- stats::cor(th_hat[ok_p], th_true[ok_p])^2
          }
        }

        sub_r <- fit_i$facets[fit_i$facets$Facet == "Rater", , drop = FALSE]
        mr_idx <- match(d_raters, sub_r$Level)
        r_hat <- sub_r$Estimate[mr_idx]
        if (all(is.finite(r_hat))) {
          r_tr_sub <- r_sev[d_raters] - mean(r_sev[d_raters])
          r_rmse[rep_i] <- sqrt(mean(((r_hat - mean(r_hat)) - r_tr_sub)^2))
        }

        if (fm == "GMFRM" && is.data.frame(fit_i$slopes)) {
          sub_s <- fit_i$slopes[fit_i$slopes$Facet == "Rater", , drop = FALSE]
          ms_idx <- match(d_raters, sub_s$Level)
          a_hat <- sub_s$Estimate[ms_idx]
          if (all(is.finite(a_hat))) {
            a_tr <- r_slopes[d_raters] / exp(mean(log(r_slopes[d_raters])))
            sl_rmse[rep_i] <- sqrt(mean((a_hat - a_tr)^2))
          }
        } else {
          # Implied unit-slope error when fitting RSM / PCM_Rater to non-unit truth
          a_tr <- r_slopes[d_raters] / exp(mean(log(r_slopes[d_raters])))
          sl_rmse[rep_i] <- sqrt(mean((1 - a_tr)^2))
        }

        fm_hat <- fit_i$person$FairM[mp]
        if (all(is.finite(fm_hat))) {
          f_rmse[rep_i] <- sqrt(mean((fm_hat - f_true)^2))
          pass_tr <- f_true >= fair_cut
          pass_est <- fm_hat >= fair_cut
          cut_acc[rep_i] <- mean(pass_tr == pass_est)
          near_cut <- abs(th_true - cut) <= borderline_band
          if (any(near_cut & !pass_tr)) {
            b_fpr[rep_i] <- mean(pass_est[near_cut & !pass_tr])
          }
          if (any(near_cut & pass_tr)) {
            b_fnr[rep_i] <- mean(!pass_est[near_cut & pass_tr])
          }
        }
      }

      summary_rows[[length(summary_rows) + 1L]] <- data.frame(
        Design = d_name,
        FitModel = fm,
        Estimator = method,
        Planned = as.integer(nsim),
        Converged = sum(conv_v),
        MeanPersonR2 = finite_mean(p_r2),
        MeanPersonRMSE = finite_mean(p_rmse),
        MeanRaterRMSE = finite_mean(r_rmse),
        MeanSlopeRMSE = finite_mean(sl_rmse),
        MeanFairRMSE = finite_mean(f_rmse),
        CutAccuracy_Fair = finite_mean(cut_acc),
        BorderlineFPR = finite_mean(b_fpr),
        BorderlineFNR = finite_mean(b_fnr),
        stringsAsFactors = FALSE
      )
    }
  }

  out_df <- do.call(rbind, summary_rows)
  rownames(out_df) <- NULL
  structure(
    list(
      summary = out_df,
      generating = list(
        rater_severity = r_sev,
        rater_slopes = r_slopes,
        rater_thresholds = r_steps_list,
        cut_shift = cut_shift,
        cut = cut,
        fair_cut = fair_cut
      )
    ),
    class = "mfrmplanr_rater_effects"
  )
}

print.mfrmplanr_rater_effects <- function(x, digits = 3L, ...) {
  cat("Extended Rater-Effect Model Comparison (RSM vs. Rater-PCM vs. GMFRM)\n")
  disp <- x$summary
  nc <- vapply(disp, is.numeric, logical(1))
  disp[nc] <- lapply(disp[nc], round, digits = digits)
  print(disp, row.names = FALSE)
  invisible(x)
}

simulate_drift_design <- function(n_waves = 4L,
                                  examinees_per_wave = 24L,
                                  n_raters = 6L,
                                  raters_per_examinee = 2L,
                                  daily_anchors = c(0L, 4L, 8L),
                                  n_criteria = 3L,
                                  n_cat = 5L,
                                  rating_min = 1L,
                                  ability_sd = 1.0,
                                  rater_sd = 0.35,
                                  drift_mode = c("ar1", "linear", "shock"),
                                  drift_sd = 0.25,
                                  drift_rho = 0.85,
                                  drifting_raters = 2L,
                                  drift_threshold = 0.30,
                                  nsim = 5L,
                                  seed = 2026L,
                                  maxit = 60L,
                                  eb_method = c("em_laplace", "full_laplace")) {
  # Plans multi-wave / multi-day scoring sessions with `daily_anchors` benchmark
  # scripts scored across waves, comparing static MFRM vs dynamic Markov drift
  # MFRM (`mfrmr::fit_mfrm_drift`) on trajectory recovery, FairM, and drift flags.
  drift_mode <- match.arg(drift_mode)
  eb_method <- match.arg(eb_method)
  if (!whole_number(maxit) || maxit < 5L || maxit > 300L) {
    stop("`maxit` must be an integer between 5 and 300.", call. = FALSE)
  }
  maxit <- as.integer(maxit)
  if (!requireNamespace("mfrmr", quietly = TRUE) || utils::packageVersion("mfrmr") < "0.4.0") {
    stop("`simulate_drift_design()` requires 'mfrmr' (>= 0.4.0).", call. = FALSE)
  }
  for (nm in c("n_waves", "examinees_per_wave", "n_raters", "raters_per_examinee", "n_criteria", "n_cat", "nsim")) {
    val <- get(nm, inherits = FALSE)
    if (!whole_number(val) || val < 1L) stop("`", nm, "` must be a positive whole number.", call. = FALSE)
  }
  if (n_waves < 2L) stop("`n_waves` must be >= 2.", call. = FALSE)
  if (raters_per_examinee < 2L || raters_per_examinee > n_raters) {
    stop("`raters_per_examinee` must lie in 2..n_raters.", call. = FALSE)
  }
  if (n_cat < 2L) stop("`n_cat` must be at least 2.", call. = FALSE)
  if (!whole_number(drifting_raters) || drifting_raters < 0L || drifting_raters > n_raters)
    stop("`drifting_raters` must be a whole number from 0 to n_raters.", call. = FALSE)
  if (!is.numeric(daily_anchors) || !is.null(dim(daily_anchors)) || !length(daily_anchors) ||
      any(!is.finite(daily_anchors)) || any(daily_anchors < 0 | daily_anchors != trunc(daily_anchors)) ||
      any(daily_anchors > .Machine$integer.max - examinees_per_wave))
    stop("`daily_anchors` must contain nonnegative whole counts that fit the wave roster.", call. = FALSE)
  for (nm in c("drift_threshold", "drift_sd")) {
    value <- get(nm, inherits = FALSE)
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0)
      stop("`", nm, "` must be a finite nonnegative number.", call. = FALSE)
  }
  anc_candidates <- unique(as.integer(daily_anchors))

  old_seed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    } else assign(".Random.seed", old_seed, envir = globalenv())
  }, add = TRUE)
  set.seed(as.integer(seed))

  Tn <- as.integer(n_waves)
  Pw <- as.integer(examinees_per_wave)
  Rn <- as.integer(n_raters)
  mr <- as.integer(raters_per_examinee)
  Cn <- as.integer(n_criteria)
  K <- as.integer(n_cat) - 1L
  r_min <- as.integer(rating_min)
  k_seq <- 0:K
  wave_labels <- paste0("W", seq_len(Tn))
  r_ids <- paste0("r", seq_len(Rn))
  c_ids <- sprintf("Cr%02d", seq_len(Cn))

  base_steps <- seq(-1.2, 1.2, length.out = K)
  base_steps <- base_steps - mean(base_steps)
  cum_s <- c(0, cumsum(base_steps))
  r_base <- exact_sd_quantiles(r_ids, rater_sd)
  c_dif <- exact_sd_quantiles(c_ids, 0.25)
  drift_r_idx <- seq_len(drifting_raters)

  eval_fair_wave1 <- function(theta_v, b_r_wave1) {
    acc <- numeric(length(theta_v))
    for (r in seq_len(Rn)) {
      logits <- outer(theta_v - b_r_wave1[r], k_seq) - matrix(cum_s, nrow = length(theta_v), ncol = K + 1L, byrow = TRUE)
      ex <- exp(logits - do.call(pmax, as.data.frame(logits)))
      acc <- acc + as.double((ex / rowSums(ex)) %*% (r_min + k_seq))
    }
    acc / Rn
  }

  rows_out <- lapply(anc_candidates, function(n_anc) {
    # Build wave-by-wave spiral roster + `n_anc` benchmark examinees scored in EVERY wave
    wave_dfs <- vector("list", Tn)
    for (w in seq_len(Tn)) {
      d_w <- create_rating_design(
        n_examinees = Pw + n_anc, n_raters = Rn, criteria = c_ids,
        raters_per_examinee = mr, topology = "spiral"
      )
      person_index <- match(d_w$Person, paste0("p", seq_len(Pw + n_anc)))
      d_w$Person <- ifelse(person_index <= n_anc, paste0("anc_", d_w$Person),
                           paste0("w", w, "_p", person_index - n_anc))
      d_w$Wave <- wave_labels[w]
      wave_dfs[[w]] <- d_w
    }
    roster <- do.call(rbind, wave_dfs)
    rownames(roster) <- NULL
    p_all <- unique(roster$Person)
    P_tot <- length(p_all)
    p_idx <- match(roster$Person, p_all)
    r_idx <- match(roster$Rater, r_ids)
    w_idx <- match(roster$Wave, wave_labels)
    c_idx <- match(roster$Criterion, c_ids)

    traj_rmse_static <- traj_rmse_drift <- numeric(nsim)
    fair_rmse_static <- fair_rmse_drift <- numeric(nsim)
    det_rate <- false_flag_rate <- numeric(nsim)
    traj_rmse_static[] <- traj_rmse_drift[] <- fair_rmse_static[] <- fair_rmse_drift[] <- NA_real_
    det_rate[] <- false_flag_rate[] <- NA_real_

    for (rep_i in seq_len(as.integer(nsim))) {
      # Construct R x Tn rater severity trajectory beta_rt
      beta_rt <- matrix(r_base, nrow = Rn, ncol = Tn, dimnames = list(r_ids, wave_labels))
      peak_change <- numeric(Rn)
      for (r in drift_r_idx) {
        sgn <- if (r %% 2L == 1L) 1 else -1
        if (drift_mode == "linear") {
          change <- sgn * seq(0, drift_sd * sqrt(Tn), length.out = Tn)
        } else if (drift_mode == "shock") {
          change <- c(rep(0, floor(Tn / 2)), rep(sgn * max(drift_threshold + 0.15, 2 * drift_sd), Tn - floor(Tn / 2)))
        } else {
          change <- numeric(Tn)
          for (t in 2:Tn) {
            change[t] <- drift_rho * change[t - 1L] + stats::rnorm(1L, sgn * 0.5 * drift_sd, drift_sd)
          }
        }
        beta_rt[r, ] <- r_base[r] + change
        peak_change[r] <- max(abs(change))
      }

      th_true <- stats::rnorm(P_tot, 0, ability_sd)
      eta <- th_true[p_idx] - beta_rt[cbind(r_idx, w_idx)] - c_dif[c_idx]
      logits <- outer(eta, k_seq) - matrix(cum_s, nrow = nrow(roster), ncol = K + 1L, byrow = TRUE)
      ex <- exp(logits - do.call(pmax, as.data.frame(logits)))
      probs <- ex / rowSums(ex)
      u_v <- stats::runif(nrow(roster))
      cdf <- matrix(0, nrow = nrow(roster), ncol = K)
      acc <- numeric(nrow(roster))
      for (k_i in seq_len(K)) { acc <- acc + probs[, k_i]; cdf[, k_i] <- acc }
      dat_i <- roster
      dat_i$Score <- as.integer(r_min + rowSums(u_v > cdf))

      f_true <- eval_fair_wave1(th_true, beta_rt[, 1L])

      # 1. Static MFRM (ignoring wave drift)
      fit_st <- tryCatch(suppressWarnings(mfrmr::fit_mfrm(
        dat_i, person = "Person", facets = c("Rater", "Criterion"), score = "Score",
        model = "RSM", method = "MML", rating_min = r_min, rating_max = r_min + K
      )), error = function(e) NULL)
      if (!is.null(fit_st) && isTRUE(fit_st$converged)) {
        sub_r <- fit_st$facets[fit_st$facets$Facet == "Rater", , drop = FALSE]
        b_st <- sub_r$Estimate[match(r_ids, sub_r$Level)]
        b_st_mat <- matrix(b_st - mean(b_st), nrow = Rn, ncol = Tn)
        b_tr_c <- beta_rt - mean(beta_rt[, 1L])
        traj_rmse_static[rep_i] <- sqrt(mean((b_st_mat - b_tr_c)^2))
        fm_st <- fit_st$person$FairM[match(p_all, fit_st$person$Person)]
        if (all(is.finite(fm_st))) fair_rmse_static[rep_i] <- sqrt(mean((fm_st - f_true)^2))
      }

      # 2. Dynamic Markov Empirical-Bayes Drift MFRM (`mfrmr::fit_mfrm_drift`)
      fit_dr <- tryCatch(suppressWarnings(mfrmr::fit_mfrm_drift(
        dat_i, person = "Person", rater = "Rater", time = "Wave", score = "Score",
        facets = "Criterion", score_levels = r_min:(r_min + K),
        model = "RSM", drift_mode = "markov_homo", quad_points = 81L,
        drift_threshold = drift_threshold, maxit = maxit, eb_method = eb_method
      )), error = function(e) NULL)
      if (!is.null(fit_dr) && isTRUE(fit_dr$checks$NumericalReady)) {
        b_dr <- fit_dr$matrices$beta_rt[r_ids, wave_labels, drop = FALSE]
        b_dr_c <- b_dr - mean(b_dr[, 1L])
        b_tr_c <- beta_rt - mean(beta_rt[, 1L])
        traj_rmse_drift[rep_i] <- sqrt(mean((b_dr_c - b_tr_c)^2))

        pr_dr <- tryCatch(stats::predict(fit_dr, type = "fair_score", ref_time = 1L), error = function(e) NULL)
        if (is.data.frame(pr_dr)) {
          fm_dr <- pr_dr$FairM[match(p_all, pr_dr$Person)]
          if (all(is.finite(fm_dr))) fair_rmse_drift[rep_i] <- sqrt(mean((fm_dr - f_true)^2))
        }

        rd_tbl <- fit_dr$rater_drift_table
        if (is.data.frame(rd_tbl) && "Flagged" %in% names(rd_tbl)) {
          fl <- rd_tbl$Flagged[match(r_ids, rd_tbl$Rater)]
          true_drifted <- peak_change > 0 & peak_change >= drift_threshold
          if (any(true_drifted)) det_rate[rep_i] <- mean(fl[true_drifted])
          if (any(!true_drifted)) false_flag_rate[rep_i] <- mean(fl[!true_drifted])
        }
      }
    }

    data.frame(
      DailyAnchors = n_anc,
      Waves = Tn,
      TotalExaminees = P_tot,
      RatingCells = nrow(roster),
      PlannedReplicates = as.integer(nsim),
      StaticEvaluated = sum(is.finite(traj_rmse_static)),
      DriftEvaluated = sum(is.finite(traj_rmse_drift)),
      TrajectoryRMSE_Static = finite_mean(traj_rmse_static),
      TrajectoryRMSE_Drift = finite_mean(traj_rmse_drift),
      FairRMSE_Static = finite_mean(fair_rmse_static),
      FairRMSE_Drift = finite_mean(fair_rmse_drift),
      DriftDetectionEvaluated = sum(is.finite(det_rate)),
      StableFalseFlagEvaluated = sum(is.finite(false_flag_rate)),
      DriftDetectionRate = finite_mean(det_rate),
      StableRaterFalseFlagRate = finite_mean(false_flag_rate),
      DriftMaxIterations = maxit,
      DriftEBMethod = eb_method,
      stringsAsFactors = FALSE
    )
  })

  out_df <- do.call(rbind, rows_out)
  rownames(out_df) <- NULL
  structure(
    list(
      summary = out_df,
      settings = list(
        n_waves = Tn, examinees_per_wave = Pw, n_raters = Rn,
        drift_mode = drift_mode, drift_sd = drift_sd, drift_threshold = drift_threshold,
        drifting_raters = drifting_raters, maxit = maxit, eb_method = eb_method
      )
    ),
    class = "mfrmplanr_drift_simulation"
  )
}

print.mfrmplanr_drift_simulation <- function(x, digits = 3L, ...) {
  cat(sprintf(
    "Session Rater-Drift Design Plan (%d waves, mode = '%s', threshold = %.2f logits)\n",
    x$settings$n_waves, x$settings$drift_mode, x$settings$drift_threshold
  ))
  disp <- x$summary
  nc <- vapply(disp, is.numeric, logical(1))
  disp[nc] <- lapply(disp[nc], round, digits = digits)
  print(disp, row.names = FALSE)
  invisible(x)
}

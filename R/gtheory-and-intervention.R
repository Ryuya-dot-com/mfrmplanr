# Prospective incomplete-design univariate & multivariate Generalizability /
# Decision Studies (Task x Rater x Criterion) and downstream intervention /
# group-comparison power planning (closed-form variance propagation + MML latent regression).

as_criterion_cov <- function(x, n_crit, crit_names) {
  if (is.null(x)) return(matrix(0, n_crit, n_crit, dimnames = list(crit_names, crit_names)))
  if (is.matrix(x)) {
    if (nrow(x) != n_crit || ncol(x) != n_crit || any(!is.finite(x))) {
      stop("Covariance component matrices must be finite ", n_crit, " x ", n_crit, " matrices.", call. = FALSE)
    }
    if (!is.null(dimnames(x))) {
      if (!setequal(rownames(x), crit_names) || !setequal(colnames(x), crit_names)) {
        stop("Both covariance matrix axes must name every criterion.", call. = FALSE)
      }
      x <- x[crit_names, crit_names, drop = FALSE]
    }
    if (!isSymmetric(unname(x), tol = 1e-10) ||
        min(eigen(x, symmetric = TRUE, only.values = TRUE)$values) < -1e-10 * max(1, abs(x))) {
      stop("Criterion covariance matrices must be symmetric and positive semidefinite.", call. = FALSE)
    }
    x <- 0.5 * (x + t(x))
    dimnames(x) <- list(crit_names, crit_names)
    return(x)
  }
  if (!is.numeric(x) || any(!is.finite(x)) || any(x < 0)) {
    stop("Variance components must be nonnegative finite numbers or covariance matrices.", call. = FALSE)
  }
  if (length(x) == 1L) {
    M <- diag(as.double(x), nrow = n_crit)
    dimnames(M) <- list(crit_names, crit_names)
    return(M)
  }
  if (length(x) == n_crit) {
    if (!is.null(names(x))) {
      if (!setequal(names(x), crit_names)) stop("Variance names must match the criteria.", call. = FALSE)
      x <- x[crit_names]
    }
    M <- diag(as.double(x), nrow = n_crit)
    dimnames(M) <- list(crit_names, crit_names)
    return(M)
  }
  stop("Variance component must have length 1, length ", n_crit, ", or be a ", n_crit, "x", n_crit, " matrix.",
       call. = FALSE)
}

project_incomplete_dstudy <- function(comparison,
                                      var_person = 1.0,
                                      var_task = 0.10,
                                      var_rater = 0.20,
                                      var_person_task = 0.30,
                                      var_person_rater = 0.15,
                                      var_task_rater = 0.05,
                                      var_residual = 0.40,
                                      task_col = "Task",
                                      criterion_col = "Criterion",
                                      weights = NULL) {
  # Exact bilinear variance-component projection for balanced or incomplete
  # (spiral, anchor, panel_share, multi_panel) candidate rosters across
  # univariate or multivariate correlated criteria.
  if (is.data.frame(comparison)) {
    comparison <- compare_rating_designs(list(Design1 = comparison))
  }
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must be an 'mfrmplanr_designs' object or design data.frame.", call. = FALSE)
  }

  d1 <- comparison$designs[[1L]]
  has_crit <- criterion_col %in% names(d1)
  crit_names <- if (has_crit) sort(unique(as.character(d1[[criterion_col]])), method = "radix") else "_score"
  C_n <- length(crit_names)

  if (is.null(weights)) {
    w_vec <- stats::setNames(rep(1 / C_n, C_n), crit_names)
  } else {
    if (!is.numeric(weights) || length(weights) != C_n || any(!is.finite(weights)) || sum(weights) == 0) {
      stop("`weights` must be a finite numeric vector of length ", C_n, ".", call. = FALSE)
    }
    if (!is.null(names(weights))) {
      if (!setequal(names(weights), crit_names)) stop("Weight names must match the criteria.", call. = FALSE)
      weights <- weights[crit_names]
    }
    w_vec <- stats::setNames(as.double(weights) / sum(weights), crit_names)
  }

  S_p  <- as_criterion_cov(var_person, C_n, crit_names)
  S_t  <- as_criterion_cov(var_task, C_n, crit_names)
  S_r  <- as_criterion_cov(var_rater, C_n, crit_names)
  S_pt <- as_criterion_cov(var_person_task, C_n, crit_names)
  S_pr <- as_criterion_cov(var_person_rater, C_n, crit_names)
  S_tr <- as_criterion_cov(var_task_rater, C_n, crit_names)
  S_e  <- as_criterion_cov(var_residual, C_n, crit_names)

  univ_var <- as.double(crossprod(w_vec, S_p %*% w_vec))

  eval_design <- function(d_name) {
    d <- comparison$designs[[d_name]]
    people <- sort(unique(as.character(d$Person)), method = "radix")
    P <- length(people)
    p_idx <- match(as.character(d$Person), people)
    c_idx <- if (has_crit) match(as.character(d[[criterion_col]]), crit_names) else rep.int(1L, nrow(d))
    has_task <- task_col %in% names(d)
    t_chr <- if (has_task) as.character(d[[task_col]]) else rep.int("T1", nrow(d))

    # Each examinee's composite observed score weights criterion c equally across their scheduled cells of criterion c:
    # row weight alpha_i = w_{c_i} / n_{p_i, c_i} so sum_{i in O_p} alpha_i = sum_c w_c = 1.
    pc_key <- p_idx + (c_idx - 1L) * P
    n_pc <- tabulate(pc_key, P * C_n)
    alpha_i <- w_vec[c_idx] / pmax(1L, n_pc[pc_key])

    # Helper: for random-effect factor labels `grp_chr`, compute:
    # - abs_var = (1/P) sum_p sum_g q_{p,g}' Sigma q_{p,g}
    # - rel_var = (1/P) sum_p sum_g (q_{p,g} - q_bar_{.,g})' Sigma (q_{p,g} - q_bar_{.,g})
    effect_variances <- function(grp_chr, Sigma, within_person = FALSE) {
      if (max(abs(Sigma)) == 0) return(c(rel = 0, abs = 0))
      u_g <- unique(grp_chr)
      G_n <- length(u_g)
      g_idx <- match(grp_chr, u_g)

      if (within_person) {
        # Levels are nested within person (e.g., Person:Task, Person:Rater, Residual cell),
        # so q_{p,g} is nonzero for only one person p!
        gc_mat <- matrix(0, nrow = G_n, ncol = C_n)
        for (c_k in seq_len(C_n)) {
          sel <- which(c_idx == c_k)
          if (length(sel)) {
            rs <- rowsum(alpha_i[sel], g_idx[sel], reorder = FALSE)
            gc_mat[as.integer(rownames(rs)), c_k] <- as.double(rs)
          }
        }
        quad_sum <- sum(gc_mat * (gc_mat %*% Sigma))
        v_abs <- quad_sum / P
        # Finite-sample centering across P persons reduces relative variance by (1 - 1/P);
        # in G-theory universe projection (P -> Inf), within-person effects enter relative error unattenuated:
        return(c(rel = v_abs, abs = v_abs))
      }

      # Crossed / partially shared factor across persons (Task, Rater, Task:Rater)
      # Build P x C_n exposure per level g
      abs_acc <- 0
      rel_acc <- 0
      for (g in seq_len(G_n)) {
        sel_g <- which(g_idx == g)
        if (!length(sel_g)) next
        Q_g <- matrix(0, nrow = P, ncol = C_n)
        for (c_k in seq_len(C_n)) {
          sc <- sel_g[c_idx[sel_g] == c_k]
          if (length(sc)) {
            rs <- rowsum(alpha_i[sc], p_idx[sc], reorder = FALSE)
            Q_g[as.integer(rownames(rs)), c_k] <- as.double(rs)
          }
        }
        abs_acc <- abs_acc + sum(Q_g * (Q_g %*% Sigma)) / P
        Q_centered <- sweep(Q_g, 2L, colMeans(Q_g), "-")
        rel_acc <- rel_acc + sum(Q_centered * (Q_centered %*% Sigma)) / P
      }
      c(rel = rel_acc, abs = abs_acc)
    }

    v_t  <- if (has_task) effect_variances(t_chr, S_t, within_person = FALSE) else effect_variances(rep("T1", nrow(d)), S_t, FALSE)
    v_r  <- effect_variances(as.character(d$Rater), S_r, within_person = FALSE)
    v_pt <- effect_variances(paste(d$Person, t_chr, sep = "\r"), S_pt, within_person = TRUE)
    v_pr <- effect_variances(paste(d$Person, d$Rater, sep = "\r"), S_pr, within_person = TRUE)
    v_tr <- effect_variances(paste(t_chr, d$Rater, sep = "\r"), S_tr, within_person = FALSE)
    # Residual cell = unique (Person, Rater, Task) performance block
    v_e  <- effect_variances(paste(d$Person, d$Rater, t_chr, sep = "\r"), S_e, within_person = TRUE)

    # 1. Raw observed composite mean (unadjusted for rater/task severity differences)
    rel_err_raw <- v_t["rel"] + v_r["rel"] + v_pt["rel"] + v_pr["rel"] + v_tr["rel"] + v_e["rel"]
    abs_err_raw <- v_t["abs"] + v_r["abs"] + v_pt["abs"] + v_pr["abs"] + v_tr["abs"] + v_e["abs"]

    # 2. MFRM-calibrated score (fixed Rater & Task main-effect shifts removed up to finite-sample linking error)
    u_raters <- unique(as.character(d$Rater))
    r_idx_row <- match(as.character(d$Rater), u_raters)
    Q_pr <- matrix(0, nrow = P, ncol = length(u_raters))
    for (r_k in seq_along(u_raters)) {
      sel_rk <- which(r_idx_row == r_k)
      if (length(sel_rk)) {
        rs_rk <- rowsum(alpha_i[sel_rk], p_idx[sel_rk], reorder = FALSE)
        Q_pr[as.integer(rownames(rs_rk)), r_k] <- as.double(rs_rk)
      }
    }
    pairs_pr <- unique(d[c("Person", "Rater")])
    A_inc <- matrix(0L, nrow = P, ncol = length(u_raters))
    A_inc[cbind(match(pairs_pr$Person, people), match(pairs_pr$Rater, u_raters))] <- 1L
    L_r <- rater_reduced_laplacian(A_inc)
    obj_r <- laplacian_objective(L_r, "A_optimal")
    noise_unit <- as.double(crossprod(w_vec, (S_pr + (S_e / max(1, length(unique(t_chr))))) %*% w_vec))
    cal_link_err <- if (isTRUE(obj_r$connected)) {
      V_phi <- noise_unit * pseudoinverse_psd(L_r)$pinv
      Q_pr_c <- sweep(Q_pr, 2L, colMeans(Q_pr), "-")
      sum(Q_pr_c * (Q_pr_c %*% V_phi)) / P
    } else v_r["rel"]

    rel_err_cal <- v_pt["rel"] + v_pr["rel"] + v_tr["rel"] + v_e["rel"] + cal_link_err
    abs_err_cal <- v_pt["abs"] + v_pr["abs"] + v_tr["abs"] + v_e["abs"] + cal_link_err

    harm_t <- P / sum(1 / pmax(1L, vapply(split(t_chr, p_idx), function(x) length(unique(x)), integer(1))))
    harm_r <- P / sum(1 / pmax(1L, vapply(split(as.character(d$Rater), p_idx), function(x) length(unique(x)), integer(1))))

    missing_count <- sum(rowSums(matrix(n_pc, P, C_n)[, w_vec != 0, drop = FALSE] == 0L) > 0L)
    result <- data.frame(
      Design = d_name,
      MissingCompositePersons = missing_count,
      Examinees = P,
      Raters = length(unique(d$Rater)),
      HarmonicTasks = harm_t,
      HarmonicRaters = harm_r,
      RatingCells = nrow(d),
      UniverseVar = univ_var,
      TaskInteractionVar = unname(v_pt["rel"]),
      RaterHaloVar = unname(v_pr["rel"]),
      ResidualVar = unname(v_e["rel"]),
      UnadjustedRaterVar = unname(v_r["rel"]),
      RelErrorVar_Raw = unname(rel_err_raw),
      AbsErrorVar_Raw = unname(abs_err_raw),
      G_Raw = if (univ_var + rel_err_raw > 0) univ_var / (univ_var + rel_err_raw) else NA_real_,
      Phi_Raw = if (univ_var + abs_err_raw > 0) univ_var / (univ_var + abs_err_raw) else NA_real_,
      RelErrorVar_Calibrated = unname(rel_err_cal),
      AbsErrorVar_Calibrated = unname(abs_err_cal),
      RelSEM_Calibrated = sqrt(max(0, rel_err_cal)),
      AbsSEM_Calibrated = sqrt(max(0, abs_err_cal)),
      G_Calibrated = if (univ_var + rel_err_cal > 0) univ_var / (univ_var + rel_err_cal) else NA_real_,
      Phi_Calibrated = if (univ_var + abs_err_cal > 0) univ_var / (univ_var + abs_err_cal) else NA_real_,
      TaskCeiling_G = if (univ_var + v_pt["rel"] > 0) univ_var / (univ_var + unname(v_pt["rel"])) else NA_real_,
      stringsAsFactors = FALSE
    )
    if (missing_count > 0L) {
      result[seq.int(match("TaskInteractionVar", names(result)), ncol(result))] <- NA_real_
    }
    result
  }

  out <- do.call(rbind, lapply(names(comparison$designs), eval_design))
  rownames(out) <- NULL
  structure(out, class = c("mfrmplanr_dstudy", "data.frame"))
}

plan_intervention_power <- function(n_per_group = c(30L, 60L, 120L),
                                    effect_size = 0.50,
                                    design_type = c("two_group", "paired_pre_post"),
                                    n_raters = 6L,
                                    raters_per_examinee = 2L,
                                    n_tasks = 1L,
                                    n_criteria = 4L,
                                    n_cat = 5L,
                                    ability_sd = 1.0,
                                    pre_post_cor = 0.70,
                                    sd_person_task = 0.0,
                                    sd_person_rater = 0.0,
                                    sd_rater = 0.40,
                                    panel_confounded = FALSE,
                                    bridge_examinees = 0L,
                                    alpha = 0.05,
                                    target_power = 0.80,
                                    nsim = 0L,
                                    seed = 2026L) {
  # Downstream intervention / group-comparison power planner accounting for
  # MFRM measurement error, Person x Task variance, Rater Halo variance, and
  # cross-panel linking error (plus optional Monte Carlo comparison of 2-stage
  # EAP / FairM t-tests vs 1-stage MML latent regression via population_formula).
  design_type <- match.arg(design_type)
  if (!whole_number(nsim) || nsim < 0L || nsim > .Machine$integer.max)
    stop("Supply a nonnegative integer nsim.", call. = FALSE)
  if (nsim > 0 && design_type != "two_group")
    stop("Monte Carlo tests currently support two_group only. Use nsim = 0 for paired projections.", call. = FALSE)
  if (nsim > 0 && (!whole_number(seed) || seed < 0 || seed > .Machine$integer.max))
    stop("Supply a nonnegative integer seed.", call. = FALSE)
  if (!is.numeric(n_per_group) || !length(n_per_group) || any(!is.finite(n_per_group)) ||
      any(n_per_group < 4 | n_per_group != trunc(n_per_group))) {
    stop("`n_per_group` must contain integers >= 4.", call. = FALSE)
  }
  n_vals <- as.integer(n_per_group)
  n_t_vals <- as.integer(n_tasks)
  m_r_vals <- as.integer(raters_per_examinee)
  b_vals <- if (isTRUE(panel_confounded)) as.integer(bridge_examinees) else 0L

  if (!is.numeric(effect_size) || length(effect_size) != 1L || !is.finite(effect_size) || effect_size <= 0) {
    stop("`effect_size` (standardized Cohen's d in true ability SD units) must be positive and finite.",
         call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || alpha <= 0 || alpha >= 1) {
    stop("`alpha` must lie strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.numeric(target_power) || length(target_power) != 1L || target_power <= 0 || target_power >= 1) {
    stop("`target_power` must lie strictly between 0 and 1.", call. = FALSE)
  }

  for (x in list(n_tasks, raters_per_examinee, n_raters, n_criteria, n_cat)) {
    if (!is.numeric(x) || !length(x) || any(!is.finite(x) | x < 1 | x != trunc(x)))
      stop("Assessment counts must be positive integers.", call. = FALSE)
  }
  if (length(n_raters) != 1L || length(n_criteria) != 1L || length(n_cat) != 1L || n_cat < 2L ||
      any(raters_per_examinee > n_raters)) stop("Invalid rater, criterion or category count.", call. = FALSE)
  if (!is.logical(panel_confounded) || length(panel_confounded) != 1L || is.na(panel_confounded))
    stop("panel_confounded must be TRUE or FALSE.", call. = FALSE)
  if (panel_confounded && (!is.numeric(bridge_examinees) || !length(bridge_examinees) ||
      any(!is.finite(bridge_examinees) | bridge_examinees < 0 | bridge_examinees != trunc(bridge_examinees)) ||
      (any(bridge_examinees > 0) && any(raters_per_examinee < 2))))
    stop("Specify nonnegative integer bridge counts and at least two raters per shared examinee.", call. = FALSE)
  for (sd in list(ability_sd, sd_person_task, sd_person_rater, sd_rater)) {
    if (!is.numeric(sd) || length(sd) != 1L || !is.finite(sd) || sd < 0)
      stop("Standard deviations must be finite and nonnegative.", call. = FALSE)
  }
  if (ability_sd <= 0 || !is.numeric(pre_post_cor) || length(pre_post_cor) != 1L ||
      !is.finite(pre_post_cor) || abs(pre_post_cor) > 1)
    stop("Specify positive ability_sd and pre_post_cor in [-1, 1].", call. = FALSE)
  delta_logit <- as.double(effect_size) * ability_sd
  grid <- expand.grid(
    NPerGroup = unique(n_vals),
    Tasks = unique(n_t_vals),
    RatersPerExaminee = unique(m_r_vals),
    BridgeExaminees = unique(b_vals),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  # Average single-cell Fisher weight at unit ability_sd across n_cat RSM thresholds
  thr_default <- seq(-1.2, 1.2, length.out = max(1L, as.integer(n_cat) - 1L))
  thr_default <- thr_default - mean(thr_default)
  gh <- gauss_hermite_rule(21L)
  k_seq <- 0:(length(thr_default))
  k_sq <- k_seq^2
  cum_s <- c(0, cumsum(thr_default))
  w_cell <- 0
  for (q in seq_along(gh$nodes)) {
    lp <- k_seq * (ability_sd * gh$nodes[q]) - cum_s
    p <- exp(lp - max(lp))
    p <- p / sum(p)
    mu_q <- sum(p * k_seq)
    w_cell <- w_cell + gh$weights[q] * (sum(p * k_sq) - mu_q^2)
  }

  eval_row <- function(idx) {
    Ng <- grid$NPerGroup[idx]
    nt <- grid$Tasks[idx]
    mr <- grid$RatersPerExaminee[idx]
    br <- grid$BridgeExaminees[idx]
    Cn <- as.integer(n_criteria)
    Rn <- as.integer(n_raters)

    # Effective independent criteria per performance under halo (sigma^2_pr)
    # Approximate logit-scale halo correlation rho_halo ~ sd_pr^2 * w_cell / (1 + sd_pr^2 * w_cell)
    deff_halo <- 1 + (Cn - 1L) * ((sd_person_rater^2 * w_cell) / (1 + sd_person_rater^2 * w_cell))
    c_eff <- Cn / deff_halo
    info_person <- nt * mr * c_eff * w_cell
    meas_err_var <- (1 / max(1e-8, info_person)) + (sd_person_rater^2 / max(1L, nt * mr))
    task_err_var <- (sd_person_task^2) / max(1L, nt)

    # Panel linking error variance if Group B / Post-test uses a distinct rater panel from Group A / Pre-test!
    link_variance <- function(n) {
      if (!panel_confounded) return(0)
      if (br == 0L) return(Inf)
      nr <- max(2L * mr, Rn)
      roster <- create_rating_design(2L * n, nr, raters_per_examinee = mr,
                                     topology = "panel_share", anchor_examinees = min(br, 2L * n))
      ids <- paste0("r", seq_len(nr))
      A <- matrix(0, 2L * n, nr)
      A[cbind(match(roster$Person, unique(roster$Person)), match(roster$Rater, ids))] <- 1
      dec <- pseudoinverse_psd(rater_reduced_laplacian(A) * (nt * c_eff * w_cell))
      na <- nr %/% 2L
      contrast <- c(rep(-1 / na, na), rep(1 / (nr - na), nr - na))
      if (ncol(dec$null_basis) && max(abs(crossprod(contrast, dec$null_basis))) > 1e-6) return(Inf)
      drop(crossprod(contrast, dec$pinv %*% contrast))
    }

    link_var <- link_variance(Ng)
    link_identified <- is.finite(link_var)

    if (design_type == "two_group") {
      unit_true_var <- ability_sd^2
      per_subject_var <- unit_true_var + task_err_var + meas_err_var
      person_sampling_var <- (2 / Ng) * unit_true_var
      task_sampling_var   <- (2 / Ng) * task_err_var
      meas_sampling_var   <- (2 / Ng) * meas_err_var
      scale_factor_n <- 2 * (unit_true_var + task_err_var + meas_err_var)
    } else {
      # Paired pre-post: within-person true gain variance = 2 * (1 - rho) * sigma^2_theta,
      # while independent task draws and rater/measurement errors at Pre and Post contribute 2x!
      unit_change_var <- 2 * (1 - pre_post_cor) * ability_sd^2
      per_subject_var <- unit_change_var + 2 * task_err_var + 2 * meas_err_var
      person_sampling_var <- unit_change_var / Ng
      task_sampling_var   <- (2 * task_err_var) / Ng
      meas_sampling_var   <- (2 * meas_err_var) / Ng
      scale_factor_n <- per_subject_var
    }

    tot_diff_var <- person_sampling_var + task_sampling_var + meas_sampling_var + link_var
    se_diff <- sqrt(tot_diff_var)
    power_at <- function(n, link) {
      if (!is.finite(link)) return(0)
      df <- if (design_type == "two_group") 2 * n - 2 else n - 1
      critical <- stats::qt(1 - alpha / 2, df)
      ncp <- delta_logit / sqrt(scale_factor_n / n + link)
      stats::pt(-critical, df, ncp) + stats::pt(critical, df, ncp, lower.tail = FALSE)
    }
    power_an <- power_at(Ng, link_var)

    # Even perfectly calibrated within-panel differences cannot add more bridge information.
    best_link <- if (panel_confounded) {
      mr / (br * floor(mr / 2) * ceiling(mr / 2) * nt * c_eff * w_cell)
    } else 0
    z <- stats::qnorm(1 - alpha / 2)
    limit_ncp <- delta_logit / sqrt(best_link)
    limit_power <- stats::pnorm(-z - limit_ncp) + stats::pnorm(limit_ncp - z)
    req_n <- Inf
    if (link_identified && limit_power > target_power) {
      upper <- 4
      while (power_at(upper, best_link) < target_power) upper <- 2 * upper
      lower <- 3
      while (upper - lower > 1) {
        mid <- floor((upper + lower) / 2)
        if (power_at(mid, best_link) >= target_power) upper <- mid else lower <- mid
      }
      req_n <- upper
      if (panel_confounded) {
        # Roster balancing can change bridge membership at adjacent sample sizes.
        repeat {
          candidate_link <- tryCatch(link_variance(req_n), error = function(e) {
            if (grepl("connect|too few assignments", conditionMessage(e), ignore.case = TRUE)) return(Inf)
            stop(e)
          })
          if (power_at(req_n, candidate_link) >= target_power) break
          req_n <- req_n + 1
        }
      }
    }

    d_attenuated <- if (design_type == "two_group") {
      delta_logit / sqrt(ability_sd^2 + task_err_var + meas_err_var)
    } else {
      delta_logit / sqrt(per_subject_var)
    }

    data.frame(
      DesignType = design_type,
      NPerGroup = Ng,
      Tasks = nt,
      RatersPerExaminee = mr,
      RequestedBridgeExaminees = br, BridgeExaminees = min(br, 2L * Ng),
      BridgeAtRequiredN = if (is.finite(req_n)) min(br, 2L * req_n) else NA_real_,
      RequestedRaters = Rn, Raters = if (panel_confounded) max(2L * mr, Rn) else Rn,
      TrueEffectD = effect_size,
      ObservedEffectD = d_attenuated,
      SE_GroupDiff = se_diff,
      PropPersonVar = if (is.finite(tot_diff_var) && tot_diff_var > 0) person_sampling_var / tot_diff_var else 0,
      PropTaskVar = if (is.finite(tot_diff_var) && tot_diff_var > 0) task_sampling_var / tot_diff_var else 0,
      PropMeasVar = if (is.finite(tot_diff_var) && tot_diff_var > 0) meas_sampling_var / tot_diff_var else 0,
      PropPanelLinkVar = if (!link_identified) 1 else if (tot_diff_var > 0) link_var / tot_diff_var else 0,
      AnalyticalPower = power_an,
      RequiredNPerGroup = req_n,
      MeetsTargetPower = power_an >= target_power,
      stringsAsFactors = FALSE
    )
  }

  tbl <- do.call(rbind, lapply(seq_len(nrow(grid)), eval_row))
  rownames(tbl) <- NULL

  # Optional Monte Carlo verification comparing Two-Stage EAP, Two-Stage FairM,
  # and One-Stage MML Latent Regression (`population_formula = ~ Group`)!
  mc_tbl <- mc_runs <- mc_counts <- NULL
  if (nsim >= 1L) {
    old_seed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      get(".Random.seed", envir = globalenv(), inherits = FALSE)
    } else NULL
    on.exit({
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
      } else assign(".Random.seed", old_seed, envir = globalenv())
    }, add = TRUE)
    set.seed(as.integer(seed))

    mc_rows <- lapply(seq_len(nrow(tbl)), function(idx) {
      Ng <- tbl$NPerGroup[idx]
      nt <- tbl$Tasks[idx]
      mr <- tbl$RatersPerExaminee[idx]
      br <- tbl$BridgeExaminees[idx]
      P_tot <- 2L * Ng
      Rn <- tbl$Raters[idx]
      tp_use <- if (panel_confounded) "panel_share" else "spiral"
      runs <- data.frame(Condition = idx, Replicate = rep(seq_len(nsim), 3L),
                         Method = rep(c("EAP", "FairM", "LatentReg"), each = nsim),
                         Attempted = FALSE, Converged = FALSE, Ready = FALSE,
                         Estimate = NA_real_, PValue = NA_real_, Reason = "no_panel_link")
      if (panel_confounded && br == 0L) return(runs)
      runs$Attempted <- TRUE
      extra_f <- if (nt > 1L) list(Task = paste0("T", seq_len(nt))) else NULL
      d_roster <- create_rating_design(
        n_examinees = P_tot, n_raters = Rn,
        criteria = sprintf("Cr%02d", seq_len(as.integer(n_criteria))),
        extra_facets = extra_f,
        raters_per_examinee = mr,
        topology = tp_use,
        anchor_examinees = if (panel_confounded) min(P_tot, br) else NULL
      )
      p_ids <- unique(d_roster$Person)
      # In panel_share, non-shared examinees alternate odd (Panel A) / even (Panel B);
      # assign Group 0 vs Group 1 cleanly across the two halves!
      grp_vec <- if (panel_confounded) {
        as.integer((seq_len(P_tot) %% 2L) == 0L)
      } else {
        c(rep.int(0L, Ng), rep.int(1L, Ng))
      }
      person_df <- data.frame(Person = p_ids, Group = grp_vec, stringsAsFactors = FALSE)
      r_ids <- unique(d_roster$Rater)
      c_ids <- unique(d_roster$Criterion)
      r_sev <- stats::setNames(seq(-sd_rater, sd_rater, length.out = length(r_ids)), r_ids)
      r_sev <- r_sev - mean(r_sev)
      c_dif <- stats::setNames(seq(-0.25, 0.25, length.out = length(c_ids)), c_ids)
      c_dif <- c_dif - mean(c_dif)

      compare_scores <- function(v) {
        if (length(v) != P_tot || any(!is.finite(v))) stop("incomplete_scores")
        test <- stats::t.test(v[grp_vec == 1L], v[grp_vec == 0L])
        c(unname(diff(rev(test$estimate))), test$p.value)
      }
      group_test <- function(fit) {
        b <- unname(fit$population$coefficients["Group"])
        row <- fit$population$table
        i <- match("Group", row$Term)
        se <- if (sd_person_rater > 0 || sd_person_task > 0) row$SandwichSE[i] else row$ModelSE[i]
        if (!isTRUE(is.finite(b) && is.finite(se) && se > 0)) stop("group_effect_or_se_unavailable")
        c(b, 2 * stats::pnorm(-abs(b / se)))
      }

      p_row_idx <- match(d_roster$Person, p_ids)
      r_row_idx <- match(d_roster$Rater, r_ids)
      c_row_idx <- match(d_roster$Criterion, c_ids)
      pt_keys <- if (nt > 1L) paste(d_roster$Person, d_roster$Task, sep = "\r") else d_roster$Person
      pr_keys <- paste(d_roster$Person, d_roster$Rater, sep = "\r")
      u_pt <- unique(pt_keys)
      u_pr <- unique(pr_keys)
      pt_idx <- match(pt_keys, u_pt)
      pr_idx <- match(pr_keys, u_pr)

      facets_fit <- setdiff(names(d_roster), "Person")
      for (rep_i in seq_len(as.integer(nsim))) {
        th_true <- grp_vec * delta_logit + stats::rnorm(P_tot, 0, ability_sd)
        eta <- th_true[p_row_idx] - r_sev[r_row_idx] - c_dif[c_row_idx]
        if (sd_person_task > 0) {
          eta <- eta + stats::rnorm(length(u_pt), 0, sd_person_task)[pt_idx]
        }
        if (sd_person_rater > 0) {
          eta <- eta + stats::rnorm(length(u_pr), 0, sd_person_rater)[pr_idx]
        }
        logits <- outer(eta, k_seq) - matrix(cum_s, nrow = nrow(d_roster), ncol = length(k_seq), byrow = TRUE)
        ex <- exp(logits - do.call(pmax, as.data.frame(logits)))
        probs <- ex / rowSums(ex)
        u_draw <- stats::runif(nrow(d_roster))
        cdf <- t(apply(probs, 1L, cumsum))
        y_sim <- 1L + rowSums(u_draw > cdf[, -ncol(cdf), drop = FALSE])

        dat_i <- d_roster
        dat_i$Score <- as.integer(y_sim)

        # 1. Standard 2-stage MML calibration -> t-test on EAP and FairM
        fit_2s <- tryCatch(suppressWarnings(mfrmr::fit_mfrm(
          dat_i, person = "Person", facets = facets_fit, score = "Score",
          model = "RSM", method = "MML", rating_min = 1L, rating_max = as.integer(n_cat)
        )), error = identity)

        # 2. One-stage MML Latent Regression (`population_formula = ~ Group`)
        fit_1s <- tryCatch(suppressWarnings(mfrmr::fit_mfrm(
          dat_i, person = "Person", facets = facets_fit, score = "Score",
          model = "RSM", method = "MML",
          population_formula = ~ Group, person_data = person_df, person_id = "Person",
          rating_min = 1L, rating_max = as.integer(n_cat)
        )), error = identity)
        for (i in rep_i + (0:2) * nsim) {
          method <- runs$Method[i]
          fit <- if (method == "LatentReg") fit_1s else fit_2s
          if (inherits(fit, "error")) {
            runs$Reason[i] <- conditionMessage(fit)
            next
          }
          runs$Converged[i] <- isTRUE(fit$converged)
          runs$Ready[i] <- runs$Converged[i] && isTRUE(fit$readiness$ready)
          if (!runs$Ready[i]) {
            runs$Reason[i] <- paste(c("inference_not_ready", fit$readiness$reason_codes), collapse = " | ")
            next
          }
          result <- tryCatch({
            if (method == "LatentReg") group_test(fit) else {
              j <- match(p_ids, fit$person$Person)
              compare_scores(if (method == "EAP") fit$person$Estimate[j] else fit$person$FairM[j])
            }
          }, error = identity)
          if (inherits(result, "error")) {
            runs$Reason[i] <- conditionMessage(result)
          } else if (length(result) != 2L || !all(is.finite(result))) {
            runs$Reason[i] <- "test_unavailable"
          } else {
            runs$Estimate[i] <- result[1]
            runs$PValue[i] <- result[2]
            runs$Reason[i] <- "tested"
          }
        }
      }
      runs
    })
    mc_runs <- do.call(rbind, mc_rows)
    mc_runs$Rejected <- mc_runs$PValue < alpha
    mc_counts <- do.call(rbind, lapply(split(mc_runs, list(mc_runs$Method, mc_runs$Condition)), function(r) {
      tested <- sum(is.finite(r$PValue))
      rejected <- sum(r$Rejected, na.rm = TRUE)
      p <- if (tested) rejected / tested else NA_real_
      data.frame(Condition = r$Condition[1], Method = r$Method[1], Planned = nrow(r),
                 Attempted = sum(r$Attempted), Converged = sum(r$Converged), Ready = sum(r$Ready),
                 Testable = tested, Rejected = rejected, ConditionalPower = p,
                 MCSE = if (tested > 1L) sqrt(p * (1-p) / tested) else NA_real_,
                 RejectedPerPlanned = rejected / nrow(r))
    }))
    rownames(mc_counts) <- NULL
    mc_tbl <- tbl[c("NPerGroup", "Tasks", "RatersPerExaminee", "BridgeExaminees",
                    "RequestedBridgeExaminees", "Raters")]
    mc_tbl$Condition <- seq_len(nrow(tbl))
    for (method in c("EAP", "FairM", "LatentReg")) {
      counts <- mc_counts[mc_counts$Method == method, ]
      mc_tbl[[paste0("MC_Power_", method)]] <- counts$ConditionalPower[match(mc_tbl$Condition, counts$Condition)]
      if (method != "FairM")
        mc_tbl[[paste0("MC_Bias_", method)]] <- vapply(mc_rows, function(r)
          finite_mean(r$Estimate[r$Method == method] - delta_logit), numeric(1))
    }
  }

  structure(
    list(
      summary = tbl,
      monte_carlo = mc_tbl, monte_carlo_counts = mc_counts, monte_carlo_runs = mc_runs,
      settings = list(
        design_type = design_type, effect_size = effect_size, delta_logit = delta_logit,
        alpha = alpha, target_power = target_power, panel_confounded = panel_confounded,
        nsim = nsim, seed = seed, n_criteria = n_criteria, n_cat = n_cat, ability_sd = ability_sd,
        sd_person_task = sd_person_task, sd_person_rater = sd_person_rater, sd_rater = sd_rater
      )
    ),
    class = "mfrmplanr_intervention_power"
  )
}

print.mfrmplanr_intervention_power <- function(x, digits = 3L, ...) {
  cat(sprintf(
    "Downstream Intervention Power Plan (%s | d = %.2f | alpha = %.3f | target = %.0f%%)\n",
    x$settings$design_type, x$settings$effect_size, x$settings$alpha, 100 * x$settings$target_power
  ))
  disp <- x$summary
  nc <- vapply(disp, is.numeric, logical(1))
  disp[nc] <- lapply(disp[nc], round, digits = digits)
  print(disp, row.names = FALSE)
  if (!is.null(x$monte_carlo)) {
    cat("\nMonte Carlo 2-Stage vs. 1-Stage Latent Regression Comparison:\n")
    mc_d <- x$monte_carlo
    nc2 <- vapply(mc_d, is.numeric, logical(1))
    mc_d[nc2] <- lapply(mc_d[nc2], round, digits = digits)
    print(mc_d, row.names = FALSE)
  }
  invisible(x)
}

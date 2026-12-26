# Analytical SE, reliability, usability, contrast, and bias-power screening
# via Expected Fisher / Schur-complement information matrices.

gauss_hermite_rule <- function(n = 21L) {
  n <- as.integer(n)
  if (!whole_number(n) || n < 3L || n > 201L) {
    stop("`quad_points` must be a whole number between 3 and 201.", call. = FALSE)
  }
  # Golub-Welsch algorithm for standard normal N(0, 1) probabilist Hermite polynomials
  off <- sqrt(seq_len(n - 1L))
  J <- matrix(0, n, n)
  J[cbind(seq_len(n - 1L), seq_len(n - 1L) + 1L)] <- off
  J[cbind(seq_len(n - 1L) + 1L, seq_len(n - 1L))] <- off
  eg <- eigen(J, symmetric = TRUE)
  ord <- order(eg$values)
  nodes <- eg$values[ord]
  weights <- eg$vectors[1L, ord]^2
  weights <- weights / sum(weights)
  list(nodes = as.double(nodes), weights = as.double(weights))
}

subset_candidate_designs <- function(comparison, keep_names) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  keep_names <- intersect(as.character(keep_names), names(comparison$designs))
  if (!length(keep_names)) {
    stop("`keep_names` matched no candidate designs in `comparison`.", call. = FALSE)
  }
  out <- comparison
  out$designs <- comparison$designs[keep_names]
  out$audits <- comparison$audits[keep_names]
  out$overview <- comparison$overview[match(keep_names, comparison$overview$Design), , drop = FALSE]
  rownames(out$overview) <- NULL
  if (!is.null(comparison$grid_spec) && "Design" %in% names(comparison$grid_spec)) {
    out$grid_spec <- comparison$grid_spec[comparison$grid_spec$Design %in% keep_names, , drop = FALSE]
    rownames(out$grid_spec) <- NULL
  }
  out
}

facet_free_basis <- function(levels_vec, anchored_levels = character()) {
  n_l <- length(levels_vec)
  if (n_l <= 0L) return(matrix(0, 0L, 0L))
  anc <- intersect(anchored_levels, levels_vec)
  if (length(anc) > 0L) {
    free <- setdiff(levels_vec, anc)
    B <- matrix(0, nrow = n_l, ncol = length(free), dimnames = list(levels_vec, free))
    if (length(free) > 0L) {
      B[cbind(match(free, levels_vec), seq_along(free))] <- 1
    }
    return(B)
  }
  if (n_l == 1L) {
    return(matrix(0, nrow = 1L, ncol = 0L, dimnames = list(levels_vec, character())))
  }
  B <- stats::contr.sum(n_l)
  rownames(B) <- levels_vec
  colnames(B) <- paste0(levels_vec[-n_l], "_cs")
  B
}

pseudoinverse_psd <- function(M, tol = 1e-10) {
  if (!nrow(M) || !ncol(M)) return(list(pinv = matrix(0, nrow(M), ncol(M)), null_basis = matrix(0, nrow(M), 0L), rank = 0L))
  M <- 0.5 * (M + t(M))
  eg <- eigen(M, symmetric = TRUE)
  scale_max <- max(1, max(abs(eg$values)))
  cutoff <- tol * scale_max
  pos <- eg$values > cutoff
  null_idx <- !pos
  V_pos <- eg$vectors[, pos, drop = FALSE]
  pinv <- if (any(pos)) {
    V_pos %*% (t(V_pos) / eg$values[pos])
  } else {
    matrix(0, nrow(M), ncol(M))
  }
  null_B <- eg$vectors[, null_idx, drop = FALSE]
  list(pinv = pinv, null_basis = null_B, rank = sum(pos))
}

analytical_three_zone_probs <- function(delta_true, se, level = 0.95, tolerance = 0.30) {
  if (!is.finite(se) || se <= 0 || !is.finite(delta_true) || !is.finite(tolerance) || tolerance < 0) {
    return(c(equiv = NA_real_, pos = NA_real_, neg = NA_real_, hold = NA_real_))
  }
  z <- stats::qnorm((1 + level) / 2)
  # Match summarize_rater_contrasts():
  # SignalPositive: Lower > tolerance  <=> Estimate > tolerance + z * se
  # SignalNegative: Upper < -tolerance <=> Estimate < -tolerance - z * se
  # Equivalent:     Lower >= -tolerance & Upper <= tolerance <=> |Estimate| <= tolerance - z * se
  p_pos <- stats::pnorm((tolerance + z * se - delta_true) / se, lower.tail = FALSE)
  p_neg <- stats::pnorm((-tolerance - z * se - delta_true) / se, lower.tail = TRUE)
  p_eq <- if (z * se <= tolerance) {
    max(0, stats::pnorm((tolerance - z * se - delta_true) / se) -
           stats::pnorm((-tolerance + z * se - delta_true) / se))
  } else {
    0
  }
  p_hold <- max(0, 1 - p_pos - p_neg - p_eq)
  c(equiv = p_eq, pos = p_pos, neg = p_neg, hold = p_hold)
}

screen_candidate_designs <- function(comparison,
                                     params = NULL,
                                     thresholds = NULL,
                                     rater_severity = NULL,
                                     criterion_difficulty = NULL,
                                     facet_effects = NULL,
                                     step_facet = NULL,
                                     ability_mean = NULL,
                                     ability_sd = 1,
                                     rating_min = NULL,
                                     model = NULL,
                                     method = c("MML", "CML", "JML_jeffreys", "JML"),
                                     rater_anchors = NULL,
                                     rater_contrasts = NULL,
                                     criterion_contrasts = NULL,
                                     contrast_tolerance = NULL,
                                     bias_target = NULL,
                                     interval_level = 0.95,
                                     quad_points = 21L,
                                     min_usable_rate = 0.90,
                                     min_person_r2 = NULL,
                                     max_person_rmse = NULL,
                                     max_rater_rmse = NULL,
                                     top_k = NULL) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  for (x in list(min_usable_rate, min_person_r2, max_person_rmse, max_rater_rmse)) {
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0))
      stop("Screening targets must be nonnegative finite scalars.", call. = FALSE)
  }
  if (any(c(min_usable_rate, min_person_r2) > 1))
    stop("Minimum usable rate and person R-squared cannot exceed one.", call. = FALSE)
  if (length(comparison$person_anchors))
    stop("Analytical screening assumes free person abilities. Use simulate_rating_designs() for a benchmark plan.", call. = FALSE)
  if (!is.null(params)) {
    if (!is.list(params)) stop("`params` must be a list from make_planning_parameters().", call. = FALSE)
    if (is.null(thresholds)) thresholds <- params$thresholds
    if (is.null(rater_severity)) rater_severity <- params$rater_severity
    if (is.null(criterion_difficulty)) criterion_difficulty <- params$criterion_difficulty
    if (is.null(facet_effects)) facet_effects <- params$facet_effects
    if (is.null(step_facet)) step_facet <- params$step_facet
    if (is.null(ability_mean)) ability_mean <- params$ability_mean %||% 0
    if (is.null(rating_min)) rating_min <- params$rating_min %||% 0L
    if (is.null(model)) model <- params$model %||% "RSM"
    if (is.null(rater_contrasts)) rater_contrasts <- params$panel_contrast
  }
  if (is.null(ability_mean)) ability_mean <- 0
  if (is.null(rating_min)) rating_min <- 0L
  model <- match.arg(model %||% "RSM", c("RSM", "PCM"))
  methods <- if (missing(method)) {
    "MML"
  } else {
    unique(vapply(method, match.arg, character(1), choices = c("MML", "CML", "JML_jeffreys", "JML")))
  }
  if (is.null(thresholds) || is.null(rater_severity)) {
    stop("Supply `params = make_planning_parameters(...)` or both `thresholds` and `rater_severity`.", call. = FALSE)
  }
  if (!is.numeric(ability_sd) || length(ability_sd) != 1L || !is.finite(ability_sd) || ability_sd <= 0) {
    stop("`ability_sd` must be a positive finite scalar.", call. = FALSE)
  }
  if (!is.numeric(interval_level) || length(interval_level) != 1L ||
      !is.finite(interval_level) || interval_level <= 0 || interval_level >= 1) {
    stop("`interval_level` must lie strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.null(contrast_tolerance) &&
      (!is.numeric(contrast_tolerance) || length(contrast_tolerance) != 1L ||
       !is.finite(contrast_tolerance) || contrast_tolerance < 0)) {
    stop("`contrast_tolerance` must be NULL or a nonnegative finite number.", call. = FALSE)
  }
  if (!is.null(top_k) && (!whole_number(top_k) || top_k < 1L)) {
    stop("`top_k` must be NULL or a positive whole number.", call. = FALSE)
  }

  gh <- gauss_hermite_rule(quad_points)
  designs <- lapply(comparison$designs, function(d) {
    d <- d[do.call(order, c(d, list(method = "radix"))), , drop = FALSE]
    rownames(d) <- NULL
    d
  })
  context_facets <- setdiff(names(designs[[1L]]), c("Person", "Rater"))
  combined <- do.call(rbind, unname(designs))
  if (!is.null(bias_target)) validate_bias_target(bias_target, combined)

  people_all <- sort(unique(combined$Person), method = "radix")
  if (length(ability_mean) == 1L && is.null(names(ability_mean))) {
    ab_mean_vec <- stats::setNames(rep(as.double(ability_mean), length(people_all)), people_all)
  } else {
    check_effects(ability_mean, people_all, "ability_mean")
    ab_mean_vec <- as.double(ability_mean[people_all])
    names(ab_mean_vec) <- people_all
  }

  all_raters <- sort(unique(combined$Rater), method = "radix")
  if (is.numeric(rater_severity) && length(rater_severity) == 1L && is.null(names(rater_severity))) {
    if (!is.finite(rater_severity) || rater_severity <= 0) {
      stop("Scalar `rater_severity` SD must be positive and finite.", call. = FALSE)
    }
    q_r <- stats::qnorm( stats::ppoints(length(all_raters)) )
    q_r <- (q_r - mean(q_r)) / (if (length(q_r) > 1L) stats::sd(q_r) else 1) * as.double(rater_severity)
    rater_severity <- stats::setNames(q_r, all_raters)
  } else {
    check_effects(rater_severity, all_raters, "rater_severity")
  }
  resolved_ctx <- resolve_facet_effects(context_facets, criterion_difficulty, facet_effects, combined)

  shared_steps <- model == "RSM"
  if (shared_steps) {
    step_list <- list(`_common` = as.double(thresholds - mean(thresholds)))
    step_means <- c(`_common` = mean(thresholds))
    resolved_step_facet <- NULL
  } else {
    resolved_step_facet <- step_facet %||% (if ("Criterion" %in% context_facets) "Criterion" else "Rater")
    if (!resolved_step_facet %in% c("Rater", context_facets)) {
      stop("`step_facet` must name 'Rater' or a design context facet.", call. = FALSE)
    }
    step_owners <- sort(unique(combined[[resolved_step_facet]]), method = "radix")
    if (!is.list(thresholds) || !all(step_owners %in% names(thresholds))) {
      stop("PCM `thresholds` must be a named list covering all levels of `step_facet`.", call. = FALSE)
    }
    step_means <- vapply(thresholds[step_owners], mean, numeric(1))
    step_list <- lapply(thresholds[step_owners], function(s) as.double(s - mean(s)))
  }
  K <- length(step_list[[1L]])
  if (K < 1L) stop("At least 2 categories (1 threshold) are required.", call. = FALSE)
  k_seq <- 0:K
  k_sq <- k_seq^2

  rater_contrasts <- validate_rater_contrasts(rater_contrasts, designs, "Rater")
  criterion_contrasts <- validate_rater_contrasts(criterion_contrasts, designs, "Criterion")
  anchored_raters <- if (is.null(rater_anchors)) character() else names(rater_anchors)

  eval_one_design <- function(d_name) {
    d <- designs[[d_name]]
    ov <- comparison$overview[match(d_name, comparison$overview$Design), , drop = FALSE]
    d_people <- sort(unique(d$Person), method = "radix")
    d_raters <- sort(unique(d$Rater), method = "radix")
    P <- length(d_people)
    N <- nrow(d)
    p_idx <- match(d$Person, d_people)
    mu_p <- ab_mean_vec[d_people]
    marg_var <- ability_sd^2 + mean((mu_p - mean(mu_p))^2)

    # Generating linear offset per row (including uncentered step mean)
    offset <- unname(rater_severity[d$Rater])
    for (f in context_facets) {
      offset <- offset + unname(resolved_ctx[[f]][d[[f]]])
    }
    if (shared_steps) {
      sg_idx <- rep.int(1L, N)
      offset <- offset + step_means[[1L]]
      sg_names <- "_common"
    } else {
      sg_names <- sort(unique(d[[resolved_step_facet]]), method = "radix")
      sg_idx <- match(d[[resolved_step_facet]], sg_names)
      offset <- offset + unname(step_means[d[[resolved_step_facet]]])
    }
    G <- length(sg_names)
    cum_steps <- matrix(0, nrow = G, ncol = K + 1L)
    for (g in seq_len(G)) {
      cum_steps[g, ] <- c(0, cumsum(step_list[[sg_names[g]]]))
    }

    # Quadrature integration across Q nodes
    Q <- length(gh$nodes)
    w_bar <- numeric(N)
    I_pq <- matrix(0, nrow = P, ncol = Q)
    log_p0_pq <- matrix(0, nrow = P, ncol = Q)
    log_pK_pq <- matrix(0, nrow = P, ncol = Q)

    has_free_steps <- K > 1L
    n_step_par <- if (has_free_steps) G * (K - 1L) else 0L
    # Accumulate expected step Hessian blocks across quadrature
    H_gg_diag <- if (has_free_steps) matrix(0, nrow = G, ncol = K - 1L) else NULL
    H_gg_outer <- if (has_free_steps) array(0, dim = c(G, K - 1L, K - 1L)) else NULL
    c_ig_bar <- if (has_free_steps) matrix(0, nrow = N, ncol = K - 1L) else NULL

    row_cum <- cum_steps[sg_idx, , drop = FALSE]
    for (q in seq_len(Q)) {
      wq <- gh$weights[q]
      theta_q <- mu_p[p_idx] + ability_sd * gh$nodes[q]
      eta_q <- theta_q - offset
      logits <- outer(eta_q, k_seq) - row_cum
      mx <- do.call(pmax, as.data.frame(logits))
      ex <- exp(logits - mx)
      Z_sum <- rowSums(ex)
      probs <- ex / Z_sum
      mu_y <- as.double(probs %*% k_seq)
      var_y <- pmax(1e-12, as.double(probs %*% k_sq) - mu_y^2)

      w_bar <- w_bar + wq * var_y
      I_pq[, q] <- as.double(rowsum(var_y, p_idx, reorder = FALSE))
      lp0 <- logits[, 1L] - mx - log(Z_sum)
      lpK <- logits[, K + 1L] - mx - log(Z_sum)
      log_p0_pq[, q] <- as.double(rowsum(lp0, p_idx, reorder = FALSE))
      log_pK_pq[, q] <- as.double(rowsum(lpK, p_idx, reorder = FALSE))

      if (has_free_steps) {
        p_int <- probs[, 2:K, drop = FALSE]
        # d(-d2 ell / d eta d gamma_k) = P_ik * (k - mu_i)
        k_diff <- outer(mu_y, seq_len(K - 1L), function(m, k) k - m)
        c_ig_bar <- c_ig_bar + wq * (p_int * k_diff)
        for (g in seq_len(G)) {
          rows_g <- which(sg_idx == g)
          if (!length(rows_g)) next
          pg <- p_int[rows_g, , drop = FALSE]
          H_gg_diag[g, ] <- H_gg_diag[g, ] + wq * colSums(pg)
          H_gg_outer[g, , ] <- H_gg_outer[g, , ] + wq * crossprod(pg)
        }
      }
    }

    # Person precision & extreme-score usability
    prior_prec <- 1 / (ability_sd^2)
    v_eap_pq <- 1 / (I_pq + prior_prec)
    mse_eap <- sum(rowSums(sweep(v_eap_pq, 2L, gh$weights, "*"))) / P
    person_rmse_mml <- sqrt(mse_eap)
    person_r2_mml <- max(0, min(1, 1 - mse_eap / marg_var))

    v_wle_pq <- 1 / pmax(I_pq, 0.25)
    person_rmse_wle <- sqrt(sum(rowSums(sweep(v_wle_pq, 2L, gh$weights, "*"))) / P)

    p_ext_p <- as.double((exp(log_p0_pq) + exp(log_pK_pq)) %*% gh$weights)
    p_ext_p <- pmin(1 - 1e-12, pmax(0, p_ext_p))
    non_extreme_rate <- 1 - mean(p_ext_p)
    jml_all_usable <- if (ov$Components == 1L) exp(sum(log(1 - p_ext_p))) else 0
    mml_usable <- as.numeric(audit_is_linked_or_anchored(comparison$audits[[d_name]]$raters, anchored_raters))

    # Structural location design matrix X_loc (eta_i = theta_p - X_loc[i,] %*% beta_free)
    facet_names <- c("Rater", context_facets)
    basis_list <- vector("list", length(facet_names))
    names(basis_list) <- facet_names
    col_blocks <- list()
    col_offsets <- integer(length(facet_names))
    cur_col <- 0L
    for (f_i in seq_along(facet_names)) {
      fnm <- facet_names[f_i]
      lvls <- sort(unique(d[[fnm]]), method = "radix")
      anc_f <- if (fnm == "Rater") intersect(anchored_raters, lvls) else character()
      Bf <- facet_free_basis(lvls, anc_f)
      basis_list[[fnm]] <- Bf
      col_offsets[f_i] <- cur_col
      if (ncol(Bf) > 0L) {
        col_blocks[[length(col_blocks) + 1L]] <- Bf[match(d[[fnm]], lvls), , drop = FALSE]
        cur_col <- cur_col + ncol(Bf)
      }
    }
    names(col_offsets) <- facet_names
    X_loc <- if (length(col_blocks)) do.call(cbind, col_blocks) else matrix(0, nrow = N, ncol = 0L)
    n_loc <- ncol(X_loc)

    # Assemble full nuisance-eliminated structural information for CML and MML
    # Structural vector xi = (beta_free [n_loc], gamma_free [n_step_par])
    n_xi <- n_loc + n_step_par
    WX_loc <- X_loc * w_bar
    H_bb <- crossprod(X_loc, WX_loc)
    B_pb <- if (n_loc > 0L) rowsum(WX_loc, p_idx, reorder = FALSE) else matrix(0, P, 0L)
    d_p <- as.double(rowsum(w_bar, p_idx, reorder = FALSE))

    if (has_free_steps) {
      H_gg <- matrix(0, n_step_par, n_step_par)
      H_bg <- matrix(0, n_loc, n_step_par)
      B_pg <- matrix(0, P, n_step_par)
      for (g in seq_len(G)) {
        cols_g <- (g - 1L) * (K - 1L) + seq_len(K - 1L)
        H_gg[cols_g, cols_g] <- diag(H_gg_diag[g, ], nrow = K - 1L) - matrix(H_gg_outer[g, , ], K - 1L, K - 1L)
        rows_g <- which(sg_idx == g)
        if (length(rows_g)) {
          cg <- c_ig_bar[rows_g, , drop = FALSE]
          # Both -beta and -gamma enter negatively: d2(-ell)/(d beta d gamma) = X_loc' * (P_ik * (k - mu_i))
          if (n_loc > 0L) {
            H_bg[, cols_g] <- crossprod(X_loc[rows_g, , drop = FALSE], cg)
          }
          # Cross with +u_p: d2(-ell)/(d u_p d gamma) = - P_ik * (k - mu_i), matching -B_pb sign!
          bg_sub <- rowsum(cg, p_idx[rows_g], reorder = FALSE)
          B_pg[as.integer(rownames(bg_sub)), cols_g] <- bg_sub
        }
      }
      H_xixi <- rbind(cbind(H_bb, H_bg), cbind(t(H_bg), H_gg))
      B_pxi <- cbind(B_pb, B_pg)
    } else {
      H_xixi <- H_bb
      B_pxi <- B_pb
    }

    # CML / Fixed-person Schur complement: H_xixi - B' D_p^{-1} B
    inv_dp <- ifelse(d_p > 1e-12, 1 / d_p, 0)
    I_cml <- H_xixi - crossprod(B_pxi, B_pxi * inv_dp)

    # MML Laplace marginal information: integrate u_p ~ N(0, sigma^2), then profile mu (if unanchored)
    denom_mml <- d_p + prior_prec
    inv_mml <- 1 / denom_mml
    I_mml_cond <- H_xixi - crossprod(B_pxi, B_pxi * inv_mml)
    has_anchor_origin <- length(intersect(anchored_raters, d_raters)) > 0L
    if (!has_anchor_origin && n_xi > 0L) {
      # Profile scalar population mean mu: I_mumu = sum(d_p * prior_prec / (d_p + prior_prec))
      w_mu <- prior_prec * inv_mml
      I_mu_xi <- colSums(B_pxi * w_mu)
      I_mu_mu <- sum(d_p * w_mu)
      I_mml <- if (I_mu_mu > 1e-12) {
        I_mml_cond - tcrossprod(I_mu_xi) / I_mu_mu
      } else I_mml_cond
    } else {
      I_mml <- I_mml_cond
    }

    dec_cml <- pseudoinverse_psd(I_cml)
    dec_mml <- pseudoinverse_psd(I_mml)

    extract_facet_cov <- function(dec, fnm) {
      Bf <- basis_list[[fnm]]
      if (ncol(Bf) == 0L) {
        return(list(cov = matrix(0, nrow(Bf), nrow(Bf), dimnames = list(rownames(Bf), rownames(Bf))),
                    null_proj = matrix(0, nrow(Bf), 0L)))
      }
      idx <- col_offsets[[fnm]] + seq_len(ncol(Bf))
      V_sub <- dec$pinv[idx, idx, drop = FALSE]
      N_sub <- dec$null_basis[idx, , drop = FALSE]
      list(
        cov = Bf %*% V_sub %*% t(Bf),
        null_proj = if (ncol(N_sub) > 0L) Bf %*% N_sub else matrix(0, nrow(Bf), 0L)
      )
    }

    # Bias target cell expected Fisher information (local residual variance around calibrated main effects)
    bias_se <- NA_real_
    bias_power <- NA_real_
    if (!is.null(bias_target) && "Criterion" %in% context_facets) {
      t_rows <- which(d$Rater == bias_target$rater & d$Criterion == bias_target$criterion)
      I_cell <- sum(w_bar[t_rows])
      if (I_cell > 1e-10) {
        # Finite-panel degrees-of-freedom factor (1 - 1/C)*(1 - 1/m_eff) tightens local cell variance slightly;
        # standard FACETS local bias SE is 1 / sqrt(sum w_i)
        bias_se <- 1 / sqrt(I_cell)
        n_family <- nrow(unique(d[c("Rater", "Criterion")]))
        z_crit <- stats::qnorm(1 - 0.05 / (2 * max(1L, n_family)))
        ncp <- abs(bias_target$shift) / bias_se
        bias_power <- stats::pnorm(ncp - z_crit) + stats::pnorm(-ncp - z_crit)
      }
    }

    # Build one row per requested method
    method_rows <- lapply(methods, function(m_i) {
      use_mml_cov <- m_i == "MML"
      dec_use <- if (use_mml_cov) dec_mml else dec_cml
      # Classical Neyman-Scott finite-person-length scale expansion factor for unpenalized JML
      n_per_p <- N / P
      jml_scale <- if (m_i == "JML" && n_per_p > 1.2) n_per_p / (n_per_p - 1) else 1.0

      r_info <- extract_facet_cov(dec_use, "Rater")
      free_r <- setdiff(d_raters, anchored_raters)
      rater_ident <- ncol(r_info$null_proj) == 0L ||
        max(abs(r_info$null_proj[free_r, , drop = FALSE]), 0) < 1e-6
      rater_rmse <- if (!length(free_r)) {
        0
      } else if (rater_ident) {
        jml_scale * sqrt(mean(diag(r_info$cov)[free_r]))
      } else {
        NA_real_
      }

      usable_est <- switch(
        m_i,
        MML = mml_usable,
        JML = jml_all_usable,
        CML = if (rater_ident) 1 else 0,
        JML_jeffreys = if (rater_ident) 1 else 0
      )
      p_rmse_est <- if (m_i == "MML") person_rmse_mml else jml_scale * person_rmse_wle
      p_r2_est <- if (m_i == "MML") {
        person_r2_mml
      } else {
        max(0, min(1, marg_var / (marg_var + person_rmse_wle^2)))
      }

      # Primary contrast evaluation (first rater contrast or criterion contrast if requested)
      ct_name <- NA_character_
      ct_se <- NA_real_
      ct_ident <- NA
      ct_zones <- c(equiv = NA_real_, pos = NA_real_, neg = NA_real_, hold = NA_real_)
      all_ct <- c(rater_contrasts, criterion_contrasts)
      all_ct_facets <- c(rep("Rater", length(rater_contrasts)), rep("Criterion", length(criterion_contrasts)))
      if (length(all_ct) > 0L) {
        # Report worst-case (largest SE) across supplied contrasts so multi-panel designs screen conservatively
        ct_ses <- numeric(length(all_ct))
        ct_oks <- logical(length(all_ct))
        ct_truths <- numeric(length(all_ct))
        for (c_k in seq_along(all_ct)) {
          w_c <- all_ct[[c_k]]
          f_c <- all_ct_facets[c_k]
          f_cov <- extract_facet_cov(dec_use, f_c)
          ids_c <- names(w_c)[w_c != 0]
          w_vec <- numeric(nrow(f_cov$cov))
          names(w_vec) <- rownames(f_cov$cov)
          w_vec[ids_c] <- w_c[ids_c]
          # A population prior alone does not support a within-person comparison.
          null <- if (use_mml_cov) extract_facet_cov(dec_cml, f_c)$null_proj else f_cov$null_proj
          null_leak <- if (ncol(null)) max(abs(crossprod(w_vec / max(abs(w_vec)), null))) else 0
          ct_oks[c_k] <- null_leak < 1e-6
          v_c <- as.double(crossprod(w_vec, f_cov$cov %*% w_vec))
          ct_ses[c_k] <- if (ct_oks[c_k] && is.finite(v_c) && v_c >= 0) jml_scale * sqrt(v_c) else NA_real_
          eff_src <- if (f_c == "Rater") rater_severity else resolved_ctx[[f_c]]
          ct_truths[c_k] <- sum(w_c[ids_c] * eff_src[ids_c])
        }
        ct_ident <- all(ct_oks)
        pick_k <- if (any(!ct_oks)) which(!ct_oks)[1L] else which.max(ct_ses)
        ct_name <- if (length(all_ct) == 1L) names(all_ct)[1L] else paste0("maxSE:", names(all_ct)[pick_k])
        ct_se <- if (ct_ident) ct_ses[pick_k] else NA_real_
        if (!is.null(contrast_tolerance) && is.finite(ct_se)) {
          ct_zones <- analytical_three_zone_probs(ct_truths[pick_k], ct_se, interval_level, contrast_tolerance)
        }
      }

      reasons <- character()
      if (isFALSE(ov$WithinBudget)) reasons <- c(reasons, "Rating budget exceeded")
      if (isFALSE(ov$WithinRaterLimit)) reasons <- c(reasons, "Rater workload limit exceeded")
      if (!is.null(min_usable_rate) && usable_est < min_usable_rate) reasons <- c(reasons, "Low expected usable rate")
      if (!is.null(min_person_r2) && p_r2_est < min_person_r2) reasons <- c(reasons, "Low expected person r2")
      if (!is.null(max_person_rmse) && p_rmse_est > max_person_rmse) reasons <- c(reasons, "High expected person RMSE")
      if (!is.null(max_rater_rmse) && length(free_r) > 0L && (!is.finite(rater_rmse) || rater_rmse > max_rater_rmse)) {
        reasons <- c(reasons, if (!is.finite(rater_rmse)) "Rater scale unidentified" else "High expected rater RMSE")
      }
      if (length(all_ct) > 0L && !isTRUE(ct_ident)) {
        reasons <- c(reasons, "Contrast unidentified")
      }

      # Normalized deficit score (0 when passing all thresholds; smaller is closer to passing)
      deficit <- 0
      if (!is.null(min_usable_rate)) deficit <- deficit + max(0, min_usable_rate - usable_est)
      if (!is.null(min_person_r2)) deficit <- deficit + max(0, min_person_r2 - p_r2_est)
      if (!is.null(max_person_rmse) && max_person_rmse > 0) {
        deficit <- deficit + max(0, (p_rmse_est - max_person_rmse) / max_person_rmse)
      }
      if (!is.null(max_rater_rmse) && length(free_r) > 0L) {
        deficit <- deficit + if (!is.finite(rater_rmse)) 10 else max(0, (rater_rmse - max_rater_rmse) / max(0.05, max_rater_rmse))
      }

      data.frame(
        Design = if (length(methods) > 1L) sprintf("%s [%s]", d_name, m_i) else d_name,
        BaseDesign = d_name,
        Estimator = m_i,
        Examinees = P,
        Raters = length(d_raters),
        RatingCells = N,
        FiedlerValue = ov$FiedlerValue,
        AnalyticalUsableRate = usable_est,
        AnalyticalNonExtremeRate = non_extreme_rate,
        AnalyticalPersonR2 = p_r2_est,
        AnalyticalPersonRMSE = p_rmse_est,
        AnalyticalRaterRMSE = rater_rmse,
        Contrast = ct_name,
        ContrastIdentified = ct_ident,
        AnalyticalContrastSE = ct_se,
        AnalyticalEquivalenceRate = unname(ct_zones["equiv"]),
        AnalyticalPositiveRate = unname(ct_zones["pos"]),
        AnalyticalHoldRate = unname(ct_zones["hold"]),
        AnalyticalBiasSE = bias_se,
        AnalyticalBiasPower = bias_power,
        AnalyticalPass = length(reasons) == 0L,
        DeficitScore = deficit,
        ScreenDecision = if (!length(reasons)) "Pass (analytical)" else paste(reasons, collapse = "; "),
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, method_rows)
  }

  tbl <- do.call(rbind, lapply(names(designs), eval_one_design))
  rownames(tbl) <- NULL

  # Rank base designs: passing designs ordered by lowest RatingCells (then highest Fiedler / lowest RaterRMSE);
  # when fewer than top_k pass, fill remaining slots by smallest DeficitScore then lowest ContrastSE/RaterRMSE.
  base_names <- names(designs)
  base_summary <- lapply(base_names, function(bn) {
    sub <- tbl[tbl$BaseDesign == bn, , drop = FALSE]
    any_pass <- all(sub$AnalyticalPass)
    list(
      name = bn,
      all_pass = any_pass,
      any_pass = any(sub$AnalyticalPass),
      cells = sub$RatingCells[1L],
      deficit = mean(sub$DeficitScore),
      crit_se = if (any(is.finite(sub$AnalyticalContrastSE))) mean(sub$AnalyticalContrastSE, na.rm = TRUE) else
        if (any(is.finite(sub$AnalyticalRaterRMSE))) mean(sub$AnalyticalRaterRMSE, na.rm = TRUE) else sub$AnalyticalPersonRMSE[1L],
      fiedler = if (is.finite(sub$FiedlerValue[1L])) sub$FiedlerValue[1L] else -1
    )
  })
  pass_flag <- vapply(base_summary, `[[`, logical(1), "all_pass")
  cells_v <- vapply(base_summary, `[[`, numeric(1), "cells")
  def_v <- vapply(base_summary, `[[`, numeric(1), "deficit")
  se_v <- vapply(base_summary, `[[`, numeric(1), "crit_se")
  fied_v <- vapply(base_summary, `[[`, numeric(1), "fiedler")

  ord_pass <- which(pass_flag)[order(cells_v[pass_flag], se_v[pass_flag], -fied_v[pass_flag])]
  ord_fail <- which(!pass_flag)[order(def_v[!pass_flag], se_v[!pass_flag], cells_v[!pass_flag])]
  ranked_base <- base_names[c(ord_pass, ord_fail)]

  k_keep <- if (is.null(top_k)) length(ranked_base) else min(as.integer(top_k), length(ranked_base))
  selected_base <- ranked_base[seq_len(k_keep)]
  tbl$AnalyticalRank <- match(tbl$BaseDesign, ranked_base)
  tbl$SelectedForMC <- tbl$BaseDesign %in% selected_base
  tbl <- tbl[order(tbl$AnalyticalRank, match(tbl$Estimator, methods)), , drop = FALSE]
  rownames(tbl) <- NULL

  structure(
    list(
      table = tbl,
      selected_designs = selected_base,
      filtered_comparison = subset_candidate_designs(comparison, selected_base),
      settings = list(
        model = model, step_facet = resolved_step_facet, method = methods, quad_points = as.integer(quad_points),
        interval_level = interval_level, contrast_tolerance = contrast_tolerance,
        min_usable_rate = min_usable_rate, min_person_r2 = min_person_r2,
        max_person_rmse = max_person_rmse, max_rater_rmse = max_rater_rmse,
        top_k = top_k
      )
    ),
    class = "mfrmplanr_screen"
  )
}

print.mfrmplanr_screen <- function(x, digits = 3L, ...) {
  cat(sprintf(
    "Analytical Expected-Information Design Screen (%d candidate%s, %d selected for Monte Carlo)\n",
    length(unique(x$table$BaseDesign)),
    if (length(unique(x$table$BaseDesign)) == 1L) "" else "s",
    length(x$selected_designs)
  ))
  keep_cols <- c("Design", "RatingCells", "AnalyticalUsableRate", "AnalyticalPersonR2",
                 "AnalyticalPersonRMSE", "AnalyticalRaterRMSE",
                 if (any(!is.na(x$table$AnalyticalContrastSE))) "AnalyticalContrastSE",
                 if (any(!is.na(x$table$AnalyticalEquivalenceRate))) "AnalyticalEquivalenceRate",
                 if (any(!is.na(x$table$AnalyticalBiasPower))) "AnalyticalBiasPower",
                 "SelectedForMC", "ScreenDecision")
  disp <- x$table[, intersect(keep_cols, names(x$table)), drop = FALSE]
  num_c <- vapply(disp, is.numeric, logical(1))
  disp[num_c] <- lapply(disp[num_c], round, digits = digits)
  print(disp, row.names = FALSE)
  invisible(x)
}

summary.mfrmplanr_screen <- function(object, ...) {
  object$table
}

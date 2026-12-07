# Estimation-side remedies for halo / local dependence (within-performance ICC,
# Kish design-effect weighting, super-item sum-score bundling, cluster-robust SEs)
# and scale-invariant reporting-point contrast & ranking evaluations.

estimate_halo_design_effect <- function(design, scores, context_col = "Criterion") {
  # Unbiased non-iterative ANOVA/Henderson decomposition of within-(Person, Rater)
  # halo correlation rho_halo and Kish design effect DEFF = 1 + (C - 1) * rho_halo.
  if (!is.data.frame(design) || !all(c("Person", "Rater") %in% names(design))) {
    stop("`design` must be a data.frame containing 'Person' and 'Rater'.", call. = FALSE)
  }
  if (!context_col %in% names(design)) {
    return(list(n_criteria = 1L, var_error = NA_real_, var_halo = 0,
                halo_icc = 0, deff = 1.0))
  }
  y <- as.double(scores)
  ok <- is.finite(y)
  if (sum(ok) < 6L) {
    return(list(n_criteria = length(unique(design[[context_col]])),
                var_error = NA_real_, var_halo = 0, halo_icc = 0, deff = 1.0))
  }
  d <- design[ok, , drop = FALSE]
  y <- y[ok]

  c_lvls <- unique(as.character(d[[context_col]]))
  C_n <- length(c_lvls)
  if (C_n < 2L) {
    return(list(n_criteria = 1L, var_error = stats::var(y), var_halo = 0,
                halo_icc = 0, deff = 1.0))
  }

  # Remove criterion main effects
  c_idx <- match(as.character(d[[context_col]]), c_lvls)
  c_cnt <- tabulate(c_idx, C_n)
  c_mean <- as.double(rowsum(y, c_idx, reorder = FALSE)) / pmax(1L, c_cnt)
  y_c <- y - c_mean[c_idx]

  # Group by performance block: (Person, Rater, and any extra facets other than context_col)
  other_cols <- setdiff(names(d), c("Person", "Rater", context_col))
  pr_key <- do.call(paste, c(list(d$Person, d$Rater), lapply(other_cols, function(f) d[[f]]), list(sep = "\r")))
  u_pr <- unique(pr_key)
  pr_idx <- match(pr_key, u_pr)
  n_pr <- length(u_pr)
  c_per_pr <- tabulate(pr_idx, n_pr)
  pr_sum <- as.double(rowsum(y_c, pr_idx, reorder = FALSE))
  pr_mean <- pr_sum / pmax(1L, c_per_pr)

  # Within-(Person, Rater) residual sum of squares (halo h_pr cancels completely!)
  ss_w <- sum((y_c - pr_mean[pr_idx])^2)
  df_w <- sum(pmax(0L, c_per_pr - 1L)) - (C_n - 1L)
  if (df_w <= 0L) {
    return(list(n_criteria = C_n, var_error = NA_real_, var_halo = 0, halo_icc = 0, deff = 1.0))
  }
  ms_w <- ss_w / df_w

  # Between-rater-within-person (or within-(Person, Task)) mean square after OLS rater centering
  first_rows <- match(seq_len(n_pr), pr_idx)
  p_unit_key <- if (length(other_cols)) {
    do.call(paste, c(list(d$Person[first_rows]), lapply(other_cols, function(f) d[[f]][first_rows]), list(sep = "\r")))
  } else {
    as.character(d$Person[first_rows])
  }
  u_pu <- unique(p_unit_key)
  pu_idx <- match(p_unit_key, u_pu)
  n_pu <- length(u_pu)
  m_per_pu <- tabulate(pu_idx, n_pu)

  r_lvls <- unique(as.character(d$Rater[first_rows]))
  R_n <- length(r_lvls)
  r_idx_pr <- match(as.character(d$Rater[first_rows]), r_lvls)

  # Estimate rater main effects from within-person differences (fixed-effects sweep)
  A_pu <- matrix(0, nrow = n_pu, ncol = R_n)
  for (k in seq_len(n_pr)) {
    A_pu[pu_idx[k], r_idx_pr[k]] <- A_pu[pu_idx[k], r_idx_pr[k]] + 1
  }
  L_r <- rater_reduced_laplacian(A_pu)
  pu_mean_raw <- as.double(rowsum(pr_mean, pu_idx, reorder = FALSE)) / pmax(1L, m_per_pu)
  dev_raw <- pr_mean - pu_mean_raw[pu_idx]
  rhs_r <- numeric(R_n)
  rs_r <- rowsum(dev_raw, r_idx_pr, reorder = FALSE)
  rhs_r[as.integer(rownames(rs_r))] <- as.double(rs_r)
  beta_r <- as.double(pseudoinverse_psd(L_r)$pinv %*% rhs_r)
  pr_clean <- pr_mean - beta_r[r_idx_pr]
  pu_mean_clean <- as.double(rowsum(pr_clean, pu_idx, reorder = FALSE)) / pmax(1L, m_per_pu)
  Multi <- m_per_pu[pu_idx] >= 2L
  c_bar <- mean(c_per_pr[Multi])
  ss_b <- sum(c_per_pr[Multi] * (pr_clean[Multi] - pu_mean_clean[pu_idx[Multi]])^2)
  rank_r <- pseudoinverse_psd(L_r)$rank
  df_b <- sum(pmax(0L, m_per_pu - 1L)) - rank_r

  if (df_b <= 0L || !is.finite(c_bar) || c_bar <= 1) {
    return(list(n_criteria = C_n, var_error = ms_w, var_halo = 0, halo_icc = 0, deff = 1.0))
  }
  ms_b <- ss_b / df_b
  var_halo <- max(0, (ms_b - ms_w) / c_bar)
  tot_var <- ms_w + var_halo
  icc <- if (tot_var > 0) var_halo / tot_var else 0
  deff <- 1 + (c_bar - 1) * icc
  list(
    n_criteria = C_n,
    var_error = ms_w,
    var_halo = var_halo,
    halo_icc = icc,
    deff = max(1.0, deff)
  )
}

collapse_criteria_bundle <- function(design, score_mat, obs_mat = NULL,
                                     rating_min = 0L, rating_max = 4L,
                                     reference_plan = NULL, context_col = "Criterion") {
  # Collapses all levels of `context_col` within each (Person, Rater, other facets)
  # performance into a single super-item polytomous sum score to eliminate halo dependence.
  if (!context_col %in% names(design)) {
    stop("`halo_remedy = 'bundle_sum'` requires a '", context_col, "' column in candidate designs.",
         call. = FALSE)
  }
  keep_cols <- setdiff(names(design), context_col)
  c_lvls <- unique(as.character(design[[context_col]]))
  C_n <- length(c_lvls)
  if (C_n < 2L) {
    return(list(
      design = design, score_mat = score_mat, obs_mat = obs_mat,
      n_criteria = 1L, rating_min = rating_min, rating_max = rating_max,
      reference_plan = reference_plan
    ))
  }

  cell_key <- do.call(paste, c(lapply(keep_cols, function(f) design[[f]]), list(sep = "\r")))
  u_keys <- unique(cell_key)
  grp <- match(cell_key, u_keys)
  n_bundle <- length(u_keys)
  cnt_per_b <- tabulate(grp, n_bundle)
  if (any(cnt_per_b != C_n)) {
    stop("`halo_remedy = 'bundle_sum'` requires complete ", context_col,
         " rubrics (", C_n, " criteria) within each scheduled performance.", call. = FALSE)
  }

  first_idx <- match(seq_len(n_bundle), grp)
  design_b <- design[first_idx, keep_cols, drop = FALSE]
  rownames(design_b) <- NULL

  # Sum score matrix within each bundle
  sum_mat <- rowsum(score_mat, grp, reorder = FALSE)
  sum_mat <- sum_mat[match(seq_len(n_bundle), as.integer(rownames(sum_mat))), , drop = FALSE]
  storage.mode(sum_mat) <- "integer"

  obs_b <- NULL
  if (!is.null(obs_mat)) {
    obs_cnt <- rowsum(obs_mat * 1L, grp, reorder = FALSE)
    obs_cnt <- obs_cnt[match(seq_len(n_bundle), as.integer(rownames(obs_cnt))), , drop = FALSE]
    obs_b <- obs_cnt == C_n
  }

  ref_b <- NULL
  if (!is.null(reference_plan)) {
    ref_keep <- intersect(keep_cols, names(reference_plan))
    rk <- do.call(paste, c(lapply(ref_keep, function(f) reference_plan[[f]]), list(sep = "\r")))
    u_rk <- unique(rk)
    m_rk <- match(rk, u_rk)
    w_sum <- as.double(rowsum(reference_plan$Weight, m_rk, reorder = FALSE))
    ref_b <- reference_plan[match(seq_along(u_rk), m_rk), ref_keep, drop = FALSE]
    ref_b$Weight <- w_sum / sum(w_sum)
    rownames(ref_b) <- NULL
  }

  list(
    design = design_b,
    score_mat = sum_mat,
    obs_mat = obs_b,
    n_criteria = C_n,
    rating_min = as.integer(C_n * rating_min),
    rating_max = as.integer(C_n * rating_max),
    reference_plan = ref_b
  )
}

logit_contrast_to_reporting_rows <- function(rows, object, gh_points = 21L) {
  if (is.null(rows) || !nrow(rows)) return(rows)
  st <- object$settings
  steps <- st$thresholds
  if (!is.list(steps)) steps <- list(steps)
  gh <- gauss_hermite_rule(gh_points)
  theta <- gh$nodes * (st$ability_sd %||% 1)
  k <- 0:length(steps[[1L]])
  reference <- lapply(steps, function(s) {
    sweep(outer(theta, k), 2L, c(0, cumsum(s - mean(s))), "-")
  })
  # Symmetric severity shifts on the same reference rubric for every endpoint and truth.
  moments <- function(shift) {
    logits <- lapply(reference, function(base) {
      lp <- sweep(base, 2L, k * shift, "-")
      prob <- exp(lp - apply(lp, 1L, max))
      prob <- prob / rowSums(prob)
      mu <- drop(prob %*% k)
      c(mean = sum(gh$weights * mu), slope = sum(gh$weights * (drop(prob %*% k^2) - mu^2)))
    })
    Reduce("+", logits) / length(logits)
  }
  values <- unique(unlist(rows[c("Truth", "Estimate", "Lower", "Upper")], use.names = FALSE))
  values <- values[is.finite(values)]
  mapped <- vapply(values, function(delta) {
    lo <- moments(-delta / 2)
    hi <- moments(delta / 2)
    c(points = unname(lo["mean"] - hi["mean"]), slope = unname((lo["slope"] + hi["slope"]) / 2))
  }, c(points = 0, slope = 0))
  out <- rows
  for (field in c("Truth", "Estimate", "Lower", "Upper")) {
    out[[field]] <- unname(mapped["points", match(rows[[field]], values)])
  }
  out$ReportingSlope <- unname(mapped["slope", match(rows$Estimate, values)])
  out$SE <- rows$SE * out$ReportingSlope
  out$Scale <- "reporting_points"
  ok <- out$Provided & is.finite(out$Lower) & is.finite(out$Upper) & is.finite(out$Truth)
  out$Covered[ok] <- out$Lower[ok] <= out$Truth[ok] & out$Truth[ok] <= out$Upper[ok]
  out
}

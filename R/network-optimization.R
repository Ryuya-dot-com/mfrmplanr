# Mathematical optimization of sparse assignment networks, K >= 3 multi-panel
# linking topologies, and sequential operational progress monitoring.

rater_reduced_laplacian <- function(A, fixed_ids = NULL) {
  # Reduced rater information Laplacian after profiling examinee intercepts:
  # L_R = diag(colSums(A)) - A' diag(1 / rowSums(A)) A
  m_p <- rowSums(A)
  d_r <- colSums(A)
  inv_m <- ifelse(m_p > 0, 1 / m_p, 0)
  inv_m[rownames(A) %in% fixed_ids] <- 0
  L <- diag(d_r, nrow = ncol(A)) - crossprod(A, A * inv_m)
  0.5 * (L + t(L))
}

bipartite_components_from_incidence <- function(A) {
  P <- nrow(A)
  R <- ncol(A)
  parent <- seq_len(P + R)
  find_root <- function(u) {
    while (parent[u] != u) {
      parent[u] <<- parent[parent[u]]
      u <- parent[u]
    }
    u
  }
  edges <- which(A > 0L, arr.ind = TRUE)
  for (k in seq_len(nrow(edges))) {
    rp <- find_root(edges[k, 1L])
    rr <- find_root(P + edges[k, 2L])
    if (rp != rr) parent[max(rp, rr)] <- min(rp, rr)
  }
  roots <- vapply(seq_len(P + R), find_root, integer(1))
  comp <- match(roots, unique(roots))
  list(person = comp[seq_len(P)], rater = comp[P + seq_len(R)], n_components = max(comp))
}

laplacian_objective <- function(L, criterion = c("A_optimal", "fiedler", "contrast_optimal", "D_optimal"),
                                C_mat = NULL) {
  # Returns a scalar penalty to MINIMIZE. Disconnected graphs receive a large
  # component penalty so optimization always drives toward full connectivity first.
  eg <- eigen(L, symmetric = TRUE)
  R <- nrow(L)
  if (R <= 1L) return(list(loss = 0, fiedler = NA_real_, trace_pinv = 0, connected = TRUE))
  vals <- eg$values
  vecs <- eg$vectors
  scale_tol <- 1e-9 * max(1, vals[1L])
  n_zero <- sum(vals <= scale_tol)
  fiedler <- vals[R - 1L]
  connected <- n_zero == 1L
  pos <- vals > scale_tol
  V_pos <- vecs[, pos, drop = FALSE]
  vals_pos <- vals[pos]
  pinv <- if (any(pos)) V_pos %*% (t(V_pos) / vals_pos) else matrix(0, R, R)
  tr_pinv <- sum(diag(pinv)) / R

  if (!connected) {
    # Penalize extra zero eigenvalues heavily while rewarding within-component trace reduction
    return(list(
      loss = 1e6 * (n_zero - 1L) + tr_pinv,
      fiedler = max(0, fiedler),
      trace_pinv = NA_real_,
      connected = FALSE
    ))
  }

  loss <- switch(
    criterion,
    A_optimal = tr_pinv,
    fiedler = -fiedler + 1e-4 * tr_pinv,
    D_optimal = -sum(log(vals_pos)) / (R - 1L),
    contrast_optimal = {
      null_v <- vecs[, !pos, drop = FALSE]
      leak <- if (ncol(null_v) > 0L) max(abs(crossprod(C_mat, null_v))) else 0
      if (leak > 1e-6) {
        1e5 + tr_pinv
      } else {
        vars <- colSums(C_mat * (pinv %*% C_mat))
        max(vars) + 1e-3 * mean(vars)
      }
    }
  )
  list(loss = loss, fiedler = fiedler, trace_pinv = tr_pinv, connected = TRUE)
}

assignment_order <- function(labels, ids, what) {
  if (is.null(labels)) return(seq_along(ids))
  if (anyNA(labels) || anyDuplicated(labels) || !setequal(labels, ids))
    stop(what, " must name every ID exactly once.", call. = FALSE)
  match(ids, labels)
}

assignment_capacity <- function(x, ids, n, minimum = 1L) {
  if (is.null(x)) return(rep.int(n, length(ids)))
  if (!is.numeric(x) || !is.null(dim(x)) || length(x) != length(ids) ||
      any(!is.finite(x)) || any(x < minimum | x != trunc(x)))
    stop("Supply one whole-number capacity per rater, each >= ", minimum, ".", call. = FALSE)
  as.integer(pmin(n, x[assignment_order(names(x), ids, "Rater capacities")]))
}

# A greedy construction can fail even when another workload vector works.
# Select eligible edges and send one unit from rater 1 to every other node.
# The two nonnegative flows on each edge can only use a selected edge.
connected_assignment <- function(demand, cap, target, allowed) {
  P <- length(demand)
  R <- length(cap)
  if (is.null(allowed)) allowed <- matrix(TRUE, P, R)
  infeasible <- function() stop("No feasible connected assignment under these constraints.", call. = FALSE)
  if (any(rowSums(allowed) < demand) || any(colSums(allowed) == 0L)) infeasible()
  edges <- which(allowed, arr.ind = TRUE)
  p <- edges[, 1L]
  r <- edges[, 2L]
  n <- nrow(edges)
  i <- seq_len(n)
  j <- seq_len(R)
  nodes <- P + R
  # Rows: exact demand, workload caps, excess over target, flow balance, edge bounds.
  mat <- rbind(cbind(p, i, 1), cbind(P + r, i, 1),
               cbind(nodes + r, i, 1), cbind(nodes + j, 3*n + j, -1),
               cbind(R + nodes + p, n+i, 1), cbind(R + nodes + p, 2*n+i, -1),
               cbind(R + nodes + P+r, n+i, -1), cbind(R + nodes + P+r, 2*n+i, 1),
               cbind(R + 2*nodes + i, i, 1-nodes),
               cbind(R + 2*nodes + i, n+i, 1), cbind(R + 2*nodes + i, 2*n+i, 1))
  balance <- rep.int(1, nodes)
  balance[P + 1L] <- 1 - nodes
  sol <- lpSolve::lp(objective.in = c(numeric(3*n), rep.int(1, R)), binary.vec = i,
                     dense.const = mat,
                     const.dir = rep(c("=", "<=", "=", "<="), c(P, 2*R, nodes, n)),
                     const.rhs = c(demand, cap, target, balance, numeric(n)))
  if (sol$status == 2L) infeasible()
  if (sol$status != 0L) stop("Assignment search unresolved (solver status ", sol$status, ").", call. = FALSE)
  A <- matrix(0L, P, R)
  A[edges] <- as.integer(sol$solution[i] > 0.5)
  if (any(rowSums(A) != demand) || any(colSums(A) > cap) ||
      bipartite_components_from_incidence(A)$n_components != 1L)
    stop("Assignment search unresolved after checking the solver result.", call. = FALSE)
  A
}

construct_degree_bipartite <- function(m_vec, d_vec, allowed = NULL) {
  P <- length(m_vec)
  R <- length(d_vec)
  A <- matrix(0L, nrow = P, ncol = R)
  rem_r <- as.integer(d_vec)
  p_order <- order(m_vec, decreasing = TRUE)
  for (p in p_order) {
    need <- m_vec[p]
    if (need == 0L) next
    elig <- if (is.null(allowed)) which(rem_r > 0L) else which(rem_r > 0L & allowed[p, ])
    if (length(elig) < need) return(NULL)
    # Pick raters with highest remaining capacity (Havel-Hakimi / Gale-Ryser rule)
    pick <- elig[order(rem_r[elig], decreasing = TRUE)[seq_len(need)]]
    A[p, pick] <- 1L
    rem_r[pick] <- rem_r[pick] - 1L
  }
  A
}

expand_pairs_with_context <- function(person_ids, rater_ids, criteria = NULL, extra_facets = NULL) {
  ctx_list <- normalize_context_facets(criteria, extra_facets)
  ctx_grid <- build_context_grid(ctx_list)
  base_df <- data.frame(Person = person_ids, Rater = rater_ids, stringsAsFactors = FALSE)
  if (is.null(ctx_grid)) return(base_df)
  n_pairs <- nrow(base_df)
  n_ctx <- nrow(ctx_grid)
  out <- cbind(
    base_df[rep(seq_len(n_pairs), each = n_ctx), , drop = FALSE],
    ctx_grid[rep(seq_len(n_ctx), times = n_pairs), , drop = FALSE]
  )
  rownames(out) <- NULL
  out
}

optimize_rating_design <- function(n_examinees,
                                   n_raters,
                                   raters_per_examinee = 2L,
                                   rater_capacity = NULL,
                                   criteria = NULL,
                                   extra_facets = NULL,
                                   allowed_raters = NULL,
                                   criterion = c("A_optimal", "fiedler", "contrast_optimal", "D_optimal"),
                                   contrast_weights = NULL,
                                   max_swaps = 1500L,
                                   seed = NULL) {
  criterion <- match.arg(criterion)
  if (!whole_number(n_examinees) || n_examinees < 2L) {
    stop("`n_examinees` must be an integer >= 2.", call. = FALSE)
  }
  if (!whole_number(n_raters) || n_raters < 2L) {
    stop("`n_raters` must be an integer >= 2.", call. = FALSE)
  }
  if (!whole_number(max_swaps) || max_swaps < 0L) {
    stop("`max_swaps` must be a nonnegative integer.", call. = FALSE)
  }
  P <- as.integer(n_examinees)
  R <- as.integer(n_raters)
  p_names <- paste0("p", seq_len(P))
  r_names <- paste0("r", seq_len(R))

  if (length(raters_per_examinee) == 1L) {
    if (!whole_number(raters_per_examinee) || raters_per_examinee < 1L || raters_per_examinee > R) {
      stop("`raters_per_examinee` must be an integer between 1 and `n_raters`.", call. = FALSE)
    }
    m_vec <- rep.int(as.integer(raters_per_examinee), P)
  } else if (length(raters_per_examinee) == P && all(is.finite(raters_per_examinee)) &&
             all(raters_per_examinee == trunc(raters_per_examinee)) &&
             all(raters_per_examinee >= 1 & raters_per_examinee <= R)) {
    m_vec <- as.integer(raters_per_examinee[assignment_order(names(raters_per_examinee), p_names, "Demand")])
  } else {
    stop("`raters_per_examinee` must be a scalar or length-`n_examinees` integer vector in 1..n_raters.",
         call. = FALSE)
  }

  M_tot <- sum(m_vec)
  if (M_tot < R) stop("Total assignments must be at least `n_raters` so every rater is used.", call. = FALSE)
  if (sum(m_vec - 1L) < R - 1L) {
    stop("Too few multi-rater examinees to connect all ", R, " raters.", call. = FALSE)
  }

  cap <- assignment_capacity(rater_capacity, r_names, P)
  if (is.null(rater_capacity)) {
    base_d <- M_tot %/% R
    rem_d <- M_tot %% R
    d_vec <- rep.int(base_d, R)
    if (rem_d > 0L) d_vec[seq_len(rem_d)] <- d_vec[seq_len(rem_d)] + 1L
  } else {
    if (sum(cap) < M_tot) {
      stop("Sum of `rater_capacity` (", sum(cap), ") is smaller than total required assignments (", M_tot, ").",
           call. = FALSE)
    }
    # Allocate at least 1 script per rater, then proportional to spare capacity
    d_vec <- rep.int(1L, R)
    rem_M <- M_tot - R
    spare <- cap - 1L
    if (rem_M > 0L && sum(spare) > 0L) {
      raw_add <- rem_M * (spare / sum(spare))
      add_fl <- pmin(spare, as.integer(floor(raw_add)))
      d_vec <- d_vec + add_fl
      leftover <- rem_M - sum(add_fl)
      if (leftover > 0L) {
        elig_r <- which(d_vec < cap)
        ord_r <- elig_r[order((raw_add - add_fl)[elig_r], cap[elig_r] - d_vec[elig_r], decreasing = TRUE)]
        while (leftover > 0L && length(ord_r) > 0L) {
          take <- utils::head(ord_r, min(leftover, length(ord_r)))
          d_vec[take] <- d_vec[take] + 1L
          leftover <- leftover - length(take)
          ord_r <- which(d_vec < cap)
        }
      }
    }
  }

  if (!is.null(allowed_raters)) {
    if (!is.logical(allowed_raters) || anyNA(allowed_raters) || !is.matrix(allowed_raters) || nrow(allowed_raters) != P || ncol(allowed_raters) != R) {
      stop("`allowed_raters` must be a logical matrix of dimension n_examinees x n_raters.", call. = FALSE)
    }
    allowed_raters <- allowed_raters[assignment_order(rownames(allowed_raters), p_names, "Eligibility rows"),
                                     assignment_order(colnames(allowed_raters), r_names, "Eligibility columns"),
                                     drop = FALSE]
  }

  C_mat <- NULL
  if (criterion == "contrast_optimal") {
    if (is.null(contrast_weights)) {
      stop("Supply `contrast_weights` (named numeric vector or list of vectors) when `criterion = 'contrast_optimal'`.",
           call. = FALSE)
    }
    cw_list <- if (is.list(contrast_weights)) contrast_weights else list(target = contrast_weights)
    C_mat <- matrix(0, nrow = R, ncol = length(cw_list), dimnames = list(r_names, NULL))
    for (j in seq_along(cw_list)) {
      w <- cw_list[[j]]
      if (is.null(names(w)) && length(w) == R) names(w) <- r_names
      if (is.null(names(w)) || any(!names(w) %in% r_names) || abs(sum(w)) > 1e-8) {
        stop("Each contrast weight vector must have rater names in r1..rR and sum to zero.", call. = FALSE)
      }
      C_mat[names(w), j] <- as.double(w)
    }
  }

  if (!is.null(seed)) {
    old_seed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      get(".Random.seed", envir = globalenv(), inherits = FALSE)
    } else NULL
    on.exit({
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
          rm(".Random.seed", envir = globalenv())
        }
      } else {
        assign(".Random.seed", old_seed, envir = globalenv())
      }
    }, add = TRUE)
    set.seed(as.integer(seed))
  }

  A <- construct_degree_bipartite(m_vec, d_vec, allowed_raters)
  if (is.null(A)) A <- connected_assignment(m_vec, cap, d_vec, allowed_raters)
  L <- rater_reduced_laplacian(A)
  cur <- laplacian_objective(L, criterion, C_mat)
  init_obj <- cur

  # Margin-preserving 2-edge swap search with rank-2 Laplacian updates
  accepted <- 0L
  inv_m <- 1 / m_vec
  multi_p <- which(m_vec < R)
  if (max_swaps > 0L && length(multi_p) >= 2L) {
    for (step in seq_len(max_swaps)) {
      # When disconnected, preferentially pick examinees in different components
      if (!cur$connected) {
        cp <- bipartite_components_from_incidence(A)$person
        u_cp <- unique(cp[multi_p])
        if (length(u_cp) >= 2L) {
          c_pair <- sample(u_cp, 2L)
          cands1 <- multi_p[cp[multi_p] == c_pair[1L]]
          cands2 <- multi_p[cp[multi_p] == c_pair[2L]]
          p1 <- cands1[sample.int(length(cands1), 1L)]
          p2 <- cands2[sample.int(length(cands2), 1L)]
        } else {
          pair_p <- sample(multi_p, 2L)
          p1 <- pair_p[1L]; p2 <- pair_p[2L]
        }
      } else {
        pair_p <- sample(multi_p, 2L)
        p1 <- pair_p[1L]; p2 <- pair_p[2L]
      }

      r1_pool <- which(A[p1, ] == 1L & A[p2, ] == 0L)
      r2_pool <- which(A[p2, ] == 1L & A[p1, ] == 0L)
      if (!is.null(allowed_raters)) {
        r1_pool <- r1_pool[allowed_raters[p2, r1_pool]]
        r2_pool <- r2_pool[allowed_raters[p1, r2_pool]]
      }
      if (!length(r1_pool) || !length(r2_pool)) next
      r1 <- r1_pool[sample.int(length(r1_pool), 1L)]
      r2 <- r2_pool[sample.int(length(r2_pool), 1L)]

      # Incremental O(m_p) update to L = diag(d) - sum_p (1/m_p) a_p a_p'
      L_cand <- L
      old1 <- which(A[p1, ] == 1L)
      new1 <- c(setdiff(old1, r1), r2)
      L_cand[old1, old1] <- L_cand[old1, old1] + inv_m[p1]
      L_cand[new1, new1] <- L_cand[new1, new1] - inv_m[p1]

      old2 <- which(A[p2, ] == 1L)
      new2 <- c(setdiff(old2, r2), r1)
      L_cand[old2, old2] <- L_cand[old2, old2] + inv_m[p2]
      L_cand[new2, new2] <- L_cand[new2, new2] - inv_m[p2]

      cand <- laplacian_objective(L_cand, criterion, C_mat)
      if (cand$loss < cur$loss - 1e-12) {
        A[p1, r1] <- 0L; A[p1, r2] <- 1L
        A[p2, r2] <- 0L; A[p2, r1] <- 1L
        L <- L_cand
        cur <- cand
        accepted <- accepted + 1L
      }
    }
  }

  if (!cur$connected) {
    A <- connected_assignment(m_vec, cap, d_vec, allowed_raters)
    cur <- laplacian_objective(rater_reduced_laplacian(A), criterion, C_mat)
  }

  edges_idx <- which(A == 1L, arr.ind = TRUE)
  edges_idx <- edges_idx[order(edges_idx[, 1L], edges_idx[, 2L]), , drop = FALSE]
  design_df <- expand_pairs_with_context(
    p_names[edges_idx[, 1L]],
    r_names[edges_idx[, 2L]],
    criteria = criteria,
    extra_facets = extra_facets
  )
  attr(design_df, "optimization") <- list(
    criterion = criterion,
    max_swaps = as.integer(max_swaps),
    accepted_swaps = accepted,
    initial_loss = init_obj$loss,
    final_loss = cur$loss,
    initial_fiedler = init_obj$fiedler,
    final_fiedler = cur$fiedler,
    initial_trace_pinv = init_obj$trace_pinv,
    final_trace_pinv = cur$trace_pinv,
    rater_workloads = stats::setNames(colSums(A), r_names)
  )
  design_df
}

create_multi_panel_design <- function(panel_examinees,
                                      panel_raters,
                                      n_panels = NULL,
                                      raters_per_examinee = 2L,
                                      bridge_examinees = 4L,
                                      link_topology = c("ring", "chain", "hub", "complete"),
                                      hub_panel = 1L,
                                      criteria = NULL,
                                      extra_facets = NULL,
                                      panel_ability_means = NULL) {
  link_topology <- match.arg(link_topology)
  if (is.null(n_panels)) {
    n_panels <- max(length(panel_examinees), length(panel_raters))
    if (n_panels < 2L) n_panels <- 3L
  }
  if (!whole_number(n_panels) || n_panels < 2L) {
    stop("`n_panels` must be an integer >= 2.", call. = FALSE)
  }
  K_pan <- as.integer(n_panels)
  if (length(panel_examinees) == 1L) panel_examinees <- rep.int(as.integer(panel_examinees), K_pan)
  if (length(panel_raters) == 1L) panel_raters <- rep.int(as.integer(panel_raters), K_pan)
  if (length(panel_examinees) != K_pan || any(!is.finite(panel_examinees)) ||
      any(panel_examinees < 1 | panel_examinees != trunc(panel_examinees))) {
    stop("`panel_examinees` must be a positive integer scalar or length-`n_panels` vector.", call. = FALSE)
  }
  if (length(panel_raters) != K_pan || any(!is.finite(panel_raters)) ||
      any(panel_raters < 1 | panel_raters != trunc(panel_raters))) {
    stop("`panel_raters` must be a positive integer scalar or length-`n_panels` vector.", call. = FALSE)
  }
  panel_examinees <- as.integer(panel_examinees)
  panel_raters <- as.integer(panel_raters)
  k <- as.integer(raters_per_examinee)
  b_per_link <- as.integer(bridge_examinees)
  if (!whole_number(k) || k < 2L) {
    stop("`raters_per_examinee` must be >= 2 to link multiple panels.", call. = FALSE)
  }
  if (!whole_number(b_per_link) || b_per_link < 0L) {
    stop("`bridge_examinees` must be a nonnegative whole number.", call. = FALSE)
  }
  if (!whole_number(hub_panel) || hub_panel < 1L || hub_panel > K_pan) {
    stop("`hub_panel` must be a panel index between 1 and `n_panels`.", call. = FALSE)
  }

  # Build inter-panel link edges (unordered panel pairs)
  link_pairs <- switch(
    link_topology,
    chain = cbind(seq_len(K_pan - 1L), seq_len(K_pan - 1L) + 1L),
    ring = if (K_pan == 2L) matrix(c(1L, 2L), nrow = 1L) else
      rbind(cbind(seq_len(K_pan - 1L), seq_len(K_pan - 1L) + 1L), c(K_pan, 1L)),
    hub = {
      others <- setdiff(seq_len(K_pan), as.integer(hub_panel))
      cbind(rep.int(as.integer(hub_panel), length(others)), others)
    },
    complete = t(utils::combn(K_pan, 2L))
  )

  panel_labels <- paste0("Panel", seq_len(K_pan))
  P_tot <- sum(panel_examinees)
  R_tot <- sum(panel_raters)
  p_ids <- paste0("p", seq_len(P_tot))
  r_ids <- paste0("r", seq_len(R_tot))

  p_ends <- cumsum(panel_examinees)
  p_starts <- c(1L, utils::head(p_ends, -1L) + 1L)
  p_groups <- lapply(seq_len(K_pan), function(g) seq.int(p_starts[g], p_ends[g]))

  r_ends <- cumsum(panel_raters)
  r_starts <- c(1L, utils::head(r_ends, -1L) + 1L)
  r_groups <- lapply(seq_len(K_pan), function(g) seq.int(r_starts[g], r_ends[g]))

  # Reserve bridge examinees from the two linked panels symmetrically without exceeding panel sizes
  used_bridge <- replicate(K_pan, integer(0), simplify = FALSE)
  bridge_alloc <- vector("list", nrow(link_pairs))
  for (e_i in seq_len(nrow(link_pairs))) {
    if (b_per_link == 0L) {
      bridge_alloc[[e_i]] <- integer(0)
      next
    }
    g1 <- link_pairs[e_i, 1L]
    g2 <- link_pairs[e_i, 2L]
    avail1 <- setdiff(p_groups[[g1]], used_bridge[[g1]])
    avail2 <- setdiff(p_groups[[g2]], used_bridge[[g2]])
    if (length(avail1) + length(avail2) < b_per_link) {
      stop(sprintf(
        "Link %s-%s needs %d bridge examinees, but only %d unallocated examinees remain in those two panels.",
        panel_labels[g1], panel_labels[g2], b_per_link, length(avail1) + length(avail2)
      ), call. = FALSE)
    }
    n1 <- min(length(avail1), ceiling(b_per_link / 2))
    n2 <- min(length(avail2), b_per_link - n1)
    if (n1 + n2 < b_per_link) n1 <- b_per_link - n2
    take1 <- utils::head(avail1, n1)
    take2 <- utils::head(avail2, n2)
    used_bridge[[g1]] <- c(used_bridge[[g1]], take1)
    used_bridge[[g2]] <- c(used_bridge[[g2]], take2)
    bridge_alloc[[e_i]] <- c(take1, take2)
  }

  # Within-panel non-bridge examinees require panel size >= k
  for (g in seq_len(K_pan)) {
    non_b <- setdiff(p_groups[[g]], used_bridge[[g]])
    if (length(non_b) > 0L && panel_raters[g] < k) {
      stop(sprintf(
        "%s has %d non-bridge examinees, which requires panel_raters[%d] >= raters_per_examinee (%d).",
        panel_labels[g], length(non_b), g, k
      ), call. = FALSE)
    }
  }

  A <- matrix(0L, nrow = P_tot, ncol = R_tot)
  # 1. Assign bridge examinees across their two linked panels (cyclic rotation for balanced load)
  for (e_i in seq_len(nrow(link_pairs))) {
    b_p <- bridge_alloc[[e_i]]
    if (!length(b_p)) next
    g1 <- link_pairs[e_i, 1L]
    g2 <- link_pairs[e_i, 2L]
    rg1 <- r_groups[[g1]]
    rg2 <- r_groups[[g2]]
    if (length(rg1) + length(rg2) < k) {
      stop("Combined raters in linked panels are fewer than `raters_per_examinee`.", call. = FALSE)
    }
    k1 <- min(length(rg1), max(1L, ceiling(k / 2)))
    k2 <- k - k1
    if (k2 > length(rg2)) {
      k2 <- length(rg2)
      k1 <- k - k2
    }
    for (idx in seq_along(b_p)) {
      p_row <- b_p[idx]
      sel1 <- rg1[((idx - 1L) * k1 + seq_len(k1) - 1L) %% length(rg1) + 1L]
      sel2 <- rg2[((idx - 1L) * k2 + seq_len(k2) - 1L) %% length(rg2) + 1L]
      A[p_row, c(sel1, sel2)] <- 1L
    }
  }

  # 2. Assign remaining home-panel examinees in a connected spiral within each panel
  for (g in seq_len(K_pan)) {
    non_b <- setdiff(p_groups[[g]], used_bridge[[g]])
    rg <- r_groups[[g]]
    # Start offset balances rater load after bridge assignments
    cur_loads <- colSums(A[, rg, drop = FALSE])
    start_off <- which.min(cur_loads) - 1L
    for (idx in seq_along(non_b)) {
      p_row <- non_b[idx]
      sel <- rg[(start_off + (idx - 1L) * (k - 1L) + seq_len(k) - 1L) %% length(rg) + 1L]
      A[p_row, sel] <- 1L
    }
  }

  edges_idx <- which(A == 1L, arr.ind = TRUE)
  edges_idx <- edges_idx[order(edges_idx[, 1L], edges_idx[, 2L]), , drop = FALSE]
  design_df <- expand_pairs_with_context(
    p_ids[edges_idx[, 1L]],
    r_ids[edges_idx[, 2L]],
    criteria = criteria,
    extra_facets = extra_facets
  )

  rater_panel_map <- stats::setNames(rep(panel_labels, times = panel_raters), r_ids)
  person_panel_map <- stats::setNames(rep(panel_labels, times = panel_examinees), p_ids)

  # Build reference-panel (vs Panel1 / hub_panel) and all-pairwise zero-sum rater contrast vectors
  make_pair_contrast <- function(g_pos, g_neg) {
    w <- stats::setNames(numeric(R_tot), r_ids)
    w[r_ids[r_groups[[g_pos]]]] <-  1 / length(r_groups[[g_pos]])
    w[r_ids[r_groups[[g_neg]]]] <- -1 / length(r_groups[[g_neg]])
    w
  }
  ref_g <- as.integer(hub_panel)
  other_g <- setdiff(seq_len(K_pan), ref_g)
  contrasts_vs_ref <- stats::setNames(
    lapply(other_g, function(g) make_pair_contrast(g, ref_g)),
    sprintf("%s_minus_%s", panel_labels[other_g], panel_labels[ref_g])
  )
  all_pairs <- t(utils::combn(K_pan, 2L))
  contrasts_pairwise <- stats::setNames(
    lapply(seq_len(nrow(all_pairs)), function(i) make_pair_contrast(all_pairs[i, 2L], all_pairs[i, 1L])),
    sprintf("%s_minus_%s", panel_labels[all_pairs[, 2L]], panel_labels[all_pairs[, 1L]])
  )

  ab_vec <- NULL
  if (!is.null(panel_ability_means)) {
    if (!is.numeric(panel_ability_means) || length(panel_ability_means) != K_pan || any(!is.finite(panel_ability_means))) {
      stop("`panel_ability_means` must be a finite numeric vector of length `n_panels`.", call. = FALSE)
    }
    ab_vec <- stats::setNames(rep(as.double(panel_ability_means), times = panel_examinees), p_ids)
  }

  structure(
    list(
      design = design_df,
      n_panels = K_pan,
      link_topology = link_topology,
      link_pairs = data.frame(
        PanelA = panel_labels[link_pairs[, 1L]],
        PanelB = panel_labels[link_pairs[, 2L]],
        BridgeExaminees = lengths(bridge_alloc),
        stringsAsFactors = FALSE
      ),
      rater_panels = rater_panel_map,
      person_panels = person_panel_map,
      ability_mean = ab_vec,
      contrasts_vs_ref = contrasts_vs_ref,
      contrasts_pairwise = contrasts_pairwise
    ),
    class = "mfrmplanr_multi_panel"
  )
}

print.mfrmplanr_multi_panel <- function(x, ...) {
  cat(sprintf(
    "Multi-Panel Rating Design (%d panels, topology = '%s', %d examinees, %d raters, %d rows)\n",
    x$n_panels, x$link_topology, length(x$person_panels), length(x$rater_panels), nrow(x$design)
  ))
  print(x$link_pairs, row.names = FALSE)
  invisible(x)
}

extract_planned_df <- function(planned_design) {
  if (inherits(planned_design, "mfrmplanr_multi_panel")) return(planned_design$design)
  if (inherits(planned_design, "mfrmplanr_designs")) {
    if (length(planned_design$designs) != 1L) {
      stop("Supply a single design table (e.g., `comparison$designs[[1]]`) rather than a multi-design list.",
           call. = FALSE)
    }
    return(planned_design$designs[[1L]])
  }
  if (!is.data.frame(planned_design) || !all(c("Person", "Rater") %in% names(planned_design))) {
    stop("`planned_design` must be a design data.frame containing 'Person' and 'Rater'.", call. = FALSE)
  }
  planned_design
}

observed_assignments <- function(plan, data, score_col) {
  if (!is.data.frame(data) || !all(c("Person", "Rater") %in% names(data)))
    stop("Supply observed Person and Rater columns.", call. = FALSE)
  for (key in c("Person", "Rater")) {
    id <- as.character(data[[key]])
    if (anyNA(id) || any(!nzchar(trimws(id))) || !all(id %in% as.character(plan[[key]])))
      stop("Unknown or missing ", key, " in observed data.", call. = FALSE)
  }
  if (score_col %in% names(data)) {
    scores <- data[[score_col]]
    if (!is.numeric(scores) || !is.null(dim(scores)) || any(is.infinite(scores) | is.nan(scores)))
      stop("Scores must be finite numeric values or NA.", call. = FALSE)
    data <- data[!is.na(scores), , drop = FALSE]
  }
  data
}

audit_scoring_progress <- function(planned_design,
                                   observed_data,
                                   score_col = "Score",
                                   rater_panels = NULL,
                                   contrast_weights = NULL, person_anchors = NULL) {
  if (inherits(planned_design, "mfrmplanr_multi_panel") && is.null(rater_panels)) {
    rater_panels <- planned_design$rater_panels
    if (is.null(contrast_weights)) contrast_weights <- planned_design$contrasts_vs_ref
  }
  plan_df <- extract_planned_df(planned_design)
  if (inherits(planned_design, "mfrmplanr_designs")) {
    if (missing(person_anchors)) person_anchors <- planned_design$person_anchors
    if (missing(contrast_weights)) contrast_weights <- planned_design$rater_contrasts
  }
  person_anchors <- validate_person_anchors(person_anchors, unique(as.character(plan_df$Person)))
  if (inherits(planned_design, "mfrmplanr_designs") && missing(rater_panels))
    rater_panels <- planned_design$rater_panels
  if (length(person_anchors) && is.null(contrast_weights))
    contrast_weights <- benchmark_panel_contrasts(rater_panels, unique(as.character(plan_df$Rater)))
  obs_df <- observed_assignments(plan_df, observed_data, score_col)
  has_scores <- score_col %in% names(obs_df)
  # Pair-level progress is available even when the log omits rubric columns.
  keys <- setdiff(names(plan_df), score_col)
  coverage <- NULL
  if (all(keys %in% names(obs_df))) {
    observed <- unique(obs_df[keys])
    observed$.recorded <- rep.int(TRUE, nrow(observed))
    coverage <- merge(unique(plan_df[keys]), observed, by = keys, all.x = TRUE, sort = FALSE)
    coverage$.recorded <- !is.na(coverage$.recorded)
  }

  all_p <- unique(as.character(plan_df$Person))
  all_r <- unique(as.character(plan_df$Rater))
  P <- length(all_p)
  R <- length(all_r)

  build_inc <- function(df) {
    A <- matrix(0L, nrow = P, ncol = R, dimnames = list(all_p, all_r))
    if (!nrow(df)) return(A)
    pairs <- unique(df[c("Person", "Rater")])
    pi <- match(as.character(pairs$Person), all_p)
    ri <- match(as.character(pairs$Rater), all_r)
    ok <- !is.na(pi) & !is.na(ri)
    A[cbind(pi[ok], ri[ok])] <- 1L
    A
  }

  A_plan <- build_inc(plan_df)
  A_obs <- build_inc(obs_df)
  completed <- A_obs * A_plan
  additional <- A_obs - completed
  L_plan <- rater_reduced_laplacian(A_plan)
  L_obs <- rater_reduced_laplacian(A_obs)

  active_r <- which(colSums(A_obs) > 0L)
  active_p <- which(rowSums(A_obs) > 0L)
  comp_obs <- if (length(active_r) > 0L && length(active_p) > 0L) {
    bipartite_components_from_incidence(A_obs[active_p, active_r, drop = FALSE])$n_components
  } else 0L

  obj_plan <- laplacian_objective(L_plan, "A_optimal")
  obj_obs <- if (length(active_r) >= 2L) {
    laplacian_objective(L_obs[active_r, active_r, drop = FALSE], "A_optimal")
  } else {
    list(connected = length(active_r) == 1L, fiedler = NA_real_, trace_pinv = NA_real_)
  }

  components_after <- rep.int(comp_obs, R)
  unassigned <- integer(R)
  for (r_i in active_r) {
    remaining <- A_obs[active_p, setdiff(active_r, r_i), drop = FALSE]
    keep <- rowSums(remaining) > 0L
    unassigned[r_i] <- sum(!keep)
    components_after[r_i] <- if (any(keep))
      bipartite_components_from_incidence(remaining[keep, , drop = FALSE])$n_components else 0L
  }
  articulation <- all_r[components_after > comp_obs]
  counts <- function(df) tabulate(match(as.character(df$Rater), all_r), R)
  planned_cells <- counts(unique(plan_df[keys]))
  covered_cells <- if (is.null(coverage)) rep.int(NA_integer_, R) else
    counts(coverage[coverage$.recorded, , drop = FALSE])

  rater_tbl <- data.frame(
    Rater = all_r,
    Panel = if (!is.null(rater_panels)) unname(as.character(rater_panels[all_r])) else NA_character_,
    PlannedEssays = colSums(A_plan),
    CompletedEssays = colSums(completed),
    AdditionalEssays = colSums(additional),
    CompletionRate = ifelse(colSums(A_plan) > 0, colSums(completed) / colSums(A_plan), NA_real_),
    PlannedCells = planned_cells, CompletedCells = covered_cells, ObservedRows = counts(obs_df),
    ComponentsAfterRemoval = components_after, NewlyUnassigned = unassigned,
    ArticulationRisk = all_r %in% articulation,
    stringsAsFactors = FALSE
  )
  if (has_scores) {
    sc_num <- as.numeric(obs_df[[score_col]])
    r_chr <- as.character(obs_df$Rater)
    rater_tbl$MeanScore <- vapply(all_r, function(rn) {
      v <- sc_num[r_chr == rn]
      if (length(v)) mean(v) else NA_real_
    }, numeric(1))
    rater_tbl$ScoreSD <- vapply(all_r, function(rn) {
      v <- sc_num[r_chr == rn]
      if (length(v) > 1L) stats::sd(v) else NA_real_
    }, numeric(1))
  }

  contrast_tbl <- NULL
  if (!is.null(contrast_weights)) {
    cw_list <- if (is.list(contrast_weights)) contrast_weights else list(Contrast = contrast_weights)
    if (is.null(names(cw_list))) names(cw_list) <- paste0("Contrast", seq_along(cw_list))
    validate_rater_contrasts(cw_list, list(plan_df))
    dec_plan <- pseudoinverse_psd(rater_reduced_laplacian(A_plan, names(person_anchors)))
    dec_obs <- pseudoinverse_psd(rater_reduced_laplacian(A_obs, names(person_anchors)))
    contrast_tbl <- do.call(rbind, lapply(names(cw_list), function(nm) {
      w <- cw_list[[nm]]
      w_vec <- stats::setNames(numeric(R), all_r)
      w_vec[intersect(names(w), all_r)] <- w[intersect(names(w), all_r)]
      # Scale only the estimability test to make it invariant to the weight units.
      leak_plan <- if (ncol(dec_plan$null_basis) > 0L) max(abs(crossprod(w_vec / max(abs(w_vec)), dec_plan$null_basis))) else 0
      leak_obs <- if (ncol(dec_obs$null_basis) > 0L) max(abs(crossprod(w_vec / max(abs(w_vec)), dec_obs$null_basis))) else 0
      se_plan <- if (leak_plan < 1e-6) sqrt(max(0, as.double(crossprod(w_vec, dec_plan$pinv %*% w_vec)))) else NA_real_
      se_obs <- if (leak_obs < 1e-6 && all(names(w)[w != 0] %in% all_r[active_r])) {
        sqrt(max(0, as.double(crossprod(w_vec, dec_obs$pinv %*% w_vec))))
      } else NA_real_
      data.frame(
        Contrast = nm,
        IdentifiedNow = is.finite(se_obs),
        RelativeSE_Planned = se_plan,
        RelativeSE_Current = se_obs,
        InflationRatio = if (is.finite(se_plan) && se_plan > 0 && is.finite(se_obs)) se_obs / se_plan else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
  }

  overview <- data.frame(
    PlannedCells = sum(planned_cells), CompletedCells = sum(covered_cells), ObservedRows = nrow(obs_df),
    PlannedAssignments = sum(A_plan),
    CompletedAssignments = sum(completed),
    AdditionalAssignments = sum(additional),
    CompletionRate = sum(completed) / max(1L, sum(A_plan)),
    ActiveExaminees = length(active_p),
    ActiveRaters = length(active_r),
    ActiveComponents = comp_obs,
    ConnectedNow = comp_obs == 1L && length(active_r) == R,
    PlannedFiedler = obj_plan$fiedler,
    CurrentFiedler = obj_obs$fiedler,
    ArticulationRaters = length(articulation),
    stringsAsFactors = FALSE
  )

  if (length(person_anchors)) {
    overview$PlannedBenchmarkScripts <- sum(rowSums(A_plan)[names(person_anchors)] > 0)
    overview$ObservedBenchmarkScripts <- sum(rowSums(A_obs)[names(person_anchors)] > 0)
  }
  structure(
    list(
      overview = overview,
      raters = rater_tbl,
      contrasts = contrast_tbl,
      cells = coverage,
      articulation_raters = articulation
    ),
    class = "mfrmplanr_progress_audit"
  )
}

print.mfrmplanr_progress_audit <- function(x, digits = 3L, ...) {
  ov <- x$overview
  cat(sprintf(
    "Scoring Progress Audit: %d/%d assignments (%.1f%%) | Active raters: %d | Components: %d | Articulation raters: %d\n",
    ov$CompletedAssignments, ov$PlannedAssignments, 100 * ov$CompletionRate,
    ov$ActiveRaters, ov$ActiveComponents, ov$ArticulationRaters
  ))
  if (isTRUE(ov$AdditionalAssignments > 0))
    cat(sprintf("Additional assignments observed: %d\n", ov$AdditionalAssignments))
  if (!is.null(x$contrasts)) {
    disp <- x$contrasts
    nc <- vapply(disp, is.numeric, logical(1))
    disp[nc] <- lapply(disp[nc], round, digits = digits)
    print(disp, row.names = FALSE)
  }
  invisible(x)
}

suggest_bridge_assignments <- function(planned_design,
                                       observed_data = NULL,
                                       n_add = 4L,
                                       score_col = "Score",
                                       rater_capacity = NULL,
                                       criterion = c("A_optimal", "contrast_optimal", "fiedler"),
                                       contrast_weights = NULL, person_anchors = NULL) {
  criterion <- match.arg(criterion)
  if (!whole_number(n_add) || n_add < 1L) {
    stop("`n_add` must be a positive whole number.", call. = FALSE)
  }
  if (inherits(planned_design, "mfrmplanr_multi_panel") && is.null(contrast_weights) &&
      criterion == "contrast_optimal") {
    contrast_weights <- planned_design$contrasts_vs_ref
  }
  plan_df <- extract_planned_df(planned_design)
  if (inherits(planned_design, "mfrmplanr_designs")) {
    if (missing(person_anchors)) person_anchors <- planned_design$person_anchors
    if (missing(contrast_weights)) contrast_weights <- planned_design$rater_contrasts
  }
  person_anchors <- validate_person_anchors(person_anchors, unique(as.character(plan_df$Person)))
  base_df <- if (is.null(observed_data)) plan_df else observed_assignments(plan_df, observed_data, score_col)
  if (!all(names(plan_df) %in% names(base_df)))
    stop("Provide all planned facets to augment the observed roster.", call. = FALSE)

  all_p <- unique(as.character(plan_df$Person))
  all_r <- unique(as.character(plan_df$Rater))
  P <- length(all_p)
  R <- length(all_r)
  A <- matrix(0L, nrow = P, ncol = R, dimnames = list(all_p, all_r))
  if (nrow(base_df) > 0L) {
    pairs <- unique(base_df[c("Person", "Rater")])
    pi <- match(as.character(pairs$Person), all_p)
    ri <- match(as.character(pairs$Rater), all_r)
    ok <- !is.na(pi) & !is.na(ri)
    A[cbind(pi[ok], ri[ok])] <- 1L
  }

  cap <- assignment_capacity(rater_capacity, all_r, P, minimum = 0L)
  if (any(colSums(A) > cap)) stop("Existing assignments exceed rater capacity.", call. = FALSE)

  C_mat <- NULL
  if (criterion == "contrast_optimal") {
    if (is.null(contrast_weights) && inherits(planned_design, "mfrmplanr_designs"))
      contrast_weights <- benchmark_panel_contrasts(planned_design$rater_panels, all_r)
    if (is.null(contrast_weights)) {
      stop("Supply `contrast_weights` when `criterion = 'contrast_optimal'`.", call. = FALSE)
    }
    cw_list <- if (is.list(contrast_weights)) contrast_weights else list(target = contrast_weights)
    if (is.null(names(cw_list))) names(cw_list) <- paste0("Contrast", seq_along(cw_list))
    validate_rater_contrasts(cw_list, list(plan_df))
    C_mat <- matrix(0, nrow = R, ncol = length(cw_list), dimnames = list(all_r, NULL))
    for (j in seq_along(cw_list)) {
      w <- cw_list[[j]]
      C_mat[intersect(names(w), all_r), j] <- w[intersect(names(w), all_r)]
    }
  }

  fixed_ids <- names(person_anchors)
  grounded <- length(fixed_ids) > 0L && criterion != "fiedler"
  objective <- function(L) {
    if (grounded) return(benchmark_bridge_objective(L, C_mat))
    out <- laplacian_objective(L, criterion, C_mat)
    out$unresolved <- 0
    out
  }
  base_state <- function(A) {
    raw <- laplacian_objective(rater_reduced_laplacian(A), "A_optimal")
    out <- list(connected = raw$connected, fiedler = raw$fiedler, mean_rater_var = raw$trace_pinv)
    if (length(fixed_ids)) {
      obj <- benchmark_bridge_objective(rater_reduced_laplacian(A, fixed_ids), C_mat)
      out$benchmark_variance <- if (obj$unresolved < 1e-12) obj$loss else NA_real_
    }
    out
  }
  cur <- base_state(A)
  init_state <- cur
  added_rows <- list()

  for (step in seq_len(as.integer(n_add))) {
    elig_r <- which(colSums(A) < cap)
    if (!length(elig_r)) break
    # Candidate examinees: prefer examinees already scored by >= 1 rater so adding 1 rater immediately creates a bridge!
    scored_p <- which((rowSums(A) >= 1L | all_p %in% fixed_ids) & rowSums(A) < R)
    cand_p <- if (length(scored_p) > 0L) scored_p else seq_len(P)
    # Representative subset of examinees per unique rater-incidence pattern avoids redundant evaluations!
    pat_keys <- apply(A[cand_p, , drop = FALSE], 1L, paste, collapse = "")
    if (grounded) pat_keys <- paste(pat_keys, all_p[cand_p] %in% fixed_ids)
    rep_p <- cand_p[!duplicated(pat_keys)]

    best_unresolved <- Inf
    best_loss <- Inf
    best_pair <- NULL
    L_cur <- rater_reduced_laplacian(A, if (grounded) fixed_ids)

    for (p_i in rep_p) {
      free_r <- elig_r[A[p_i, elig_r] == 0L]
      if (!length(free_r)) next
      old_r <- which(A[p_i, ] == 1L)
      m_old <- length(old_r)
      for (r_j in free_r) {
        L_try <- L_cur
        L_try[r_j, r_j] <- L_try[r_j, r_j] + 1
        if (!(grounded && all_p[p_i] %in% fixed_ids)) {
          if (m_old > 0L) L_try[old_r, old_r] <- L_try[old_r, old_r] + 1 / m_old
          new_r <- c(old_r, r_j)
          L_try[new_r, new_r] <- L_try[new_r, new_r] - 1 / length(new_r)
        }
        ev <- objective(L_try)
        if (ev$unresolved < best_unresolved - 1e-12 ||
            (abs(ev$unresolved - best_unresolved) < 1e-12 && ev$loss < best_loss - 1e-12)) {
          best_unresolved <- ev$unresolved
          best_loss <- ev$loss
          best_pair <- c(p_i, r_j)
        }
      }
    }
    if (is.null(best_pair)) break
    A[best_pair[1L], best_pair[2L]] <- 1L
    cur <- base_state(A)
    added_rows[[length(added_rows) + 1L]] <- data.frame(
      Step = step,
      Person = all_p[best_pair[1L]],
      Rater = all_r[best_pair[2L]],
      ConnectedAfter = cur$connected,
      FiedlerAfter = cur$fiedler,
      MeanRaterVarAfter = cur$mean_rater_var,
      stringsAsFactors = FALSE
    )
    if (length(fixed_ids)) added_rows[[step]]$BenchmarkVarianceAfter <- cur$benchmark_variance
  }

  rec_df <- if (length(added_rows)) do.call(rbind, added_rows) else data.frame(
    Step = integer(), Person = character(), Rater = character(),
    ConnectedAfter = logical(), FiedlerAfter = numeric(), MeanRaterVarAfter = numeric(),
    stringsAsFactors = FALSE
  )
  if (length(fixed_ids)) {
    rec_df$BenchmarkScript <- rec_df$Person %in% fixed_ids
    if (!nrow(rec_df)) rec_df$BenchmarkVarianceAfter <- numeric()
  }
  ctx_facets <- setdiff(names(plan_df), c("Person", "Rater"))
  augmented_df <- if (nrow(rec_df) > 0L) {
    ctx_lvls <- lapply(stats::setNames(ctx_facets, ctx_facets), function(f) unique(plan_df[[f]]))
    rem_f <- setdiff(ctx_facets, "Criterion")
    add_expanded <- expand_pairs_with_context(
      rec_df$Person, rec_df$Rater,
      criteria = ctx_lvls$Criterion,
      extra_facets = if (length(rem_f)) ctx_lvls[rem_f] else NULL
    )
    rbind(base_df[, names(plan_df), drop = FALSE], add_expanded[, names(plan_df), drop = FALSE])
  } else {
    base_df[, names(plan_df), drop = FALSE]
  }
  rownames(augmented_df) <- NULL

  list(
    recommendations = rec_df,
    augmented_design = augmented_df,
    before = init_state, after = cur
  )
}

bn_generating_model <- function(facet = "Criterion",
                                edges = NULL,
                                residual_sd = NULL,
                                halo_sd = 0,
                                workload_drift = 0,
                                fatigue_noise_sd = 0,
                                workload_reference = 10,
                                task_sd = 0,
                                task_facet = "Task") {
  if (!is.null(facet) && (!is.character(facet) || length(facet) != 1L || !nzchar(trimws(facet)))) {
    stop("`facet` must be NULL or a single nonblank facet column name.", call. = FALSE)
  }
  if (!is.null(facet)) facet <- trimws(facet)
  if (!is.character(task_facet) || length(task_facet) != 1L || is.na(task_facet) || !nzchar(trimws(task_facet))) {
    stop("`task_facet` must be a single nonblank facet column name.", call. = FALSE)
  }
  task_facet <- trimws(task_facet)
  for (nm in c("halo_sd", "fatigue_noise_sd", "task_sd")) {
    val <- get(nm, inherits = FALSE)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < 0) {
      stop("`", nm, "` must be a nonnegative finite scalar.", call. = FALSE)
    }
  }
  if (!is.numeric(workload_drift) || length(workload_drift) != 1L || !is.finite(workload_drift)) {
    stop("`workload_drift` must be a finite scalar.", call. = FALSE)
  }
  if (!is.numeric(workload_reference) || length(workload_reference) != 1L ||
      !is.finite(workload_reference) || workload_reference <= 0) {
    stop("`workload_reference` must be a positive finite scalar.", call. = FALSE)
  }

  norm_edges <- NULL
  topo_nodes <- "Ability"
  res_sd <- numeric(0)

  if (!is.null(edges)) {
    if (is.null(facet)) {
      stop("Specify `facet` (for example, 'Criterion') when supplying subskill `edges`.", call. = FALSE)
    }
    if (!is.data.frame(edges) || !nrow(edges) || !all(c("from", "to", "weight") %in% names(edges))) {
      stop("`edges` must be a nonempty data frame with `from`, `to`, and `weight` columns.", call. = FALSE)
    }
    from_v <- trimws(as.character(edges$from))
    to_v <- trimws(as.character(edges$to))
    w_v <- as.numeric(edges$weight)
    if (anyNA(from_v) || anyNA(to_v) || any(!nzchar(from_v)) || any(!nzchar(to_v)) ||
        any(!is.finite(w_v))) {
      stop("`edges` must have nonblank `from`/`to` node names and finite `weight` values.", call. = FALSE)
    }
    if (any(to_v == "Ability")) {
      stop("'Ability' must be a root node and cannot have incoming edges.", call. = FALSE)
    }
    if (any(from_v == to_v)) {
      stop("Self-loops are not allowed in a Bayesian network DAG.", call. = FALSE)
    }
    pair_key <- paste(from_v, to_v, sep = "\r")
    if (anyDuplicated(pair_key)) {
      stop("Duplicate directed edges are not allowed in `edges`.", call. = FALSE)
    }
    norm_edges <- data.frame(from = from_v, to = to_v, weight = w_v, stringsAsFactors = FALSE)
    all_nodes <- unique(c("Ability", from_v, to_v))
    topo_nodes <- topological_order_dag(all_nodes, norm_edges)
    sub_nodes <- setdiff(topo_nodes, "Ability")

    if (is.null(residual_sd)) {
      res_sd <- stats::setNames(rep(0.25, length(sub_nodes)), sub_nodes)
    } else if (length(residual_sd) == 1L && is.null(names(residual_sd))) {
      if (!is.numeric(residual_sd) || !is.finite(residual_sd) || residual_sd < 0) {
        stop("`residual_sd` must contain nonnegative finite numbers.", call. = FALSE)
      }
      res_sd <- stats::setNames(rep(as.numeric(residual_sd), length(sub_nodes)), sub_nodes)
    } else {
      if (!is.numeric(residual_sd) || any(!is.finite(residual_sd)) || any(residual_sd < 0) ||
          is.null(names(residual_sd)) || !all(sub_nodes %in% names(residual_sd))) {
        stop("Named `residual_sd` must supply a nonnegative finite SD for every subskill node (",
             paste(sub_nodes, collapse = ", "), ").", call. = FALSE)
      }
      res_sd <- residual_sd[sub_nodes]
    }
  } else if (!is.null(residual_sd)) {
    if (!is.numeric(residual_sd) || any(!is.finite(residual_sd)) || any(residual_sd < 0) ||
        is.null(names(residual_sd)) || anyDuplicated(names(residual_sd))) {
      stop("Without `edges`, `residual_sd` must be NULL or a named nonnegative vector of subskill nodes.",
           call. = FALSE)
    }
    sub_nodes <- names(residual_sd)
    norm_edges <- data.frame(
      from = rep("Ability", length(sub_nodes)),
      to = sub_nodes,
      weight = rep(1.0, length(sub_nodes)),
      stringsAsFactors = FALSE
    )
    topo_nodes <- c("Ability", sub_nodes)
    res_sd <- residual_sd
  }

  spec <- list(
    facet = facet,
    edges = norm_edges,
    nodes = topo_nodes,
    residual_sd = res_sd,
    halo_sd = halo_sd,
    task_sd = task_sd,
    task_facet = task_facet,
    workload_drift = workload_drift,
    fatigue_noise_sd = fatigue_noise_sd,
    workload_reference = workload_reference
  )
  structure(list(spec = spec), class = "mfrmplanr_bn_generator")
}

topological_order_dag <- function(nodes, edges) {
  if (is.null(edges) || !nrow(edges)) return(nodes)
  in_deg <- stats::setNames(integer(length(nodes)), nodes)
  for (i in seq_len(nrow(edges))) {
    in_deg[edges$to[i]] <- in_deg[edges$to[i]] + 1L
  }
  queue <- names(in_deg)[in_deg == 0L]
  ordered <- character(0)
  while (length(queue) > 0L) {
    u <- queue[1L]
    queue <- queue[-1L]
    ordered <- c(ordered, u)
    children <- edges$to[edges$from == u]
    for (v in children) {
      in_deg[v] <- in_deg[v] - 1L
      if (in_deg[v] == 0L) queue <- c(queue, v)
    }
  }
  if (length(ordered) != length(nodes)) {
    stop("`edges` contains a directed cycle; Bayesian networks must be acyclic (DAG).", call. = FALSE)
  }
  ordered
}

validate_bn_against_facets <- function(bn_model, context_facets, combined) {
  sp <- bn_model$spec
  if (isTRUE((sp$task_sd %||% 0) > 0) && !(sp$task_facet %in% context_facets)) {
    stop("Bayesian network `task_facet = '", sp$task_facet, "'` is not among the design context facets (",
         paste(context_facets, collapse = ", "), ").", call. = FALSE)
  }
  if (!is.null(sp$edges) && nrow(sp$edges) > 0L) {
    if (is.null(sp$facet) || !sp$facet %in% context_facets) {
      stop("Bayesian network `facet = '", sp$facet, "'` is not among the design context facets (",
           paste(context_facets, collapse = ", "), ").", call. = FALSE)
    }
    design_lvls <- unique(combined[[sp$facet]])
    sub_nodes <- setdiff(sp$nodes, "Ability")
    missing_lvls <- setdiff(design_lvls, sub_nodes)
    if (length(missing_lvls)) {
      stop("Bayesian network `edges` is missing nodes for ", sp$facet, " level(s): ",
           paste(missing_lvls, collapse = ", "), ".", call. = FALSE)
    }
  }
  invisible(TRUE)
}

draw_bn_generating_offsets <- function(bn_model, cells, people, raters, base_ability) {
  sp <- bn_model$spec
  n_p <- length(people)
  n_cells <- nrow(cells)
  p_idx <- match(cells$Person, people)
  ab_mean <- mean(base_ability)
  ab_centered <- base_ability - ab_mean

  cell_offset <- numeric(n_cells)
  node_matrix <- matrix(ab_centered, nrow = n_p, ncol = 1L, dimnames = list(people, "Ability"))

  # 1. Subskill linear Gaussian DAG propagation
  if (!is.null(sp$edges) && nrow(sp$edges) > 0L) {
    all_nodes <- sp$nodes
    node_matrix <- matrix(0, nrow = n_p, ncol = length(all_nodes),
                          dimnames = list(people, all_nodes))
    node_matrix[, "Ability"] <- ab_centered
    for (nd in setdiff(all_nodes, "Ability")) {
      inc <- sp$edges[sp$edges$to == nd, , drop = FALSE]
      mu_nd <- numeric(n_p)
      for (k in seq_len(nrow(inc))) {
        mu_nd <- mu_nd + inc$weight[k] * node_matrix[, inc$from[k]]
      }
      sd_nd <- sp$residual_sd[[nd]]
      eps_nd <- if (sd_nd > 0) stats::rnorm(n_p, 0, sd_nd) else numeric(n_p)
      node_matrix[, nd] <- mu_nd + eps_nd
    }
    lvl_vec <- cells[[sp$facet]]
    sub_val <- node_matrix[cbind(p_idx, match(lvl_vec, colnames(node_matrix)))]
    cell_offset <- cell_offset + (sub_val - ab_centered[p_idx])
  }

  # 2. Optional Task/Essay person-block effect and Rater Halo impression node
  has_task_re <- isTRUE((sp$task_sd %||% 0) > 0) && (sp$task_facet %in% names(cells))
  if (has_task_re) {
    tf <- sp$task_facet
    pt_pairs <- unique(cells[c("Person", tf)])
    pt_pairs <- pt_pairs[order(pt_pairs$Person, pt_pairs[[tf]], method = "radix"), , drop = FALSE]
    task_draws <- stats::rnorm(nrow(pt_pairs), 0, sp$task_sd)
    pt_key <- paste(cells$Person, cells[[tf]], sep = "\r")
    pt_ref <- paste(pt_pairs$Person, pt_pairs[[tf]], sep = "\r")
    cell_offset <- cell_offset + task_draws[match(pt_key, pt_ref)]
  }
  if (sp$halo_sd > 0) {
    if (has_task_re) {
      tf <- sp$task_facet
      ptr_pairs <- unique(cells[c("Person", tf, "Rater")])
      ptr_pairs <- ptr_pairs[order(ptr_pairs$Person, ptr_pairs[[tf]], ptr_pairs$Rater, method = "radix"), , drop = FALSE]
      halo_draws <- stats::rnorm(nrow(ptr_pairs), 0, sp$halo_sd)
      ptr_key <- paste(cells$Person, cells[[tf]], cells$Rater, sep = "\r")
      ptr_ref <- paste(ptr_pairs$Person, ptr_pairs[[tf]], ptr_pairs$Rater, sep = "\r")
      cell_offset <- cell_offset + halo_draws[match(ptr_key, ptr_ref)]
    } else {
      pr_pairs <- unique(cells[c("Person", "Rater")])
      pr_pairs <- pr_pairs[order(pr_pairs$Person, pr_pairs$Rater, method = "radix"), , drop = FALSE]
      halo_draws <- stats::rnorm(nrow(pr_pairs), 0, sp$halo_sd)
      pr_key <- paste(cells$Person, cells$Rater, sep = "\r")
      ref_key <- paste(pr_pairs$Person, pr_pairs$Rater, sep = "\r")
      cell_offset <- cell_offset + halo_draws[match(pr_key, ref_key)]
    }
  }

  # 3. Workload-dependent severity drift & fatigue noise
  if (abs(sp$workload_drift) > 0 || sp$fatigue_noise_sd > 0) {
    pr_pairs <- unique(cells[c("Person", "Rater")])
    pr_pairs <- pr_pairs[order(pr_pairs$Rater, pr_pairs$Person, method = "radix"), , drop = FALSE]
    by_r <- split(seq_len(nrow(pr_pairs)), pr_pairs$Rater)
    q_load <- numeric(nrow(pr_pairs))
    for (ix in by_r) {
      # Cumulative workload relative to workload_reference
      q_load[ix] <- (seq_along(ix) - 1) / sp$workload_reference
    }
    pr_key <- paste(cells$Person, cells$Rater, sep = "\r")
    ref_key <- paste(pr_pairs$Person, pr_pairs$Rater, sep = "\r")
    cell_q <- q_load[match(pr_key, ref_key)]
    if (abs(sp$workload_drift) > 0) {
      cell_offset <- cell_offset - sp$workload_drift * cell_q
    }
    if (sp$fatigue_noise_sd > 0) {
      cell_offset <- cell_offset + stats::rnorm(n_cells, 0, sp$fatigue_noise_sd * cell_q)
    }
  }

  list(cell_offset = cell_offset, latent_nodes = node_matrix)
}

implied_bn_correlation <- function(bn_model, ability_sd = 1) {
  if (!inherits(bn_model, "mfrmplanr_bn_generator")) {
    stop("`bn_model` must come from bn_generating_model().", call. = FALSE)
  }
  if (!is.numeric(ability_sd) || length(ability_sd) != 1L || !is.finite(ability_sd) || ability_sd <= 0) {
    stop("`ability_sd` must be a positive finite number.", call. = FALSE)
  }
  sp <- bn_model$spec
  nodes <- sp$nodes
  m <- length(nodes)
  B <- matrix(0, nrow = m, ncol = m, dimnames = list(nodes, nodes))
  if (!is.null(sp$edges) && nrow(sp$edges) > 0L) {
    for (i in seq_len(nrow(sp$edges))) {
      B[sp$edges$to[i], sp$edges$from[i]] <- sp$edges$weight[i]
    }
  }
  diag_var <- c(Ability = ability_sd^2, sp$residual_sd^2)[nodes]
  inv_I_minus_B <- solve(diag(m) - B)
  cov_person <- inv_I_minus_B %*% diag(diag_var, nrow = m) %*% t(inv_I_minus_B)
  dimnames(cov_person) <- list(nodes, nodes)
  cor_person <- stats::cov2cor(cov_person)

  cov_same_rater <- cov_person
  if (m > 1L && sp$halo_sd > 0) {
    sub_idx <- setdiff(nodes, "Ability")
    cov_same_rater[sub_idx, sub_idx] <- cov_same_rater[sub_idx, sub_idx] + sp$halo_sd^2
  }
  list(
    covariance = cov_person,
    correlation = cor_person,
    same_rater_covariance = cov_same_rater,
    same_rater_correlation = stats::cov2cor(cov_same_rater)
  )
}

summary.mfrmplanr_bn_generator <- function(object, ability_sd = 1, ...) {
  imp <- implied_bn_correlation(object, ability_sd = ability_sd)
  list(
    spec = object$spec,
    covariance = imp$covariance,
    correlation = imp$correlation,
    same_rater_correlation = imp$same_rater_correlation
  )
}

print.mfrmplanr_bn_generator <- function(x, ...) {
  sp <- x$spec
  cat("MFRM Bayesian Network Generating Model\n")
  cat("  Subskill facet :", if (is.null(sp$facet)) "none" else sp$facet, "\n")
  cat("  Latent nodes   :", paste(sp$nodes, collapse = " -> "), "\n")
  cat("  Directed edges :", if (is.null(sp$edges)) 0L else nrow(sp$edges), "\n")
  cat(sprintf("  Halo SD        : %.3f | Workload drift: %.3f | Fatigue noise SD: %.3f\n",
              sp$halo_sd, sp$workload_drift, sp$fatigue_noise_sd))
  if (!is.null(sp$edges) && nrow(sp$edges) > 0L) {
    print(sp$edges, row.names = FALSE)
  }
  invisible(x)
}

as_bnlearn <- function(x) {
  if (!requireNamespace("bnlearn", quietly = TRUE)) {
    stop("Install the optional 'bnlearn' package to convert BN objects.", call. = FALSE)
  }
  if (inherits(x, "mfrmplanr_bn_generator")) {
    nodes <- x$spec$nodes
    edges <- x$spec$edges
    if (sp_halo <- x$spec$halo_sd > 0) {
      nodes <- c(nodes, "RaterHalo")
      sub <- setdiff(x$spec$nodes, "Ability")
      if (length(sub)) {
        edges <- rbind(edges, data.frame(from = "RaterHalo", to = sub, weight = 1, stringsAsFactors = FALSE))
      }
    }
    net <- bnlearn::empty.graph(nodes)
    if (!is.null(edges) && nrow(edges)) {
      bnlearn::arcs(net) <- as.matrix(edges[, c("from", "to")])
    }
    return(net)
  }
  if (inherits(x, "mfrmplanr_bn_risk")) {
    nodes <- names(x$nodes)
    net <- bnlearn::empty.graph(nodes)
    if (nrow(x$edges)) {
      bnlearn::arcs(net) <- as.matrix(x$edges[, c("from", "to")])
    }
    return(net)
  }
  stop("`x` must be an 'mfrmplanr_bn_generator' or 'mfrmplanr_bn_risk' object.", call. = FALSE)
}

bn_operational_risk <- function(dropout_rates = c(low = 0.02, moderate = 0.08, high = 0.22),
                                cell_loss_rates = c(low = 0.01, moderate = 0.05, high = 0.15),
                                workload_limit = 20,
                                custom_cpts = NULL) {
  check_rate3 <- function(v, nm) {
    req <- c("low", "moderate", "high")
    if (!is.numeric(v) || length(v) != 3L || any(!is.finite(v)) || any(v < 0 | v > 1)) {
      stop("`", nm, "` must be three probabilities in [0, 1] for low, moderate, and high workload.", call. = FALSE)
    }
    if (is.null(names(v))) names(v) <- req
    if (!setequal(names(v), req)) stop("`", nm, "` names must be low, moderate, and high.", call. = FALSE)
    v[req]
  }
  dropout_rates <- check_rate3(dropout_rates, "dropout_rates")
  cell_loss_rates <- check_rate3(cell_loss_rates, "cell_loss_rates")
  if (!is.numeric(workload_limit) || length(workload_limit) != 1L || !is.finite(workload_limit) || workload_limit <= 0) {
    stop("`workload_limit` must be a positive finite number.", call. = FALSE)
  }

  states <- list(
    WorkloadPressure     = c("low", "moderate", "high"),
    LinkTopology         = c("disconnected", "fragile", "robust"),
    SampleSupport        = c("sparse", "adequate", "abundant"),
    RaterDropout         = c("none", "present"),
    ConcentratedCellLoss = c("low", "elevated"),
    RealizedConnected    = c("connected", "disconnected"),
    FullStepSupport      = c("supported", "missing_category"),
    CalibrationReady     = c("ready", "not_ready"),
    TargetPrecisionMet   = c("met", "shortfall")
  )

  parents <- list(
    WorkloadPressure     = character(0),
    LinkTopology         = character(0),
    SampleSupport        = character(0),
    RaterDropout         = "WorkloadPressure",
    ConcentratedCellLoss = "WorkloadPressure",
    RealizedConnected    = c("LinkTopology", "RaterDropout", "ConcentratedCellLoss"),
    FullStepSupport      = c("SampleSupport", "ConcentratedCellLoss"),
    CalibrationReady     = c("RealizedConnected", "FullStepSupport"),
    TargetPrecisionMet   = c("CalibrationReady", "SampleSupport", "LinkTopology")
  )

  make_cpt <- function(node, probs_fn) {
    pa <- parents[[node]]
    st <- states[[node]]
    if (!length(pa)) {
      arr <- array(probs_fn(list()), dim = length(st), dimnames = stats::setNames(list(st), node))
      return(arr)
    }
    pa_states <- states[pa]
    dims <- c(length(st), vapply(pa_states, length, integer(1)))
    dnms <- c(stats::setNames(list(st), node), pa_states)
    pa_grid <- do.call(expand.grid, c(pa_states, list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
    mat <- matrix(0, nrow = length(st), ncol = nrow(pa_grid))
    for (g in seq_len(nrow(pa_grid))) {
      p_vec <- probs_fn(as.list(pa_grid[g, , drop = FALSE]))
      if (length(p_vec) != length(st) || any(!is.finite(p_vec)) || any(p_vec < 0) || abs(sum(p_vec) - 1) > 1e-8) {
        stop("Invalid CPT probabilities for node '", node, "'.", call. = FALSE)
      }
      mat[, g] <- p_vec / sum(p_vec)
    }
    array(as.vector(mat), dim = dims, dimnames = dnms)
  }

  cpts <- list(
    WorkloadPressure = make_cpt("WorkloadPressure", function(pa) c(0.45, 0.35, 0.20)),
    LinkTopology = make_cpt("LinkTopology", function(pa) c(0.10, 0.35, 0.55)),
    SampleSupport = make_cpt("SampleSupport", function(pa) c(0.25, 0.45, 0.30)),
    RaterDropout = make_cpt("RaterDropout", function(pa) {
      p_drop <- unname(dropout_rates[pa$WorkloadPressure])
      c(1 - p_drop, p_drop)
    }),
    ConcentratedCellLoss = make_cpt("ConcentratedCellLoss", function(pa) {
      p_loss <- min(0.95, unname(cell_loss_rates[pa$WorkloadPressure]) * 2.5)
      c(1 - p_loss, p_loss)
    }),
    RealizedConnected = make_cpt("RealizedConnected", function(pa) {
      if (pa$LinkTopology == "disconnected") return(c(0.00, 1.00))
      if (pa$LinkTopology == "fragile") {
        p_disc <- 0.02 + (if (pa$RaterDropout == "present") 0.52 else 0) +
          (if (pa$ConcentratedCellLoss == "elevated") 0.24 else 0)
        p_disc <- min(0.98, p_disc)
        return(c(1 - p_disc, p_disc))
      }
      # robust
      p_disc <- 0.002 + (if (pa$RaterDropout == "present") 0.06 else 0) +
        (if (pa$ConcentratedCellLoss == "elevated") 0.03 else 0)
      c(1 - p_disc, p_disc)
    }),
    FullStepSupport = make_cpt("FullStepSupport", function(pa) {
      base_miss <- switch(pa$SampleSupport, sparse = 0.32, adequate = 0.07, abundant = 0.01)
      if (pa$ConcentratedCellLoss == "elevated") base_miss <- min(0.95, base_miss + 0.14)
      c(1 - base_miss, base_miss)
    }),
    CalibrationReady = make_cpt("CalibrationReady", function(pa) {
      if (pa$RealizedConnected == "disconnected") return(c(0.00, 1.00))
      if (pa$FullStepSupport == "missing_category") return(c(0.02, 0.98))
      c(0.985, 0.015)
    }),
    TargetPrecisionMet = make_cpt("TargetPrecisionMet", function(pa) {
      if (pa$CalibrationReady == "not_ready") return(c(0.00, 1.00))
      p_met <- switch(pa$SampleSupport, sparse = 0.28, adequate = 0.78, abundant = 0.95)
      if (pa$LinkTopology == "fragile") p_met <- max(0.05, p_met - 0.22)
      if (pa$LinkTopology == "disconnected") p_met <- 0.00
      c(p_met, 1 - p_met)
    })
  )

  if (!is.null(custom_cpts)) {
    if (!is.list(custom_cpts) || is.null(names(custom_cpts)) || anyDuplicated(names(custom_cpts)) || any(!names(custom_cpts) %in% names(cpts))) {
      stop("`custom_cpts` must be a named list matching known risk BN nodes.", call. = FALSE)
    }
    for (nm in names(custom_cpts)) {
      cand <- custom_cpts[[nm]]
      if (!is.array(cand) || !identical(unname(dim(cand)), unname(dim(cpts[[nm]])))) {
        stop("Custom CPT for '", nm, "' must have dimensions ",
             paste(dim(cpts[[nm]]), collapse = " x "), ".", call. = FALSE)
      }
      expected <- dimnames(cpts[[nm]])
      if (!is.numeric(cand) || any(!is.finite(cand)) || any(cand < 0 | cand > 1) ||
          any(abs(colSums(matrix(cand, nrow = dim(cand)[1L])) - 1) > 1e-8)) {
        stop("Invalid probabilities in custom CPT for '", nm, "'.", call. = FALSE)
      }
      labels <- dimnames(cand)
      if (!is.null(labels) && (!identical(unname(labels), unname(expected)) ||
          (!is.null(names(labels)) && !identical(names(labels), names(expected))))) {
        stop("Incorrect state labels or dimension order in custom CPT for '", nm, "'.", call. = FALSE)
      }
      dimnames(cand) <- expected
      cpts[[nm]] <- cand
    }
  }

  edge_rows <- do.call(rbind, lapply(names(parents), function(nd) {
    pa <- parents[[nd]]
    if (!length(pa)) return(NULL)
    data.frame(from = pa, to = rep(nd, length(pa)), stringsAsFactors = FALSE)
  }))

  nodes_meta <- lapply(names(states), function(nd) {
    list(name = nd, states = states[[nd]], parents = parents[[nd]])
  })
  names(nodes_meta) <- names(states)

  structure(
    list(
      nodes = nodes_meta,
      edges = edge_rows,
      cpts = cpts,
      params = list(
        dropout_rates = dropout_rates,
        cell_loss_rates = cell_loss_rates,
        panel_dropout_cpt = "RaterDropout" %in% names(custom_cpts),
        workload_limit = workload_limit
      ),
      fitted = FALSE,
      empirical_counts = NULL
    ),
    class = "mfrmplanr_bn_risk"
  )
}

exact_bn_inference <- function(bn_risk, evidence = list(), root_priors = list()) {
  if (!inherits(bn_risk, "mfrmplanr_bn_risk")) {
    stop("`bn_risk` must come from bn_operational_risk().", call. = FALSE)
  }
  node_names <- names(bn_risk$nodes)
  states_list <- lapply(bn_risk$nodes, `[[`, "states")

  cpts_use <- bn_risk$cpts
  if (length(root_priors)) {
    for (nm in names(root_priors)) {
      if (!nm %in% node_names || length(bn_risk$nodes[[nm]]$parents) > 0L) {
        stop("`root_priors` can only override root nodes (", nm, ").", call. = FALSE)
      }
      p <- root_priors[[nm]]
      st <- states_list[[nm]]
      if (!is.numeric(p) || length(p) != length(st) || any(!is.finite(p)) || any(p < 0) || sum(p) <= 0) {
        stop("Invalid root prior for '", nm, "'.", call. = FALSE)
      }
      p <- p / sum(p)
      cpts_use[[nm]] <- array(p, dim = length(st), dimnames = stats::setNames(list(st), nm))
    }
  }

  if (length(evidence)) {
    if (is.null(names(evidence)) || any(!names(evidence) %in% node_names)) {
      stop("`evidence` must be a named list of node states in `bn_risk`.", call. = FALSE)
    }
    for (nm in names(evidence)) {
      val <- as.character(evidence[[nm]])
      if (length(val) != 1L || !val %in% states_list[[nm]]) {
        stop("Invalid state '", val, "' for node '", nm, "'. Allowed: ",
             paste(states_list[[nm]], collapse = ", "), ".", call. = FALSE)
      }
    }
  }

  # Exact joint table across the 9 discrete nodes (1,728 configurations)
  joint_grid <- do.call(expand.grid, c(states_list, list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
  joint_prob <- rep(1, nrow(joint_grid))

  for (nd in node_names) {
    cpt <- cpts_use[[nd]]
    pa <- bn_risk$nodes[[nd]]$parents
    vars <- c(nd, pa)
    idx_mat <- do.call(cbind, lapply(vars, function(v) match(joint_grid[[v]], states_list[[v]])))
    joint_prob <- joint_prob * cpt[idx_mat]
  }

  if (length(evidence)) {
    keep <- rep(TRUE, nrow(joint_grid))
    for (nm in names(evidence)) {
      keep <- keep & (joint_grid[[nm]] == as.character(evidence[[nm]]))
    }
    joint_prob[!keep] <- 0
  }

  evidence_prob <- sum(joint_prob)
  if (evidence_prob <= 0) {
    stop("The supplied `evidence` has zero probability under the Bayesian network.", call. = FALSE)
  }
  post_joint <- joint_prob / evidence_prob

  marginals <- lapply(stats::setNames(node_names, node_names), function(nd) {
    st <- states_list[[nd]]
    vals <- vapply(st, function(s) sum(post_joint[joint_grid[[nd]] == s]), numeric(1))
    stats::setNames(vals, st)
  })

  # Mutual information I(Node; TargetPrecisionMet) under current distribution
  target_nd <- "TargetPrecisionMet"
  p_y <- marginals[[target_nd]]
  mi <- vapply(node_names, function(nd) {
    if (nd == target_nd) return(NA_real_)
    p_x <- marginals[[nd]]
    st_x <- states_list[[nd]]
    st_y <- states_list[[target_nd]]
    acc <- 0
    for (sx in st_x) {
      for (sy in st_y) {
        pxy <- sum(post_joint[joint_grid[[nd]] == sx & joint_grid[[target_nd]] == sy])
        if (pxy > 1e-15 && p_x[sx] > 1e-15 && p_y[sy] > 1e-15) {
          acc <- acc + pxy * log(pxy / (p_x[sx] * p_y[sy]))
        }
      }
    }
    max(0, acc)
  }, numeric(1))

  list(
    marginals = marginals,
    evidence = evidence,
    evidence_probability = evidence_prob,
    mutual_information = mi
  )
}

design_to_root_priors <- function(overview_row, workload_limit = 20, target_cells_per_rater = 24) {
  states <- c("low", "moderate", "high")
  load <- workload_state(overview_row$MaxEssaysPerRater, workload_limit)
  p_work <- stats::setNames(as.numeric(states == load), states)

  # 2. LinkTopology from Components, FiedlerValue, and MinRatersPerEssay
  if (overview_row$Components > 1L) {
    p_link <- c(disconnected = 1.0, fragile = 0.0, robust = 0.0)
  } else {
    fv <- if ("FiedlerValue" %in% names(overview_row) && is.finite(overview_row$FiedlerValue)) {
      overview_row$FiedlerValue
    } else if (overview_row$MinRatersPerEssay >= 2L) 0.35 else 0.08
    if (fv < 0.15 || overview_row$SharedEssays <= max(1L, floor(overview_row$Raters / 2))) {
      p_link <- c(disconnected = 0.0, fragile = 0.82, robust = 0.18)
    } else if (fv < 0.50) {
      w_rob <- (fv - 0.15) / 0.35
      p_link <- c(disconnected = 0.0, fragile = 0.65 * (1 - w_rob) + 0.15, robust = 0.20 + 0.65 * w_rob)
    } else {
      p_link <- c(disconnected = 0.0, fragile = 0.08, robust = 0.92)
    }
    p_link <- p_link / sum(p_link)
  }

  # 3. SampleSupport from Examinees and RatingCells per Rater
  cells_per_r <- overview_row$RatingCells / max(1L, overview_row$Raters)
  ratio_s <- min(overview_row$Examinees / 40, cells_per_r / target_cells_per_rater)
  p_samp <- if (ratio_s < 0.55) {
    c(sparse = 0.80, adequate = 0.18, abundant = 0.02)
  } else if (ratio_s < 1.15) {
    w_ad <- (ratio_s - 0.55) / 0.60
    c(sparse = 0.45 * (1 - w_ad), adequate = 0.45 + 0.25 * w_ad, abundant = 0.10 + 0.20 * w_ad)
  } else {
    c(sparse = 0.03, adequate = 0.27, abundant = 0.70)
  }
  p_samp <- p_samp / sum(p_samp)

  list(WorkloadPressure = p_work, LinkTopology = p_link, SampleSupport = p_samp)
}

# Independent rater dropout becomes one event for the assigned panel. A
# user-specified RaterDropout CPT already describes the panel event.
panel_dropout_profile <- function(loads, limit, rates) {
  state <- workload_state(loads, limit)
  n <- tabulate(match(state, names(rates)), length(rates))
  list(key = paste(n, collapse = "/"), probability = 1 - prod(1 - rates[state]))
}

risk_for_panel <- function(bn, loads, limit) {
  custom <- bn$params$panel_dropout_cpt
  if (is.null(custom)) {
    custom <- !isTRUE(all.equal(as.numeric(bn$cpts$RaterDropout[2L, ]),
                               as.numeric(bn$params$dropout_rates)))
  }
  if (custom ||
      (isTRUE(bn$fitted) && is.null(bn$panel_dropout_counts))) return(bn)
  profile <- panel_dropout_profile(loads, limit, bn$params$dropout_rates)
  p <- profile$probability
  counts <- bn$panel_dropout_counts[[profile$key]]
  if (length(counts)) p <- (p * bn$prior_strength + counts[2L]) / (bn$prior_strength + sum(counts))
  bn$cpts$RaterDropout["present", ] <- p
  bn$cpts$RaterDropout["none", ] <- 1 - p
  bn
}

predict_design_risk <- function(comparison, bn_risk = bn_operational_risk(),
                                workload_limit = NULL, target_cells_per_rater = 24) {
  if (!inherits(comparison, "mfrmplanr_designs")) {
    stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
  }
  if (!inherits(bn_risk, "mfrmplanr_bn_risk")) {
    stop("`bn_risk` must come from bn_operational_risk().", call. = FALSE)
  }
  w_lim <- if (!is.null(workload_limit)) workload_limit else
    bn_risk$params$workload_limit

  ov <- comparison$overview
  rows <- lapply(seq_len(nrow(ov)), function(i) {
    priors <- design_to_root_priors(ov[i, , drop = FALSE], workload_limit = w_lim,
                                    target_cells_per_rater = target_cells_per_rater)
    panel <- risk_for_panel(bn_risk, comparison$audits[[ov$Design[i]]]$raters$Essays, w_lim)
    if ("Estimator" %in% names(panel$nodes) && "Estimator" %in% names(ov)) {
      priors$Estimator <- as.numeric(panel$nodes$Estimator$states == ov$Estimator[i])
    }
    inf <- exact_bn_inference(panel, root_priors = priors)
    m <- inf$marginals
    p_disc <- unname(m$RealizedConnected["disconnected"])
    p_miss_cat <- unname(m$FullStepSupport["missing_category"])
    p_ready <- unname(m$CalibrationReady["ready"])
    p_met <- unname(m$TargetPrecisionMet["met"])

    applicable <- !isTRUE(panel$rater_only) || !panel_is_fixed(comparison$designs[[ov$Design[i]]], panel$anchor_ids)
    if (!applicable) p_met <- NA_real_
    driver <- if (!applicable) {
      "Rater target not applicable (all severities fixed)"
    } else if (ov$Components[i] > 1L) {
      "Planned graph disconnected"
    } else if (p_disc >= p_miss_cat && p_disc > 0.10) {
      "Link fragility / rater dropout"
    } else if (p_miss_cat > 0.10) {
      "Sparse category support"
    } else if (p_met < 0.75) {
      "Insufficient sample / link precision"
    } else {
      "Low operational risk"
    }

    data.frame(
      Design = ov$Design[i],
      Examinees = ov$Examinees[i],
      Raters = ov$Raters[i],
      RatingCells = ov$RatingCells[i],
      FiedlerValue = if ("FiedlerValue" %in% names(ov)) ov$FiedlerValue[i] else NA_real_,
      P_RaterDropout = unname(m$RaterDropout["present"]),
      P_Connected = unname(m$RealizedConnected["connected"]),
      P_StepSupport = unname(m$FullStepSupport["supported"]),
      P_CalibrationReady = p_ready,
      P_TargetPrecisionMet = p_met,
      Basis = if (isTRUE(bn_risk$fitted)) "empirical_posterior" else "heuristic_prior",
      PrimaryRiskDriver = driver,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

query_bn_risk <- function(bn_risk, evidence = list(), comparison = NULL, design = NULL) {
  if (!inherits(bn_risk, "mfrmplanr_bn_risk")) {
    stop("`bn_risk` must come from bn_operational_risk().", call. = FALSE)
  }
  priors <- list()
  if (!is.null(comparison)) {
    if (!inherits(comparison, "mfrmplanr_designs")) {
      stop("`comparison` must come from compare_rating_designs().", call. = FALSE)
    }
    if (is.null(design)) design <- comparison$overview$Design[1L]
    idx <- match(design, comparison$overview$Design)
    if (is.na(idx)) stop("Unknown `design` in `comparison`.", call. = FALSE)
    w_lim <- bn_risk$params$workload_limit
    bn_risk <- risk_for_panel(bn_risk, comparison$audits[[design]]$raters$Essays, w_lim)
    priors <- design_to_root_priors(comparison$overview[idx, , drop = FALSE], workload_limit = w_lim)
    if ("Estimator" %in% names(bn_risk$nodes) && "Estimator" %in% names(comparison$overview)) {
      priors$Estimator <- as.numeric(bn_risk$nodes$Estimator$states == comparison$overview$Estimator[idx])
    }
  }

  if (!is.null(priors$WorkloadPressure) && length(evidence$WorkloadPressure) == 1L &&
      !identical(as.character(evidence$WorkloadPressure), names(which.max(priors$WorkloadPressure)))) {
    stop("This assignment fixes WorkloadPressure at ", names(which.max(priors$WorkloadPressure)), ".", call. = FALSE)
  }
  fixed <- if (is.null(comparison)) isTRUE(bn_risk$target_all_fixed) else
    panel_is_fixed(comparison$designs[[design]], bn_risk$anchor_ids)
  applicable <- !(isTRUE(bn_risk$rater_only) && fixed)
  if (!applicable && !is.null(evidence$TargetPrecisionMet)) {
    stop("Rater precision target is not applicable: all severities fixed.", call. = FALSE)
  }
  prior_inf <- exact_bn_inference(bn_risk, evidence = list(), root_priors = priors)
  post_inf <- exact_bn_inference(bn_risk, evidence = evidence, root_priors = priors)

  if (!applicable) {
    prior_inf$marginals$TargetPrecisionMet[] <- post_inf$marginals$TargetPrecisionMet[] <- NA_real_
    post_inf$mutual_information[] <- NA_real_
  }
  rows <- do.call(rbind, lapply(names(bn_risk$nodes), function(nd) {
    st <- bn_risk$nodes[[nd]]$states
    p0 <- prior_inf$marginals[[nd]]
    p1 <- post_inf$marginals[[nd]]
    data.frame(
      Node = nd,
      State = st,
      Prior = unname(p0),
      Posterior = unname(p1),
      Shift = unname(p1 - p0),
      IsEvidence = nd %in% names(evidence),
      MutualInfoTarget = unname(post_inf$mutual_information[nd]),
      stringsAsFactors = FALSE
    )
  }))

  structure(
    list(
      table = rows,
      evidence = evidence,
      evidence_probability = post_inf$evidence_probability,
      marginals = post_inf$marginals,
      prior_marginals = prior_inf$marginals,
      mutual_information = post_inf$mutual_information
    ),
    class = "mfrmplanr_bn_query"
  )
}

workload_state <- function(load, limit) {
  ifelse(load <= 0.65 * limit, "low", ifelse(load <= limit, "moderate", "high"))
}

# Queue order is deterministic within each candidate and shared across its rubric cells.
rating_queue <- function(cells, raters) {
  pairs <- unique(cells[c("Person", "Rater")])
  pairs <- pairs[order(pairs$Rater, pairs$Person, method = "radix"), , drop = FALSE]
  r <- match(pairs$Rater, raters)
  loads <- tabulate(r, length(raters))
  pos <- sequence(loads) - 1L
  # Match pairs without concatenating user-supplied IDs.
  p <- match(cells$Person, unique(pairs$Person))
  pair_person <- match(pairs$Person, unique(pairs$Person))
  cell_rater <- match(cells$Rater, raters)
  index <- match(p + as.double(cell_rater) * nrow(pairs),
                 pair_person + as.double(r) * nrow(pairs))
  list(loads = loads, position = pos[index], rater = cell_rater)
}

bn_loss_probabilities <- function(bn_risk, queue, cell_missing, rater_dropout, legacy_cell_loss = FALSE) {
  state <- workload_state(queue$loads, bn_risk$params$workload_limit)
  load <- queue$loads[queue$rater]
  position <- ifelse(load > 1L, queue$position / pmax(1, load - 1L), 0.5)
  fatigue <- bn_risk$params$cell_loss_rates[state][queue$rater]
  cell <- if (legacy_cell_loss) {
    pmin(.95, pmax(cell_missing, fatigue) * (0.5 + position))
  } else {
    cell_missing + (1 - cell_missing) * pmin(.95, fatigue * (0.5 + position))
  }
  list(drop = pmax(rater_dropout, bn_risk$params$dropout_rates[state]),
       cell = cell)
}

fit_bn_from_simulation <- function(simulation, bn_risk = bn_operational_risk(),
                                   prior_strength = 2,
                                   target_person_rmse = 0.35,
                                   min_person_r2 = NULL,
                                   max_rater_rmse = NULL) {
  if (!inherits(simulation, "mfrmplanr_simulation")) {
    stop("`simulation` must be an 'mfrmplanr_simulation' result.", call. = FALSE)
  }
  if (!inherits(bn_risk, "mfrmplanr_bn_risk")) {
    stop("`bn_risk` must come from bn_operational_risk().", call. = FALSE)
  }
  if (missing(bn_risk) && !is.null(simulation$settings$bn_risk)) bn_risk <- simulation$settings$bn_risk
  previous <- isTRUE(bn_risk$fitted) && bn_risk$n_observations > 0L
  if (isTRUE(bn_risk$fitted) && !any(!is.na(simulation$replicates$ObservedRatingCells))) return(bn_risk)
  if (previous) {
    if (missing(prior_strength)) prior_strength <- bn_risk$prior_strength
    if (prior_strength != bn_risk$prior_strength) stop("Keep prior_strength constant across batches.", call. = FALSE)
    spec <- bn_risk$target_spec
    if (!is.null(spec)) {
      if (missing(target_person_rmse)) target_person_rmse <- spec$target_person_rmse
      if (missing(min_person_r2)) min_person_r2 <- spec$min_person_r2
      if (missing(max_rater_rmse)) max_rater_rmse <- spec$max_rater_rmse
    }
  }
  if (!is.numeric(prior_strength) || length(prior_strength) != 1L || !is.finite(prior_strength) || prior_strength <= 0) {
    stop("`prior_strength` must be a positive finite Dirichlet equivalent sample size.", call. = FALSE)
  }
  target_spec <- list(target_person_rmse = target_person_rmse, min_person_r2 = min_person_r2,
                      max_rater_rmse = max_rater_rmse)
  for (nm in names(target_spec)) {
    v <- target_spec[[nm]]
    if (!is.null(v) && (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < 0)) {
      stop("`", nm, "` must be NULL or a nonnegative finite scalar.", call. = FALSE)
    }
  }
  anchor_ids <- sort(as.character(names(simulation$settings$rater_anchors)), method = "radix")
  if (previous && !is.null(bn_risk$target_spec) &&
      (!identical(bn_risk$target_spec, target_spec) ||
       (!is.null(max_rater_rmse) && !identical(bn_risk$anchor_ids, anchor_ids)))) {
    stop("Sequential batches must use the same precision targets and fixed rater IDs.", call. = FALSE)
  }
  reps <- simulation$replicates
  ov <- simulation$comparison$overview
  w_lim <- bn_risk$params$workload_limit
  m_idx <- match(reps$Design, ov$Design)
  workload_st <- workload_state(ov$MaxEssaysPerRater[m_idx], w_lim)

  fv <- if ("FiedlerValue" %in% names(ov)) ov$FiedlerValue[m_idx] else rep(0.3, nrow(reps))
  link_st <- ifelse(ov$Components[m_idx] > 1L, "disconnected",
                    ifelse(!is.finite(fv) | fv < 0.20, "fragile", "robust"))

  cells_per_r <- ov$RatingCells[m_idx] / pmax(1L, ov$Raters[m_idx])
  ratio_s <- pmin(ov$Examinees[m_idx] / 40, cells_per_r / 24)
  samp_st <- ifelse(ratio_s < 0.55, "sparse", ifelse(ratio_s < 1.15, "adequate", "abundant"))

  # Older simulations did not distinguish a dropped rater from a rater
  # whose individual ratings were all missing.
  obs_cells <- reps$ObservedRatingCells
  observed <- !is.na(obs_cells)
  batches <- bn_risk$replication_batches
  seed <- simulation$settings$seed
  if (!is.null(seed) && any(observed)) {
    stream <- as.character(seed)
    ids <- unique(reps$Replicate[observed])
    if (any(ids %in% batches[[stream]])) {
      stop("Overlapping replicate IDs for the same seed in sequential updates.", call. = FALSE)
    }
    batches[[stream]] <- c(batches[[stream]], ids)
  }
  drop_st <- rep(NA_character_, nrow(reps))
  if ("DroppedRaters" %in% names(reps)) {
    drop_st <- ifelse(reps$DroppedRaters > 0, "present", "none")
  } else {
    generation <- simulation$settings$bn_risk$params
    if (isTRUE(simulation$settings$rater_dropout == 0) &&
        (is.null(generation) || (length(generation$dropout_rates) > 0L && all(generation$dropout_rates == 0)))) {
      drop_st[observed] <- "none"
    } else if (isTRUE(simulation$settings$cell_missing == 0) &&
               (is.null(generation) || (length(generation$cell_loss_rates) > 0L && all(generation$cell_loss_rates == 0)))) {
      drop_st <- ifelse(reps$ObservedRaters < reps$RatersPlanned, "present", "none")
    }
  }
  planned_cells <- ov$RatingCells[m_idx]
  loss_st <- ifelse(1 - obs_cells / planned_cells > 0.05, "elevated", "low")
  conn_st <- ifelse(reps$ObservedComponents == 1L & obs_cells > 0, "connected", "disconnected")
  step_st <- ifelse(reps$MissingStepCategories == 0L & obs_cells > 0L, "supported", "missing_category")
  ready_st <- ifelse(!observed, NA_character_,
                     ifelse(!is.na(reps$Usable) & reps$Usable, "ready", "not_ready"))
  fixed <- vapply(simulation$comparison$designs, panel_is_fixed, logical(1), anchors = anchor_ids)
  rater_only <- !is.null(max_rater_rmse) && is.null(min_person_r2)
  if (!is.null(min_person_r2) || !is.null(max_rater_rmse)) {
    r2_vec <- if ("PersonR2" %in% names(reps)) reps$PersonR2 else rep(NA_real_, nrow(reps))
    ok_r2 <- if (is.null(min_person_r2)) rep(TRUE, nrow(reps)) else (is.finite(r2_vec) & r2_vec >= min_person_r2)
    ok_rr <- if (is.null(max_rater_rmse)) {
      rep(TRUE, nrow(reps))
    } else {
      fixed[reps$Design] | (is.finite(reps$RaterRMSE) & reps$RaterRMSE <= max_rater_rmse)
    }
    met_st <- ifelse(ready_st == "ready" & ok_r2 & ok_rr, "met", "shortfall")
    if (rater_only) met_st[fixed[reps$Design]] <- NA_character_
  } else {
    met_st <- ifelse(ready_st == "ready" & is.finite(reps$PersonRMSE) & reps$PersonRMSE <= target_person_rmse,
                     "met", "shortfall")
  }

  emp_df <- data.frame(
    WorkloadPressure = workload_st,
    LinkTopology = link_st,
    SampleSupport = samp_st,
    RaterDropout = drop_st,
    ConcentratedCellLoss = loss_st,
    RealizedConnected = conn_st,
    FullStepSupport = step_st,
    CalibrationReady = ready_st,
    TargetPrecisionMet = met_st,
    stringsAsFactors = FALSE
  )

  base <- if ("BaseDesign" %in% names(reps)) reps$BaseDesign else reps$Design
  first <- !duplicated(data.frame(base, replicate = reps$Replicate))
  data_rows <- first & observed
  outcome_nodes <- c("CalibrationReady", "TargetPrecisionMet")
  estimator <- if ("Estimator" %in% names(reps)) reps$Estimator else rep(simulation$settings$method[1L], nrow(reps))
  prior_cpts <- bn_risk$cpts
  past <- bn_risk$empirical_counts
  if (!is.null(bn_risk$base_cpts)) {
    prior_cpts <- bn_risk$base_cpts
  } else if (previous) {
    # Recover original Dirichlet mass from older saved posterior tables.
    for (nd in names(past)) {
      arr <- prior_cpts[[nd]]
      cnt <- matrix(past[[nd]], nrow = dim(arr)[1L])
      mass <- sweep(matrix(arr, nrow = nrow(cnt)), 2L, prior_strength + colSums(cnt), "*") - cnt
      prior_cpts[[nd]][] <- pmax(0, mass) / prior_strength
    }
  }
  old_methods <- bn_risk$nodes$Estimator$states
  if (is.null(old_methods)) old_methods <- bn_risk$methods
  if (previous && !length(old_methods)) {
    if (length(unique(estimator)) != 1L) {
      stop("Refit the original single-method simulation before adding new estimator states.", call. = FALSE)
    }
    old_methods <- unique(estimator)
    bn_risk$method_counts <- stats::setNames(bn_risk$n_observations, old_methods)
  }
  methods <- unique(c(old_methods, estimator))
  if (length(methods) > 1L) {
    emp_df$Estimator <- estimator
    # Preserve each method's outcomes when a later batch adds an estimator.
    prev_states <- bn_risk$nodes$Estimator$states
    if (!identical(prev_states, methods)) {
      for (nd in outcome_nodes) {
        arr <- prior_cpts[[nd]]
        shape <- dim(arr)
        labels <- dimnames(arr)
        if (!is.null(prev_states)) {
          shape <- utils::head(shape, -1L)
          labels <- utils::head(labels, -1L)
        }
        n <- prod(shape)
        expanded <- array(rep(as.numeric(arr)[seq_len(n)], length(methods)),
          dim = c(shape, length(methods)), dimnames = c(labels, list(Estimator = methods)))
        expanded[seq_along(arr)] <- arr
        prior_cpts[[nd]] <- expanded
        if (!is.null(past[[nd]])) {
          counts <- matrix(0L, nrow = shape[1L], ncol = length(expanded) / shape[1L])
          counts[seq_along(past[[nd]])] <- past[[nd]]
          past[[nd]] <- counts
        }
        if (is.null(prev_states)) bn_risk$nodes[[nd]]$parents <- c(bn_risk$nodes[[nd]]$parents, "Estimator")
      }
      if (is.null(prev_states)) bn_risk$edges <- rbind(bn_risk$edges, data.frame(from = "Estimator", to = outcome_nodes))
      bn_risk$nodes$Estimator <- list(states = methods, parents = character())
      prior_cpts$Estimator <- array(rep(1 / length(methods), length(methods)),
        dim = length(methods), dimnames = list(Estimator = methods))
      past$Estimator <- numeric(length(methods))
      if (length(old_methods)) past$Estimator[seq_along(old_methods)] <- bn_risk$method_counts[old_methods]
    }
  }
  original_cpts <- prior_cpts
  # Shared uniform draws generate exactly the same dropout event if the
  # assigned rater IDs and their effective dropout thresholds are identical.
  audits <- simulation$comparison$audits
  generation <- simulation$settings$bn_risk$params
  ids <- sort(unique(unlist(lapply(audits, function(a) a$raters$Rater))), method = "radix")
  union_load <- NULL
  if (!is.null(generation) && !isTRUE(simulation$randomization$candidate_workload)) {
    pairs <- unique(do.call(rbind, lapply(simulation$comparison$designs, `[`, c("Rater", "Person"))))
    union_load <- table(pairs$Rater)
  }
  events <- vapply(audits, function(a) {
    raters <- a$raters[order(a$raters$Rater, method = "radix"), ]
    loads <- if (is.null(union_load)) raters$Essays else union_load[raters$Rater]
    rates <- if (is.null(generation)) 0 else generation$dropout_rates[workload_state(loads, generation$workload_limit)]
    floor_rate <- simulation$settings$rater_dropout
    if (is.null(floor_rate)) floor_rate <- 0
    paste(match(raters$Rater, ids), sprintf("%.17g", pmax(floor_rate, rates)), collapse = "/")
  }, character(1))
  event <- data.frame(replicate = reps$Replicate, panel = unname(events[reps$Design]))
  known <- which(data_rows & !is.na(drop_st))
  dropout_rows <- rep(FALSE, nrow(reps))
  dropout_rows[known] <- !duplicated(cbind(event[known, , drop = FALSE], workload = workload_st[known]))
  panel_counts <- bn_risk$panel_dropout_counts
  if (is.null(panel_counts)) panel_counts <- list()
  if (!isTRUE(bn_risk$params$panel_dropout_cpt)) {
    profiles <- lapply(audits, function(a) panel_dropout_profile(a$raters$Essays, w_lim, bn_risk$params$dropout_rates))
    keys <- vapply(profiles, `[[`, character(1), "key")[reps$Design]
    distinct <- known[!duplicated(cbind(event[known, , drop = FALSE], profile = keys[known]))]
    for (k in unique(keys[distinct])) {
      count <- tabulate(match(drop_st[distinct[keys[distinct] == k]], c("none", "present")), 2L)
      if (!is.null(panel_counts[[k]])) count <- count + panel_counts[[k]]
      panel_counts[[k]] <- count
    }
    # Average the panel priors within each workload over accumulated exposures.
    rates <- bn_risk$params$dropout_rates
    weights <- weighted <- numeric(length(rates))
    for (k in names(panel_counts)) {
      n <- as.integer(strsplit(k, "/", fixed = TRUE)[[1L]])
      w <- max(which(n > 0))
      weight <- sum(panel_counts[[k]])
      weights[w] <- weights[w] + weight
      weighted[w] <- weighted[w] + weight * (1 - prod((1 - rates)^n))
    }
    for (w in which(weights > 0)) {
      p <- weighted[w] / weights[w]
      prior_cpts$RaterDropout[, w] <- c(1 - p, p)
    }
  }

  updated_cpts <- prior_cpts
  counts_store <- list()

  for (nd in names(bn_risk$nodes)) {
    st <- bn_risk$nodes[[nd]]$states
    pa <- bn_risk$nodes[[nd]]$parents
    prior_arr <- prior_cpts[[nd]]
    rows <- if (nd %in% c(outcome_nodes, "Estimator")) observed else data_rows
    if (nd == "RaterDropout") rows <- dropout_rows
    rows <- rows & stats::complete.cases(emp_df[c(nd, pa)])
    if (!length(pa)) {
      cnt <- tabulate(match(emp_df[[nd]][rows], st), length(st))
      if (!is.null(past[[nd]])) cnt <- cnt + past[[nd]]
      post <- (prior_strength * as.numeric(prior_arr) + cnt)
      post <- post / sum(post)
      updated_cpts[[nd]] <- array(post, dim = length(st), dimnames = dimnames(prior_arr))
      counts_store[[nd]] <- stats::setNames(cnt, st)
    } else {
      pa_states <- lapply(bn_risk$nodes[pa], `[[`, "states")
      pa_grid <- do.call(expand.grid, c(pa_states, list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
      prior_mat <- matrix(as.numeric(prior_arr), nrow = length(st))
      cnt_mat <- matrix(0L, nrow = length(st), ncol = nrow(pa_grid))
      post_mat <- matrix(0, nrow = length(st), ncol = nrow(pa_grid))
      for (g in seq_len(nrow(pa_grid))) {
        mask <- rows
        for (p_nm in pa) mask <- mask & (emp_df[[p_nm]] %in% pa_grid[[p_nm]][g])
        cnt <- if (any(mask)) tabulate(match(emp_df[[nd]][mask], st), length(st)) else integer(length(st))
        if (!is.null(past[[nd]])) cnt <- cnt + past[[nd]][, g]
        cnt_mat[, g] <- cnt
        col_post <- prior_strength * prior_mat[, g] + cnt
        post_mat[, g] <- col_post / sum(col_post)
      }
      updated_cpts[[nd]] <- array(as.vector(post_mat), dim = dim(prior_arr), dimnames = dimnames(prior_arr))
      counts_store[[nd]] <- cnt_mat
    }
  }

  out <- bn_risk
  out$cpts <- updated_cpts
  out$fitted <- previous || any(observed)
  out$empirical_counts <- counts_store
  out$target_spec <- target_spec
  out$anchor_ids <- anchor_ids
  out$rater_only <- rater_only
  out$target_all_fixed <- all(fixed) && (!previous || isTRUE(bn_risk$target_all_fixed))
  out$replication_batches <- batches
  out$methods <- methods
  out$method_counts <- stats::setNames(tabulate(match(estimator[observed], methods), length(methods)), methods)
  if (length(bn_risk$method_counts)) out$method_counts[old_methods] <- out$method_counts[old_methods] + bn_risk$method_counts[old_methods]
  out$base_cpts <- original_cpts
  out$n_observations <- sum(data_rows) + if (previous) bn_risk$n_observations else 0L
  out$panel_dropout_counts <- panel_counts
  out$prior_strength <- prior_strength
  out
}

print.mfrmplanr_bn_risk <- function(x, ...) {
  cat("MFRM Operational Risk Bayesian Network\n")
  cat("  Nodes  :", length(x$nodes), "(", paste(names(x$nodes), collapse = ", "), ")\n")
  cat("  Edges  :", nrow(x$edges), "\n")
  cat("  Status :", if (isTRUE(x$fitted)) sprintf("Posterior-updated (%d simulation runs)", x$n_observations) else "Prior specification", "\n")
  inf <- query_bn_risk(x)
  cat(sprintf("  Baseline P(Connected) = %.1f%% | P(Ready) = %.1f%% | P(TargetMet) = %.1f%%\n",
              100 * inf$marginals$RealizedConnected["connected"],
              100 * inf$marginals$CalibrationReady["ready"],
              100 * inf$marginals$TargetPrecisionMet["met"]))
  invisible(x)
}

print.mfrmplanr_bn_query <- function(x, row.names = FALSE, ...) {
  if (length(x$evidence)) {
    ev_str <- paste(names(x$evidence), unlist(x$evidence), sep = " = ", collapse = ", ")
    cat(sprintf("Bayesian Network Posterior Query | Evidence: %s (P = %.3f)\n",
                ev_str, x$evidence_probability))
  } else {
    cat("Bayesian Network Prior Marginals (no evidence conditioned)\n")
  }
  tb <- x$table
  tb$Prior <- round(tb$Prior, 3)
  tb$Posterior <- round(tb$Posterior, 3)
  tb$Shift <- round(tb$Shift, 3)
  tb$MutualInfoTarget <- round(tb$MutualInfoTarget, 4)
  print(tb, row.names = row.names, ...)
  invisible(x)
}

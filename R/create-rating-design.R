create_rating_design <- function(n_examinees, n_raters, criteria = NULL,
                                 raters_per_examinee = 2L,
                                 max_essays_per_rater = NULL,
                                 budget = NULL, connected = TRUE,
                                 extra_facets = NULL,
                                 topology = c("balanced", "spiral", "anchor", "panel_share", "crossed"),
                                 anchor_examinees = NULL) {
  topology <- match.arg(topology)
  for (arg in c("n_examinees", "n_raters", "raters_per_examinee")) {
    value <- get(arg, inherits = FALSE)
    if (!whole_number(value) || value < 1 || value > .Machine$integer.max) {
      stop("`", arg, "` must be a positive whole number.", call. = FALSE)
    }
  }
  context_list <- normalize_context_facets(criteria, extra_facets)
  if (!is.logical(connected) || length(connected) != 1L || is.na(connected)) {
    stop("`connected` must be TRUE or FALSE.", call. = FALSE)
  }
  for (arg in c("max_essays_per_rater", "budget", "anchor_examinees")) {
    value <- get(arg, inherits = FALSE)
    if (!is.null(value) && (!whole_number(value) || value < 0)) {
      stop("`", arg, "` must be a nonnegative whole number or NULL.", call. = FALSE)
    }
  }
  n_examinees <- as.integer(n_examinees)
  n_raters <- as.integer(n_raters)
  k <- if (topology == "crossed") n_raters else as.integer(raters_per_examinee)
  if (k > n_raters) stop("Not enough distinct raters per examinee.", call. = FALSE)

  context_grid <- build_context_grid(context_list)
  n_context <- if (is.null(context_grid)) 1L else nrow(context_grid)

  if (topology %in% c("balanced", "spiral", "crossed")) {
    assignments <- as.double(n_examinees) * k
    cells <- assignments * n_context
    if (assignments < n_raters) {
      stop("There are too few assignments to use every requested rater.", call. = FALSE)
    }
    if (!is.null(max_essays_per_rater) &&
        ceiling(assignments / n_raters) > max_essays_per_rater) {
      stop("The rater workload limit cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (!is.null(budget) && cells > budget) {
      stop("The rating-cell budget cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (connected && as.double(n_examinees) * (k - 1) < n_raters - 1) {
      stop("Too few shared assignments to connect all requested raters.", call. = FALSE)
    }
    if (cells > .Machine$integer.max ||
        as.double(n_examinees) + n_raters > .Machine$integer.max) {
      stop("The requested rating table exceeds the supported row count.", call. = FALSE)
    }

    if (topology == "crossed") {
      person <- rep(seq_len(n_examinees), each = n_raters)
      rater <- rep(seq_len(n_raters), times = n_examinees)
    } else if (topology == "spiral") {
      person <- rep(seq_len(n_examinees), each = k)
      rater <- as.integer(unlist(lapply(seq_len(n_examinees), function(i) {
        ((i - 1L) + seq_len(k) - 1L) %% n_raters + 1L
      }), use.names = FALSE))
      if (connected && n_raters > 1L) {
        graph <- assignment_forest(person, rater, n_examinees, n_raters)
        if (length(unique(graph$component)) > 1L) {
          stop("Spiral topology did not connect all examinees and raters.", call. = FALSE)
        }
      }
    } else {
      person <- rep(seq_len(n_examinees), each = k)
      rater <- (seq_len(assignments) - 1L) %% n_raters + 1L
      if (connected) {
        graph <- assignment_forest(person, rater, n_examinees, n_raters)
        components <- match(graph$component[person], unique(graph$component[person]))
        first_edges <- match(seq_len(max(components)), components)
        cycles <- split(graph$cycle_edges,
                        factor(components[graph$cycle_edges], levels = seq_along(first_edges)))
        ord <- order(lengths(cycles), decreasing = TRUE)
        spare <- cycles[[ord[1L]]]
        for (component in ord[-1L]) {
          if (!length(spare)) stop("Unable to connect the assignment graph.", call. = FALSE)
          i <- spare[length(spare)]
          j <- first_edges[component]
          rater[c(i, j)] <- rater[c(j, i)]
          spare <- c(spare[-length(spare)], cycles[[component]])
        }
      }
    }
  } else if (topology == "panel_share") {
    if (n_raters < 2L) {
      stop("`panel_share` topology requires at least 2 raters.", call. = FALSE)
    }
    m_anc <- if (is.null(anchor_examinees)) min(6L, n_examinees) else as.integer(anchor_examinees)
    if (m_anc > n_examinees) {
      stop("`anchor_examinees` cannot exceed `n_examinees`.", call. = FALSE)
    }
    if (m_anc > 0L && k < 2L) {
      stop("`panel_share` with `anchor_examinees >= 1` requires `raters_per_examinee >= 2`.",
           call. = FALSE)
    }
    if (connected && (m_anc == 0L || k < 2L)) {
      stop("`panel_share` topology requires `raters_per_examinee >= 2` and `anchor_examinees >= 1` when `connected = TRUE`.",
           call. = FALSE)
    }
    if (connected && as.double(n_examinees) * (k - 1L) < n_raters - 1L) {
      stop("Too few shared assignments to connect all requested raters.", call. = FALSE)
    }
    p1 <- seq_len(floor(n_raters / 2))
    p2 <- setdiff(seq_len(n_raters), p1)
    n1 <- length(p1)
    n2 <- length(p2)
    is_shared <- seq_len(n_examinees) <= m_anc
    in_a_vec <- (seq_len(n_examinees) %% 2L) == 1L
    u1 <- which(!is_shared & in_a_vec)
    u2 <- which(!is_shared & !in_a_vec)
    if (length(u1) > 0L && k > n1) {
      stop("`panel_share` cannot keep non-shared examinees within Panel A when `raters_per_examinee` (",
           k, ") exceeds Panel A size (", n1, ").", call. = FALSE)
    }
    if (length(u2) > 0L && k > n2) {
      stop("`panel_share` cannot keep non-shared examinees within Panel B when `raters_per_examinee` (",
           k, ") exceeds Panel B size (", n2, ").", call. = FALSE)
    }

    person <- rep(seq_len(n_examinees), each = k)
    rater_list <- vector("list", n_examinees)
    comp <- seq_len(n_raters)
    merge_raters <- function(rs) {
      if (length(rs) >= 2L) {
        roots <- unique(comp[rs])
        target <- min(roots)
        comp[comp %in% roots] <<- target
      }
    }
    step_within <- max(1L, k - 1L)
    for (idx_u in seq_along(u1)) {
      rs <- p1[(((idx_u - 1L) * step_within + seq_len(k) - 1L) %% n1) + 1L]
      rater_list[[u1[idx_u]]] <- rs
      merge_raters(rs)
    }
    for (idx_u in seq_along(u2)) {
      rs <- p2[(((idx_u - 1L) * step_within + seq_len(k) - 1L) %% n2) + 1L]
      rater_list[[u2[idx_u]]] <- rs
      merge_raters(rs)
    }
    load <- tabulate(as.integer(unlist(rater_list[c(u1, u2)], use.names = FALSE)), n_raters)
    pick_panel <- function(panel_r, count, shift, must_comp = NULL, prefer_comps = integer()) {
      np <- length(panel_r)
      rot <- ((seq_len(np) - 1L - (shift %% np)) %% np) + 1L
      ord <- panel_r[order(load[panel_r], rot)]
      chosen <- integer(0)
      if (!is.null(must_comp)) {
        cand_m <- ord[comp[ord] == must_comp]
        if (length(cand_m)) chosen <- cand_m[1L]
      }
      if (length(chosen) < count && length(prefer_comps)) {
        rem_ord <- setdiff(ord, chosen)
        for (cid in prefer_comps) {
          if (length(chosen) >= count) break
          cand_c <- rem_ord[comp[rem_ord] == cid]
          if (length(cand_c)) {
            chosen <- c(chosen, cand_c[1L])
            rem_ord <- setdiff(rem_ord, cand_c[1L])
          }
        }
      }
      if (length(chosen) < count) {
        chosen <- c(chosen, utils::head(setdiff(ord, chosen), count - length(chosen)))
      }
      chosen
    }
    main_c <- NULL
    shared_ids <- which(is_shared)
    for (s_idx in seq_along(shared_ids)) {
      i <- shared_ids[s_idx]
      if (in_a_vec[i]) {
        ka <- min(ceiling(k / 2), n1)
        kb <- k - ka
        if (kb > n2) { kb <- n2; ka <- k - kb }
      } else {
        kb <- min(ceiling(k / 2), n2)
        ka <- k - kb
        if (ka > n1) { ka <- n1; kb <- k - ka }
      }
      shift_a <- s_idx - 1L
      shift_b <- s_idx - 1L + ((s_idx - 1L) %/% n1)
      if (length(unique(comp)) > 1L) {
        if (is.null(main_c)) {
          ra <- pick_panel(p1, ka, shift_a, prefer_comps = unique(comp[p1]))
          rb <- pick_panel(p2, kb, shift_b, prefer_comps = unique(comp[p2]))
        } else {
          u_c1 <- unique(comp[p1[comp[p1] != main_c]])
          u_c2 <- unique(comp[p2[comp[p2] != main_c]])
          anchor_in_a <- if (!length(u_c1)) TRUE else if (!length(u_c2)) FALSE else (length(u_c1) <= length(u_c2))
          ra <- pick_panel(p1, ka, shift_a, must_comp = if (anchor_in_a) main_c else NULL, prefer_comps = u_c1)
          rb <- pick_panel(p2, kb, shift_b, must_comp = if (!anchor_in_a) main_c else NULL, prefer_comps = u_c2)
        }
      } else {
        ra <- pick_panel(p1, ka, shift_a)
        rb <- pick_panel(p2, kb, shift_b)
      }
      rs <- if (in_a_vec[i]) c(ra, rb) else c(rb, ra)
      rater_list[[i]] <- rs
      load[rs] <- load[rs] + 1L
      merge_raters(rs)
      main_c <- comp[rs[1L]]
    }
    rater <- as.integer(unlist(rater_list, use.names = FALSE))
    actual_shared <- length(intersect(unique(person[rater %in% p1]), unique(person[rater %in% p2])))
    if (actual_shared != m_anc) {
      stop("`panel_share` realized ", actual_shared, " shared examinees instead of requested ", m_anc, ".",
           call. = FALSE)
    }
    if (length(unique(rater)) < n_raters) {
      stop("There are too few assignments to use every requested rater.", call. = FALSE)
    }
    assignments <- as.double(length(person))
    cells <- assignments * n_context
    if (cells > .Machine$integer.max || as.double(n_examinees) + n_raters > .Machine$integer.max) {
      stop("The requested rating table exceeds the supported row count.", call. = FALSE)
    }
    max_load <- max(tabulate(rater, n_raters))
    if (!is.null(max_essays_per_rater) && max_load > max_essays_per_rater) {
      stop("The rater workload limit cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (!is.null(budget) && cells > budget) {
      stop("The rating-cell budget cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (connected && n_raters > 1L) {
      graph <- assignment_forest(person, rater, n_examinees, n_raters)
      if (length(unique(graph$component)) > 1L) {
        stop("`panel_share` topology did not connect all examinees and raters; increase examinees or shared links.",
             call. = FALSE)
      }
    }
  } else {
    # Two-panel common-anchor examinee topology ("anchor")
    m_anc <- if (is.null(anchor_examinees)) min(6L, n_examinees) else as.integer(anchor_examinees)
    if (m_anc > n_examinees) {
      stop("`anchor_examinees` cannot exceed `n_examinees`.", call. = FALSE)
    }
    if (connected && n_raters > 1L && m_anc == 0L) {
      stop("Anchor topology with `anchor_examinees = 0` cannot connect multiple raters when `connected = TRUE`.",
           call. = FALSE)
    }
    p1 <- seq_len(max(1L, floor(n_raters / 2)))
    p2 <- setdiff(seq_len(n_raters), p1)
    if (!length(p2)) p2 <- p1
    p_vec <- integer(0)
    r_vec <- integer(0)
    if (m_anc > 0L) {
      p_vec <- c(p_vec, rep(seq_len(m_anc), each = n_raters))
      r_vec <- c(r_vec, rep(seq_len(n_raters), times = m_anc))
    }
    rem <- setdiff(seq_len(n_examinees), seq_len(m_anc))
    if (length(rem) > 0L) {
      rem1 <- rem[(rem %% 2L) == 1L]
      rem2 <- setdiff(rem, rem1)
      assign_panel <- function(p_ids, panel_r) {
        if (!length(p_ids)) return(list(p = integer(0), r = integer(0)))
        kp <- min(k, length(panel_r))
        pp <- rep(p_ids, each = kp)
        rr <- unlist(lapply(seq_along(p_ids), function(idx) {
          panel_r[((idx - 1L) + seq_len(kp) - 1L) %% length(panel_r) + 1L]
        }), use.names = FALSE)
        list(p = pp, r = rr)
      }
      a1 <- assign_panel(rem1, p1)
      a2 <- assign_panel(rem2, p2)
      p_vec <- c(p_vec, a1$p, a2$p)
      r_vec <- c(r_vec, a1$r, a2$r)
    }
    person <- as.integer(p_vec)
    rater <- as.integer(r_vec)
    if (length(unique(rater)) < n_raters) {
      stop("There are too few assignments to use every requested rater.", call. = FALSE)
    }
    assignments <- as.double(length(person))
    cells <- assignments * n_context
    if (cells > .Machine$integer.max ||
        as.double(n_examinees) + n_raters > .Machine$integer.max) {
      stop("The requested rating table exceeds the supported row count.", call. = FALSE)
    }
    max_load <- max(tabulate(rater, n_raters))
    if (!is.null(max_essays_per_rater) && max_load > max_essays_per_rater) {
      stop("The rater workload limit cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (!is.null(budget) && cells > budget) {
      stop("The rating-cell budget cannot accommodate the requested assignments.", call. = FALSE)
    }
    if (connected && n_raters > 1L) {
      graph <- assignment_forest(person, rater, n_examinees, n_raters)
      if (length(unique(graph$component)) > 1L) {
        stop("Anchor topology did not connect all examinees and raters.", call. = FALSE)
      }
    }
  }

  if (is.null(context_grid)) {
    return(data.frame(
      Person = paste0("p", person),
      Rater = paste0("r", rater),
      stringsAsFactors = FALSE
    ))
  }
  pair <- rep(seq_along(person), each = n_context)
  ctx_rep <- context_grid[rep(seq_len(n_context), times = length(person)), , drop = FALSE]
  rownames(ctx_rep) <- NULL
  cbind(
    data.frame(Person = paste0("p", person[pair]),
               Rater = paste0("r", rater[pair]),
               stringsAsFactors = FALSE),
    ctx_rep
  )
}

normalize_context_facets <- function(criteria = NULL, extra_facets = NULL) {
  validate_ids <- function(ids, label) {
    if (!is.character(ids) || !is.null(dim(ids)) || !length(ids) ||
        anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(trimws(ids))) {
      stop("`", label, "` must contain unique, nonblank character IDs.", call. = FALSE)
    }
    trimws(ids)
  }
  out <- list()
  if (!is.null(criteria)) {
    out$Criterion <- validate_ids(criteria, "criteria")
  }
  if (!is.null(extra_facets)) {
    if (!is.list(extra_facets) || is.data.frame(extra_facets) || !length(extra_facets) ||
        is.null(names(extra_facets)) || anyNA(names(extra_facets)) ||
        any(!nzchar(trimws(names(extra_facets)))) || anyDuplicated(trimws(names(extra_facets)))) {
      stop("`extra_facets` must be a uniquely named nonempty list of character vectors.", call. = FALSE)
    }
    nms <- trimws(names(extra_facets))
    reserved <- c("Person", "Rater", "Score", names(out))
    if (any(nms %in% reserved)) {
      stop("`extra_facets` cannot reuse reserved facet names (",
           paste(intersect(nms, reserved), collapse = ", "), ").", call. = FALSE)
    }
    for (i in seq_along(extra_facets)) {
      out[[nms[i]]] <- validate_ids(extra_facets[[i]], paste0("extra_facets$", nms[i]))
    }
  }
  out
}

build_context_grid <- function(context_list) {
  if (!length(context_list)) return(NULL)
  # Preserve fastest-cycling first facet when single Criterion, matching 0.1.0 rep(criteria, times = assignments)
  if (length(context_list) == 1L) {
    df <- data.frame(x = context_list[[1L]], stringsAsFactors = FALSE)
    names(df) <- names(context_list)
    return(df)
  }
  rev_grid <- do.call(expand.grid, c(rev(context_list), list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
  rev_grid[, rev(seq_len(ncol(rev_grid))), drop = FALSE]
}

assignment_forest <- function(person, rater, n_person, n_rater) {
  parent <- seq_len(n_person + n_rater)
  root <- function(node) {
    while (parent[node] != node) {
      parent[node] <<- parent[parent[node]]
      node <- parent[node]
    }
    node
  }
  cycles <- logical(length(person))
  for (i in seq_along(person)) {
    a <- root(person[i]); b <- root(n_person + rater[i])
    if (a == b) cycles[i] <- TRUE else parent[max(a, b)] <- min(a, b)
  }
  list(component = vapply(seq_along(parent), root, integer(1)),
       cycle_edges = which(cycles))
}

create_rating_design <- function(n_examinees, n_raters, criteria = NULL,
                                 raters_per_examinee = 2L,
                                 max_essays_per_rater = NULL,
                                 budget = NULL, connected = TRUE,
                                 extra_facets = NULL,
                                 topology = c("balanced", "spiral", "anchor", "crossed"),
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
      half <- ceiling(length(rem) / 2)
      rem1 <- rem[seq_len(half)]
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

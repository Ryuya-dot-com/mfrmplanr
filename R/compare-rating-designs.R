compare_rating_designs <- function(designs, budget = NULL,
                                   max_essays_per_rater = NULL,
                                   allow_varying_people = FALSE,
                                   network = TRUE,
                                   rater_panels = NULL, person_anchors = NULL,
                                   rater_contrasts = NULL) {
  if (!is.list(designs) || is.data.frame(designs) || !length(designs) ||
      is.null(names(designs)) || anyNA(names(designs)) ||
      any(!nzchar(trimws(names(designs)))) || anyDuplicated(names(designs))) {
    stop("`designs` must be a nonempty list with unique, nonblank names.",
         call. = FALSE)
  }
  for (flag in c("allow_varying_people", "network")) {
    val <- get(flag, inherits = FALSE)
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      stop("`", flag, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }
  for (limit in c("budget", "max_essays_per_rater")) {
    value <- get(limit, inherits = FALSE)
    if (!is.null(value) && (!whole_number(value) || value < 0)) {
      stop("`", limit, "` must be a nonnegative whole number.", call. = FALSE)
    }
  }

  first_df <- designs[[1L]]
  if (!is.data.frame(first_df) || !nrow(first_df) || anyDuplicated(names(first_df)) ||
      !all(c("Person", "Rater") %in% names(first_df))) {
    stop("Design '", names(designs)[1L], "' needs rows with Person and Rater columns.",
         call. = FALSE)
  }
  context_facets <- setdiff(names(first_df), c("Person", "Rater"))
  if ("Score" %in% context_facets) {
    stop("Design tables must declare assignment facets only, not a 'Score' column.",
         call. = FALSE)
  }
  columns <- c("Person", "Rater", context_facets)

  for (name in names(designs)) {
    design <- designs[[name]]
    if (!is.data.frame(design) || !nrow(design) || anyDuplicated(names(design)) ||
        !setequal(names(design), columns)) {
      stop("Design '", name, "' needs rows with ",
           paste(columns, collapse = ", "), " columns.",
           call. = FALSE)
    }
    cells <- as.data.frame(design)[columns]
    cells[] <- lapply(cells, function(id) {
      if (!is.atomic(id) || !is.null(dim(id))) {
        stop("Design '", name, "' needs a vector of IDs in each column.", call. = FALSE)
      }
      normalized <- trimws(as.character(id))
      normalized[is.na(id)] <- NA_character_
      normalized
    })
    if (any(vapply(cells, function(id) anyNA(id) || any(!nzchar(id)), logical(1)))) {
      stop("Design '", name, "' contains missing or blank IDs.", call. = FALSE)
    }
    if (anyDuplicated(cells)) {
      stop("Design '", name, "' repeats a ",
           paste(columns, collapse = " x "), " cell.", call. = FALSE)
    }
    designs[[name]] <- cells
  }

  people_first <- unique(designs[[1L]]$Person)
  context_levels <- lapply(stats::setNames(context_facets, context_facets),
                           function(f) unique(designs[[1L]][[f]]))
  for (name in names(designs)) {
    if (!allow_varying_people && !setequal(designs[[name]]$Person, people_first)) {
      stop("Design '", name, "' must cover the same Person IDs as the first design (or set `allow_varying_people = TRUE`).",
           call. = FALSE)
    }
    for (f in context_facets) {
      if (!setequal(designs[[name]][[f]], context_levels[[f]])) {
        stop("Design '", name, "' must cover the same ", f, " IDs as the first design.",
             call. = FALSE)
      }
    }
  }

  n_context <- if (!length(context_facets)) 1L else
    as.integer(prod(vapply(context_levels, length, integer(1))))
  criteria_count <- if ("Criterion" %in% context_facets) {
    length(context_levels[["Criterion"]])
  } else {
    n_context
  }

  audits <- lapply(designs, audit_rating_design,
                   context_facets = context_facets,
                   n_context = n_context,
                   network = network,
                   rater_panels = rater_panels)
  person_anchors <- validate_person_anchors(person_anchors, unique(unlist(lapply(designs, `[[`, "Person"), use.names = FALSE)))
  rater_contrasts <- validate_rater_contrasts(rater_contrasts, designs)
  if (length(person_anchors) && !is.null(rater_panels)) {
    all_raters <- sort(unique(unlist(lapply(designs, `[[`, "Rater"), use.names = FALSE)))
    panel_targets <- benchmark_panel_contrasts(rater_panels, all_raters)
    if (is.null(rater_contrasts) && all(vapply(designs, function(d) setequal(d$Rater, all_raters), logical(1))))
      rater_contrasts <- panel_targets
  }
  if (!is.null(person_anchors) || !is.null(rater_contrasts)) {
    for (id in names(designs)) {
      d <- designs[[id]]
      targets <- rater_contrasts %||% benchmark_panel_contrasts(rater_panels, unique(d$Rater))
      audits[[id]]$benchmarks <- benchmark_design_audit(d, audits[[id]], person_anchors, targets, rater_panels)
    }
  }
  overview <- do.call(rbind, lapply(names(audits), function(name) {
    info <- audits[[name]]
    workload <- info$raters$Essays
    n_p <- nrow(info$examinees)
    data.frame(
      Design = name, Examinees = n_p, Raters = length(workload),
      Criteria = criteria_count,
      ContextCells = n_context,
      RatingCells = nrow(designs[[name]]),
      EssayAssignments = sum(workload), MaxEssaysPerRater = max(workload),
      MinRatersPerEssay = min(info$examinees$Raters),
      SharedEssays = sum(info$examinees$Raters > 1L),
      IncompleteAssignments = sum(workload) - sum(info$raters$CompleteRubrics),
      Components = length(unique(info$raters$Component)),
      FiedlerValue = info$fiedler_value,
      WithinBudget = if (is.null(budget)) NA else nrow(designs[[name]]) <= budget,
      WithinRaterLimit = if (is.null(max_essays_per_rater)) NA else
        max(workload) <= max_essays_per_rater,
      stringsAsFactors = FALSE
    )
  }))
  if (!is.null(person_anchors)) {
    overview$BenchmarkScripts <- vapply(audits, function(a) sum(a$benchmarks$components$BenchmarkScripts), integer(1))
    overview$ComponentsWithBenchmarks <- vapply(audits, function(a) sum(a$benchmarks$components$BenchmarkScripts > 0), integer(1))
  }
  structure(list(overview = overview, designs = designs, audits = audits,
                 facets = c("Rater", context_facets),
                 context_facets = context_facets,
                 allow_varying_people = allow_varying_people,
                 budget = budget, max_essays_per_rater = max_essays_per_rater,
                 rater_panels = rater_panels, person_anchors = person_anchors, rater_contrasts = rater_contrasts),
            class = "mfrmplanr_designs")
}

whole_number <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x == trunc(x)
}

audit_rating_design <- function(cells, context_facets = setdiff(names(cells), c("Person", "Rater")),
                                n_context = NULL, network = FALSE, rater_panels = NULL) {
  people <- unique(cells$Person)
  raters <- unique(cells$Rater)
  pairs <- unique(cells[c("Person", "Rater")])
  person_id <- match(pairs$Person, people)
  rater_id <- match(pairs$Rater, raters)
  n_person <- length(people)
  n_rater <- length(raters)

  # Follow shared examinees without multiplying links by context facets.
  parent <- seq_len(n_person + n_rater)
  root <- function(node) {
    while (parent[node] != node) node <- parent[node]
    node
  }
  for (i in seq_along(person_id)) {
    person_root <- root(person_id[i])
    rater_root <- root(n_person + rater_id[i])
    parent[max(person_root, rater_root)] <- min(person_root, rater_root)
  }
  roots <- vapply(seq_along(parent), root, integer(1))
  component <- match(roots, unique(roots))

  if (is.null(n_context)) {
    n_context <- if (!length(context_facets)) 1L else
      as.integer(prod(vapply(context_facets, function(f) length(unique(cells[[f]])), integer(1))))
  }
  if (!length(context_facets)) {
    full_rubric <- rep(TRUE, nrow(pairs))
  } else {
    pair_keys <- paste(person_id, rater_id)
    cell_keys <- paste(match(cells$Person, people), match(cells$Rater, raters))
    full_rubric <- tabulate(match(cell_keys, pair_keys), length(pair_keys)) == n_context
  }

  fiedler <- NA_real_
  panel_resistance <- NULL
  n_comp <- length(unique(component))
  if (isTRUE(network) || !is.null(rater_panels)) {
    net <- compute_design_network_metrics(
      cells = cells, pairs = pairs, people = people, raters = raters,
      context_facets = context_facets, n_comp = n_comp, rater_panels = rater_panels
    )
    fiedler <- net$fiedler_value
    panel_resistance <- net$panel_resistance
  }

  list(
    raters = data.frame(Rater = raters, Essays = tabulate(rater_id, n_rater),
                        CompleteRubrics = tabulate(rater_id[full_rubric], n_rater),
                        RatingCells = tabulate(match(cells$Rater, raters), n_rater),
                        Component = component[n_person + seq_len(n_rater)],
                        stringsAsFactors = FALSE),
    examinees = data.frame(Person = people, Raters = tabulate(person_id, n_person),
                           RatingCells = tabulate(match(cells$Person, people), n_person),
                           Component = component[seq_len(n_person)],
                           stringsAsFactors = FALSE),
    fiedler_value = fiedler,
    panel_resistance = panel_resistance
  )
}

compute_design_network_metrics <- function(cells, pairs, people, raters,
                                           context_facets, n_comp, rater_panels = NULL) {
  n_person <- length(people)
  n_rater <- length(raters)
  n_nodes <- n_person + n_rater
  panels_sub <- if (!is.null(rater_panels)) rater_panels[intersect(names(rater_panels), raters)] else NULL

  # Delegate to mfrmr (>= 0.4.0) when panel resistance is requested or graph is moderate/large
  if ((!is.null(rater_panels) || n_nodes > 256L) &&
      requireNamespace("mfrmr", quietly = TRUE) &&
      utils::packageVersion("mfrmr") >= "0.4.0") {
    probe <- cells
    probe$.mfrmplanr_dummy_score <- rep(c(0L, 1L), length.out = nrow(probe))
    conn <- tryCatch(
      mfrmr::check_mfrm_connectivity(
        data = probe,
        person = "Person",
        facets = c("Rater", context_facets),
        score = ".mfrmplanr_dummy_score",
        rating_min = 0L,
        rating_max = 1L,
        rater_facet = "Rater",
        network = TRUE,
        rater_panels = panels_sub
      ),
      error = function(e) NULL
    )
    if (!is.null(conn) && !is.null(conn$rater_linkage$robustness)) {
      rob <- conn$rater_linkage$robustness
      return(list(
        fiedler_value = as.numeric(rob$overview$FiedlerValue[1L]),
        panel_resistance = rob$panel_resistance
      ))
    }
  }

  if (n_comp > 1L) {
    return(list(fiedler_value = 0, panel_resistance = NULL))
  }
  if (n_nodes <= 1L) {
    return(list(fiedler_value = NA_real_, panel_resistance = NULL))
  }
  if (n_nodes > 256L) {
    return(list(fiedler_value = NA_real_, panel_resistance = NULL))
  }

  # Exact base-R bipartite Laplacian Fiedler value for <= 256 nodes
  i_idx <- match(pairs$Person, people)
  j_idx <- n_person + match(pairs$Rater, raters)
  L <- matrix(0, nrow = n_nodes, ncol = n_nodes)
  L[cbind(i_idx, j_idx)] <- -1
  L[cbind(j_idx, i_idx)] <- -1
  diag(L) <- tabulate(c(i_idx, j_idx), n_nodes)
  ev <- sort(eigen(L, symmetric = TRUE, only.values = TRUE)$values)
  list(fiedler_value = max(0, ev[2L]), panel_resistance = NULL)
}

summary.mfrmplanr_designs <- function(object, ...) object$overview

print.mfrmplanr_designs <- function(x, ..., row.names = FALSE) {
  print(summary(x), row.names = row.names, ...)
  invisible(x)
}

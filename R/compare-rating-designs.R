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

  if (any(vapply(designs, function(d) all(c("RatingID", "Group", "Activity", "Task", "Person",
                                             "Rater", "Criterion") %in% names(d)), logical(1))))
    stop("Use compare_pair_designs() for fixed-pair schedules.", call. = FALSE)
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

  if (!is.null(rater_panels) || n_nodes > 256L) {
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

summary.mfrmplanr_designs <- function(object, ..., type = c("overview", "additional", "budget"),
                                      reference = NULL, fit = NULL, cut_scores = 0,
                                      theta = NULL, theta_weights = NULL, shared_fraction = 0,
                                      severity_shift = 0, pair = NULL,
                                      calibration_reps = 0L, calibration_seed = NULL,
                                      rater_capacity = NULL, allowed_raters = NULL,
                                      required_criteria = NULL, script_facets = NULL,
                                      min_shared = 0L, require_connected = FALSE) {
  type <- match.arg(type)
  if (length(list(...))) stop("Unused arguments. Set budget at construction and use type = 'budget' for an audit.", call. = FALSE)
  budget <- type == "budget"
  if (!budget && (!missing(rater_capacity) || !missing(allowed_raters) ||
                  !missing(required_criteria) || !missing(script_facets) ||
                  !missing(min_shared) || !missing(require_connected)))
    stop("Use type = 'budget' for assignment constraints.", call. = FALSE)
  if (type == "overview") {
    if (!missing(reference) || !missing(fit) || !missing(cut_scores) ||
        !missing(theta) || !missing(theta_weights) || !missing(shared_fraction) || !missing(severity_shift) ||
        !missing(pair) || !missing(calibration_reps) || !missing(calibration_seed))
      stop("Use type = 'additional' for an additional-rating comparison.", call. = FALSE)
    return(object$overview)
  }
  if (budget) {
    if (!is.null(pair) || !missing(calibration_reps) || !missing(calibration_seed))
      stop("Use type = 'additional' for a preselected pair or calibration refits.", call. = FALSE)
    costs <- rating_budget(object, reference, rater_capacity, allowed_raters,
                           required_criteria, script_facets, min_shared, require_connected)
    if (is.null(fit)) {
      if (!missing(cut_scores) || !missing(theta) || !missing(theta_weights) ||
          !missing(shared_fraction) || !missing(severity_shift))
        stop("Supply a pilot fit for budget forecasts.", call. = FALSE)
      return(costs)
    }
  }
  if (!requireNamespace("mfrmr", quietly = TRUE) ||
      !"classification_table" %in% getNamespaceExports("mfrmr") ||
      !"additional_plan" %in% names(formals(mfrmr::classification_table)))
    stop("Install a version of mfrmr with classification_table(additional_plan = ...).", call. = FALSE)
  designs <- object$designs
  if (!is.character(reference) || length(reference) != 1L || !reference %in% names(designs) ||
      length(designs) < 2L)
    stop("Choose one named reference and at least one expanded design.", call. = FALSE)
  fitted <- identical(theta_weights, "fitted")
  if (is.null(fit) || is.null(theta_weights) || (is.null(theta) && !fitted))
    stop("Supply a pilot fit and either theta with numeric theta_weights or theta_weights = 'fitted'.",
         call. = FALSE)
  # Omit optional arguments so mfrmr can choose its grid and older builds
  # can still evaluate a user-supplied population under independence.
  args <- list(fit = fit, cut_scores = cut_scores, theta_weights = theta_weights)
  args$theta <- theta
  if (fitted || !missing(shared_fraction)) {
    if (!"shared_fraction" %in% names(formals(mfrmr::classification_table)))
      stop("Install mfrmr with fitted weights and shared_fraction support.", call. = FALSE)
    args <- c(args, list(shared_fraction = shared_fraction))
  }
  shifted <- budget || !missing(severity_shift)
  if (shifted) {
    if (!"severity_shift" %in% names(formals(mfrmr::classification_table)))
      stop("Install mfrmr with severity_shift support.", call. = FALSE)
    args <- c(args, list(severity_shift = severity_shift))
  }
  ref <- designs[[reference]]
  ids <- setdiff(unique(ref$Person), names(object$person_anchors))
  if (!length(ids)) stop("No free persons in the reference design.", call. = FALSE)
  others <- setdiff(names(designs), reference)
  if (budget) {
    others <- costs$Design[costs$AdditionalPersons > 0L]
    if (!length(others)) return(budget_predictions(costs, NULL))
  }
  if (!is.null(pair)) {
    if (!is.character(pair) || !is.null(dim(pair)) || length(pair) != 2L || !all(pair %in% others))
      stop("Supply two expanded design names in `pair`, first minus second.", call. = FALSE)
    others <- unique(pair)
    if (nrow(designs[[pair[1L]]]) != nrow(designs[[pair[2L]]]))
      stop("The pair must have equal numbers of additional ratings, including benchmarks.", call. = FALSE)
  }
  valid_count <- function(x) whole_number(x) && is.null(dim(x)) && x >= 0 && x <= .Machine$integer.max
  if (!valid_count(calibration_reps)) stop("`calibration_reps` must be a nonnegative integer.", call. = FALSE)
  if (!is.null(calibration_seed) && !valid_count(calibration_seed))
    stop("`calibration_seed` must be a nonnegative integer.", call. = FALSE)
  reps <- as.integer(calibration_reps)
  if (reps) {
    if (!all(c("calibration_reps", "calibration_seed") %in% names(formals(mfrmr::classification_table))))
      stop("Install mfrmr with calibration_reps and calibration_seed support.", call. = FALSE)
    check_normal_rng(RNGkind())
    # Replay one sequence of pilot data and refits for every assignment.
    args$calibration_reps <- reps
    args$calibration_seed <- as.integer(calibration_seed %||% sample.int(.Machine$integer.max, 1L))
  }
  detailed <- !is.null(pair) || reps > 0L
  evaluated <- lapply(others, function(name) {
    d <- designs[[name]]
    if (detailed) {
      keys <- unname(as.list(d[c(object$facets, "Person")]))
      d <- d[do.call(order, c(keys, list(method = "radix"))), , drop = FALSE]
    }
    old <- utils::tail(duplicated(rbind(ref, d)), nrow(d))
    if (!setequal(d$Person, ref$Person) || sum(old) != nrow(ref))
      stop("Design '", name, "' must keep the same people and all reference ratings.", call. = FALSE)
    # Group identical assignments, including the split between old and added cells.
    cells <- d[object$facets]
    key <- do.call(paste, lapply(cells, function(x) match(x, unique(x))))
    index <- split(seq_len(nrow(d)), factor(d$Person, levels = ids))
    signature <- vapply(index, function(i) paste(sort(paste(old[i], key[i])), collapse = "|"), "")
    groups <- split(seq_along(ids), signature)
    counts <- c(Changed = 0, Corrected = 0, Worsened = 0)
    if (shifted) counts <- c(counts, OverBefore = 0, UnderBefore = 0, OverAfter = 0, UnderAfter = 0)
    targeted <- unavailable <- added <- 0L
    unavailable_status <- character()
    draws <- NULL
    for (group in groups) {
      i <- index[[group[1L]]]
      if (all(old[i])) next
      n <- length(group)
      targeted <- targeted + n
      added <- added + n * sum(!old[i])
      args$rating_plan <- cells[i[old[i]], , drop = FALSE]
      args$additional_plan <- cells[i[!old[i]], , drop = FALSE]
      forecast <- withCallingHandlers(do.call(mfrmr::classification_table, args)$additional,
        warning = function(w) {
          # Report bootstrap limitations once for the entire comparison.
          if (reps && startsWith(conditionMessage(w), "Calibration bootstrap for additional ratings."))
            invokeRestart("muffleWarning")
        })
      if (reps) {
        g <- calibration_draws(forecast$calibration, reps)
        g$ErrorReduction <- g$ErrorReduction * (n / length(ids))
        draws <- if (is.null(draws)) g else combine_calibrations(draws, g)
      }
      result <- forecast$marginal
      if (result$Status != "available") {
        unavailable <- unavailable + n
        unavailable_status <- union(unavailable_status, result$Status)
      } else counts <- counts + n * unlist(result[names(counts)], use.names = FALSE)
    }
    if (!targeted) stop("Each expansion must add ratings for at least one free person.", call. = FALSE)
    if (unavailable) counts[] <- NA_real_
    row <- data.frame(Reference = reference, Design = name, Persons = length(ids),
               AdditionalPersons = targeted, AdditionalRatings = added, Unavailable = unavailable,
               ExpectedChanges = counts[1L], ExpectedCorrections = counts[2L],
               ExpectedNewErrors = counts[3L], ErrorReduction = (counts[2L] - counts[3L])/length(ids),
               row.names = NULL)
    if (shifted) {
      row$InitialSeverityShift <- forecast$severity_shift[["initial"]]
      row$AdditionalSeverityShift <- forecast$severity_shift[["additional"]]
      row$OverReduction <- (counts[["OverBefore"]] - counts[["OverAfter"]])/length(ids)
      row$UnderReduction <- (counts[["UnderBefore"]] - counts[["UnderAfter"]])/length(ids)
    }
    if (detailed) {
      row$TotalAdditionalRatings <- nrow(d) - nrow(ref)
      row$Status <- if (unavailable) paste(unavailable_status, collapse = ", ") else "available"
    }
    if (reps) row <- cbind(row, calibration_summary(draws))
    list(row = row, draws = draws)
  })
  out <- do.call(rbind, lapply(evaluated, "[[", "row"))
  if (budget) return(budget_predictions(costs, out))
  if (!missing(shared_fraction)) out$SharedFraction <- shared_fraction
  if (!detailed) return(out)
  contrast <- paired <- replicates <- NULL
  if (reps) replicates <- stats::setNames(lapply(evaluated, "[[", "draws"), others)
  if (!is.null(pair)) {
    gain <- out$ErrorReduction[match(pair, others)]
    contrast <- data.frame(First = pair[1L], Second = pair[2L], Difference = gain[1L] - gain[2L],
                           Status = if (all(is.finite(gain))) "available" else "See plan status.",
                           row.names = NULL)
    if (reps) {
      paired <- combine_calibrations(replicates[[pair[1L]]], replicates[[pair[2L]]], subtract = TRUE)
      contrast <- cbind(contrast, calibration_summary(paired))
    }
  }
  if (reps) {
    issues <- unique(c(out$Reason, contrast$Reason))
    warning(paste(c("Exploratory calibration limits may have less than 95% coverage.",
                    issues[nzchar(issues)]), collapse = " "), call. = FALSE)
  }
  list(plans = out, contrast = contrast, replicates = replicates, paired = paired,
       calibration_seed = args$calibration_seed, rng_kind = if (reps) RNGkind())
}

# Align before aggregating. A missing assignment invalidates the whole plan
# for that pilot, even when all other assignments were available.
calibration_draws <- function(calibration, reps) {
  d <- calibration$replicates
  id <- seq_len(reps)
  x <- data.frame(Replicate = id, Attempted = FALSE, Converged = FALSE, Ready = FALSE,
                  ErrorReduction = NA_real_, Reason = "Missing pilot refit.", Warning = "")
  if (is.null(d)) {
    x$Reason <- calibration$summary$Reason
    return(x)
  }
  if (anyDuplicated(d$Replicate) || !all(d$Replicate %in% id))
    stop("Unexpected calibration replicate IDs.", call. = FALSE)
  at <- match(d$Replicate, id)
  x$Attempted[at] <- TRUE
  cols <- c("Converged", "Ready", "ErrorReduction", "Reason", "Warning")
  x[at, cols] <- d[cols]
  x$ErrorReduction[!x$Converged | !x$Ready | !is.finite(x$ErrorReduction)] <- NA_real_
  x
}

combine_calibrations <- function(a, b, subtract = FALSE) {
  for (field in c("Attempted", "Converged", "Ready"))
    a[[field]] <- a[[field]] & b[[field]]
  for (field in c("Reason", "Warning")) {
    x <- a[[field]]
    y <- b[[field]]
    a[[field]] <- ifelse(!nzchar(x), y, ifelse(!nzchar(y) | x == y, x, paste(x, y, sep = " / ")))
  }
  if (subtract) {
    a$Difference <- a$ErrorReduction - b$ErrorReduction
    a$ErrorReduction <- NULL
  } else a$ErrorReduction <- a$ErrorReduction + b$ErrorReduction
  a
}

calibration_summary <- function(draws) {
  contrast <- "Difference" %in% names(draws)
  values <- if (contrast) draws$Difference else draws$ErrorReduction
  v <- values[is.finite(values)]
  n <- length(v)
  limits <- if (n >= 39L) stats::quantile(v, c(.025, .975), type = 6L, names = FALSE) else
    c(NA_real_, NA_real_)
  reason <- paste(c(
    if (!any(draws$Attempted)) unique(draws$Reason) else if (n < nrow(draws))
      "Some refits were unavailable. See replicates.",
    if (any(nzchar(draws$Warning))) "Some refits emitted warnings. See replicates.",
    if (n < 39L) "Limits require 39 usable refits." else if (n < 199L)
      "Few refits give coarse tail estimates."), collapse = " ")
  out <- data.frame(Requested = nrow(draws), Attempted = sum(draws$Attempted),
    Converged = sum(draws$Converged), Ready = sum(draws$Ready), Usable = n,
    BootstrapSE = stats::sd(v), Lower95 = limits[1L], Upper95 = limits[2L],
    Positive = sum(v > 0), Zero = sum(v == 0), Negative = sum(v < 0),
    Reason = reason)
  out[[if (contrast) "FractionNegative" else "FractionWorse"]] <- if (n) mean(v < 0) else NA_real_
  out
}

print.mfrmplanr_designs <- function(x, ..., row.names = FALSE) {
  print(summary(x), row.names = row.names, ...)
  invisible(x)
}

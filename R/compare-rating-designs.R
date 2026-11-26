compare_rating_designs <- function(designs, budget = NULL,
                                   max_essays_per_rater = NULL) {
  if (!is.list(designs) || is.data.frame(designs) || !length(designs) ||
      is.null(names(designs)) || anyNA(names(designs)) ||
      any(!nzchar(trimws(names(designs)))) || anyDuplicated(names(designs))) {
    stop("`designs` must be a nonempty list with unique, nonblank names.",
         call. = FALSE)
  }
  for (limit in c("budget", "max_essays_per_rater")) {
    value <- get(limit, inherits = FALSE)
    if (!is.null(value) && (!whole_number(value) || value < 0)) {
      stop("`", limit, "` must be a nonnegative whole number.", call. = FALSE)
    }
  }

  columns <- c("Person", "Rater", "Criterion")
  for (name in names(designs)) {
    design <- designs[[name]]
    if (!is.data.frame(design) || !nrow(design) || anyDuplicated(names(design)) ||
        !all(columns %in% names(design))) {
      stop("Design '", name, "' needs rows with Person, Rater and Criterion columns.",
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
      stop("Design '", name, "' repeats a Person x Rater x Criterion cell.", call. = FALSE)
    }
    designs[[name]] <- cells
  }

  people <- unique(designs[[1L]]$Person)
  criteria <- unique(designs[[1L]]$Criterion)
  for (name in names(designs)) {
    if (!setequal(designs[[name]]$Person, people) ||
        !setequal(designs[[name]]$Criterion, criteria)) {
      stop("Design '", name, "' must cover the same Person and Criterion IDs as the first design.",
           call. = FALSE)
    }
  }

  audits <- lapply(designs, audit_rating_design)
  overview <- do.call(rbind, lapply(names(audits), function(name) {
    info <- audits[[name]]
    workload <- info$raters$Essays
    data.frame(
      Design = name, Examinees = length(people), Raters = length(workload),
      Criteria = length(criteria), RatingCells = nrow(designs[[name]]),
      EssayAssignments = sum(workload), MaxEssaysPerRater = max(workload),
      MinRatersPerEssay = min(info$examinees$Raters),
      SharedEssays = sum(info$examinees$Raters > 1L),
      IncompleteAssignments = sum(workload) - sum(info$raters$CompleteRubrics),
      Components = length(unique(info$raters$Component)),
      WithinBudget = if (is.null(budget)) NA else nrow(designs[[name]]) <= budget,
      WithinRaterLimit = if (is.null(max_essays_per_rater)) NA else
        max(workload) <= max_essays_per_rater
    )
  }))
  structure(list(overview = overview, designs = designs, audits = audits,
                 budget = budget, max_essays_per_rater = max_essays_per_rater),
            class = "mfrmplanr_designs")
}

whole_number <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x == trunc(x)
}

audit_rating_design <- function(cells) {
  people <- unique(cells$Person)
  raters <- unique(cells$Rater)
  pairs <- unique(cells[c("Person", "Rater")])
  person_id <- match(pairs$Person, people)
  rater_id <- match(pairs$Rater, raters)
  n_person <- length(people)
  n_rater <- length(raters)

  # Follow shared examinees without multiplying links by the number of criteria.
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
  pair_keys <- paste(person_id, rater_id)
  cell_keys <- paste(match(cells$Person, people), match(cells$Rater, raters))
  full_rubric <- tabulate(match(cell_keys, pair_keys), length(pair_keys)) ==
    length(unique(cells$Criterion))

  list(
    raters = data.frame(Rater = raters, Essays = tabulate(rater_id, n_rater),
                        CompleteRubrics = tabulate(rater_id[full_rubric], n_rater),
                        RatingCells = tabulate(match(cells$Rater, raters), n_rater),
                        Component = component[n_person + seq_len(n_rater)]),
    examinees = data.frame(Person = people, Raters = tabulate(person_id, n_person),
                           RatingCells = tabulate(match(cells$Person, people), n_person),
                           Component = component[seq_len(n_person)])
  )
}

summary.mfrmplanr_designs <- function(object, ...) object$overview

print.mfrmplanr_designs <- function(x, ..., row.names = FALSE) {
  print(summary(x), row.names = row.names, ...)
  invisible(x)
}

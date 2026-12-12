rating_budget <- function(object, reference, rater_capacity, allowed_raters,
                          required_criteria, script_facets, min_shared, require_connected) {
  designs <- object$designs
  if (!is.character(reference) || length(reference) != 1L || !reference %in% names(designs) ||
      length(designs) < 2L)
    stop("Choose one named reference and at least one candidate.", call. = FALSE)
  ref <- designs[[reference]]
  people <- unique(ref$Person)
  free <- setdiff(people, names(object$person_anchors))
  raters <- unique(unlist(lapply(designs, "[[", "Rater"), use.names = FALSE))
  valid_ids <- function(x) is.character(x) && is.null(dim(x)) && length(x) > 0L &&
    !anyNA(x) && all(nzchar(trimws(x))) && !anyDuplicated(x)
  if (!is.null(rater_capacity) &&
      (!is.numeric(rater_capacity) || !is.null(dim(rater_capacity)) ||
       !valid_ids(names(rater_capacity)) || !all(names(rater_capacity) %in% raters) ||
       any(!is.finite(rater_capacity) | rater_capacity < 0 | rater_capacity != trunc(rater_capacity))))
    stop("Use nonnegative whole numbers named by rater ID for `rater_capacity`.", call. = FALSE)
  if (!is.null(allowed_raters) &&
      (!is.matrix(allowed_raters) || !is.logical(allowed_raters) || anyNA(allowed_raters) ||
       !valid_ids(rownames(allowed_raters)) || !valid_ids(colnames(allowed_raters)) ||
       !setequal(rownames(allowed_raters), people) || !setequal(colnames(allowed_raters), raters)))
    stop("`allowed_raters` must be a complete logical matrix named by person and rater IDs.",
         call. = FALSE)
  if (!is.null(required_criteria) &&
      (!valid_ids(required_criteria) || !all(required_criteria %in% ref[["Criterion"]])))
    stop("Supply distinct planned Criterion IDs for `required_criteria`.", call. = FALSE)
  if (!is.null(script_facets) &&
      (!valid_ids(script_facets) || !all(script_facets %in% setdiff(object$context_facets, "Criterion"))))
    stop("`script_facets` must name distinct context facets other than Criterion.", call. = FALSE)
  if (!whole_number(min_shared) || min_shared < 0 || !is.null(dim(min_shared)))
    stop("`min_shared` must be a nonnegative whole number.", call. = FALSE)
  if (!is.logical(require_connected) || length(require_connected) != 1L ||
      !is.null(dim(require_connected)) || is.na(require_connected))
    stop("`require_connected` must be TRUE or FALSE.", call. = FALSE)

  script <- c("Person", script_facets)
  reading <- c(script, "Rater")
  initial <- nrow(unique(ref[reading]))
  do.call(rbind, lapply(names(designs), function(name) {
    d <- designs[[name]]
    old <- utils::tail(duplicated(rbind(ref, d)), nrow(d))
    if (!setequal(d$Person, people) || sum(old) != nrow(ref))
      stop("Design '", name, "' must keep the same people and all reference ratings.", call. = FALSE)
    info <- object$overview[object$overview$Design == name, ]
    reads <- unique(d[reading])
    shared_scripts <- unique(reads[duplicated(reads[script]), script, drop = FALSE])
    shared <- nrow(shared_scripts)
    loads <- table(reads$Rater)
    cap <- rater_capacity[names(loads)]
    exceeded <- if (is.null(cap)) character() else names(loads)[!is.na(cap) & loads > cap]
    forbidden <- 0L
    if (!is.null(allowed_raters)) {
      pairs <- unique(d[c("Person", "Rater")])
      forbidden <- sum(!allowed_raters[cbind(pairs$Person, pairs$Rater)])
    }
    # Each criterion can occur at most once per person, rater and context.
    missing_cells <- 0L
    if (length(required_criteria)) {
      blocks <- unique(d[setdiff(names(d), "Criterion")])
      missing_cells <- nrow(blocks) * length(required_criteria) - sum(d$Criterion %in% required_criteria)
    }
    reasons <- c(if (isFALSE(info$WithinBudget)) "total rating budget exceeded",
                 if (isFALSE(info$WithinRaterLimit)) "per-rater person limit exceeded",
                 if (length(exceeded)) paste("script capacity exceeded for", paste(exceeded, collapse = ", ")),
                 if (forbidden) "prohibited person-rater assignment",
                 if (missing_cells) "missing required criteria",
                 if (shared < min_shared) "too few shared scripts",
                 if (require_connected && info$Components > 1L) "disconnected person-rater graph")
    row <- data.frame(Design = name, IsReference = name == reference, Feasible = !length(reasons),
               Reason = paste(reasons, collapse = " / "),
               TotalRatings = nrow(d), AddedRatings = nrow(d) - nrow(ref),
               TotalReadings = nrow(reads), AddedReadings = nrow(reads) - initial,
               MaxReadingsPerRater = max(loads), SharedScripts = shared, Components = info$Components,
               ForbiddenPairs = forbidden, MissingRequiredRatings = missing_cells,
               Persons = length(free), AdditionalPersons = length(intersect(d$Person[!old], free)))
    if (length(object$person_anchors)) {
      fixed <- d$Person %in% names(object$person_anchors)
      row$BenchmarkRatings <- sum(fixed)
      row$AddedBenchmarkRatings <- sum(fixed & !old)
      row$AddedFreeRatings <- sum(!fixed & !old)
      row$SharedBenchmarkScripts <- sum(shared_scripts$Person %in% names(object$person_anchors))
      row$ComponentsWithBenchmarks <- info$ComponentsWithBenchmarks
    }
    row
  }))
}

budget_predictions <- function(costs, point) {
  fields <- c("Unavailable", "ExpectedCorrections", "ExpectedNewErrors",
              "ErrorReduction", "OverReduction", "UnderReduction")
  costs[fields] <- 0
  if (!is.null(point)) costs[match(point$Design, costs$Design), fields] <- point[fields]
  added <- costs$AddedRatings
  added[added == 0L] <- NA_real_
  costs$FewerErrorsPer100Ratings <- 100 * (costs$ExpectedCorrections - costs$ExpectedNewErrors) / added
  costs
}

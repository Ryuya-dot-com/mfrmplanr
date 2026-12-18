# Group membership belongs to a person, never to the rating-plan signature.
audit_group_overlap <- function(designs, person_groups, reference, focal) {
  if (!inherits(designs, "mfrmplanr_designs"))
    stop("Supply the result of compare_rating_designs().", call. = FALSE)
  if ("Group" %in% designs$context_facets)
    stop("Remove Group from the designs and supply it in person_groups.", call. = FALSE)
  if (!is.data.frame(person_groups) || anyDuplicated(names(person_groups)) ||
      !all(c("Person", "Group") %in% names(person_groups)))
    stop("Supply a person_groups data frame with Person and Group columns.", call. = FALSE)
  labels <- function(x) {
    if (!is.atomic(x) || !is.null(dim(x)) || anyNA(x) || !length(x))
      stop("Use vectors of nonmissing person IDs and group labels.", call. = FALSE)
    x <- trimws(as.character(x))
    if (any(!nzchar(x))) stop("Person IDs and group labels cannot be blank.", call. = FALSE)
    x
  }
  ids <- labels(person_groups$Person)
  group <- labels(person_groups$Group)
  if (anyDuplicated(ids))
    stop("Supply exactly one row per Person in person_groups.", call. = FALSE)
  if (missing(reference) || missing(focal) || length(reference) != 1L || length(focal) != 1L)
    stop("Specify one reference and one focal group.", call. = FALSE)
  selected <- c(labels(reference), labels(focal))
  if (anyDuplicated(selected) || !all(selected %in% group))
    stop("Choose two distinct groups present in person_groups.", call. = FALSE)

  audits <- lapply(names(designs$designs), function(name) {
    cells <- designs$designs[[name]]
    membership <- match(cells$Person, ids)
    if (anyNA(membership))
      stop("Missing group assignment for a Person in design '", name, "'.", call. = FALSE)
    group_design_overlap(cells, group[membership], selected, name)
  })
  combine <- function(field) {
    out <- do.call(rbind, lapply(audits, "[[", field))
    rownames(out) <- NULL
    out
  }
  list(by_rater = combine("by_rater"), shared = combine("shared"))
}

group_design_overlap <- function(cells, group, selected, name) {
  raters <- sort(unique(cells$Rater), method = "radix")
  n <- length(raters)
  # Encode levels separately so punctuation in labels cannot join distinct cells.
  fields <- cells[setdiff(names(cells), "Person")]
  key <- do.call(paste, unname(lapply(fields, function(x) match(x, unique(x)))))
  person <- match(cells$Person, unique(cells$Person))
  plans <- vapply(split(match(key, unique(key)), person),
                  function(x) paste(sort.int(x), collapse = ","), "")
  row <- data.frame(id = person, r = match(cells$Rater, raters), g = match(group, selected))
  pairs <- unique(row[!is.na(row$g), , drop = FALSE])
  plan <- match(plans, unique(plans))[pairs$id]
  common <- intersect(plan[pairs$g == 1L], plan[pairs$g == 2L])
  counterpart <- plan %in% common
  shared_plans <- unique(data.frame(r = pairs$r, plan = plan)[counterpart, , drop = FALSE])
  count <- function(x, g) tabulate(x$r[x$g %in% g], nbins = n)
  ref <- count(pairs, 1L)
  foc <- count(pairs, 2L)
  shared <- pairs[counterpart, , drop = FALSE]
  both <- tabulate(shared_plans$r, nbins = n)
  ref_with <- count(shared, 1L)
  foc_with <- count(shared, 2L)
  status <- ifelse(ref_with == ref & foc_with == foc, "all_have_counterpart", "some_have_counterpart")
  status[both == 0L] <- "no_common_plan"
  status[ref == 0L | foc == 0L] <- "one_group_only"
  status[ref + foc == 0L] <- "neither_group"
  next_check <- c(neither_group = "Check the selected groups and the roster.",
                  one_group_only = "Check which group has no assignments for this rater.",
                  no_common_plan = "Compare co-raters and required scoring conditions across groups.",
                  some_have_counterpart = "Check co-raters and criteria for people without a counterpart. Recheck totals and variation after scoring.",
                  all_have_counterpart = "After scoring, check overlap in totals and variation within shared strata.")
  by_rater <- data.frame(Design = name, Rater = raters, Reference = selected[1L],
                         Focal = selected[2L], PersonsRef = ref, PersonsFocal = foc,
                         ObsRef = count(row, 1L), ObsFocal = count(row, 2L),
                         WithCounterpartRef = ref_with,
                         WithCounterpartFocal = foc_with,
                         SharedPlans = both, Status = status, NextCheck = unname(next_check[status]))

  # Enumerate co-raters once per plan and group, then weight by distinct people.
  shared <- shared_rater_counts(pairs, plan, raters, selected, name)
  list(by_rater = by_rater, shared = shared)
}

shared_rater_counts <- function(pairs, plan, raters, selected, name) {
  key <- paste(pairs$g, plan)
  profile <- match(key, unique(key))
  size <- tabulate(profile[!duplicated(pairs$id)])
  members <- unique(data.frame(profile, g = pairs$g, r = pairs$r))
  links <- merge(members, members, by = c("profile", "g"), sort = FALSE)
  links <- links[links$r.x < links$r.y, ]
  key <- paste(links$g, links$r.x, links$r.y)
  if (nrow(links)) {
    totals <- rowsum(size[links$profile], key, reorder = FALSE)
    links <- links[!duplicated(key), ]
    links$count <- as.integer(totals)
  } else links$count <- integer()
  i <- order(links$g, links$r.x, links$r.y)
  data.frame(Design = rep(name, length(i)), Group = selected[links$g[i]],
             Rater1 = raters[links$r.x[i]], Rater2 = raters[links$r.y[i]],
             SharedPersons = links$count[i])
}

create_rating_design <- function(n_examinees, n_raters, criteria,
                                 raters_per_examinee = 2L,
                                 max_essays_per_rater = NULL,
                                 budget = NULL, connected = TRUE) {
  for (arg in c('n_examinees', 'n_raters', 'raters_per_examinee')) {
    value <- get(arg, inherits = FALSE)
    if (!whole_number(value) || value < 1 || value > .Machine$integer.max) {
      stop('`', arg, '` must be a positive whole number.', call. = FALSE)
    }
  }
  if (!is.character(criteria) || !is.null(dim(criteria)) || !length(criteria) ||
      anyNA(criteria) || any(!nzchar(trimws(criteria))) || anyDuplicated(trimws(criteria))) {
    stop('`criteria` must contain unique, nonblank character IDs.', call. = FALSE)
  }
  criteria <- trimws(criteria)
  if (!is.logical(connected) || length(connected) != 1L || is.na(connected)) {
    stop('`connected` must be TRUE or FALSE.', call. = FALSE)
  }
  for (arg in c('max_essays_per_rater', 'budget')) {
    value <- get(arg, inherits = FALSE)
    if (!is.null(value) && (!whole_number(value) || value < 0)) {
      stop('`', arg, '` must be a nonnegative whole number or NULL.', call. = FALSE)
    }
  }
  n_examinees <- as.integer(n_examinees)
  n_raters <- as.integer(n_raters)
  k <- as.integer(raters_per_examinee)
  if (k > n_raters) stop('Not enough distinct raters per examinee.', call. = FALSE)
  assignments <- as.double(n_examinees) * k
  cells <- assignments * length(criteria)
  if (assignments < n_raters) {
    stop('There are too few assignments to use every requested rater.', call. = FALSE)
  }
  if (!is.null(max_essays_per_rater) &&
      ceiling(assignments / n_raters) > max_essays_per_rater) {
    stop('The rater workload limit cannot accommodate the requested assignments.', call. = FALSE)
  }
  if (!is.null(budget) && cells > budget) {
    stop('The rating-cell budget cannot accommodate the requested assignments.', call. = FALSE)
  }
  if (connected && as.double(n_examinees) * (k - 1) < n_raters - 1) {
    stop('Too few shared assignments to connect all requested raters.', call. = FALSE)
  }
  if (cells > .Machine$integer.max ||
      as.double(n_examinees) + n_raters > .Machine$integer.max) {
    stop('The requested rating table exceeds the supported row count.', call. = FALSE)
  }
  person <- rep(seq_len(n_examinees), each = k)
  rater <- (seq_len(assignments) - 1L) %% n_raters + 1L
  if (connected) {
    graph <- assignment_forest(person, rater, n_examinees, n_raters)
    components <- match(graph$component[person], unique(graph$component[person]))
    first_edges <- match(seq_len(max(components)), components)
    cycles <- split(graph$cycle_edges,
                    factor(components[graph$cycle_edges], levels = seq_along(first_edges)))
    order <- order(lengths(cycles), decreasing = TRUE)
    spare <- cycles[[order[1L]]]
    for (component in order[-1L]) {
      if (!length(spare)) stop('Unable to connect the assignment graph.', call. = FALSE)
      i <- spare[length(spare)]
      j <- first_edges[component]
      # A spare edge and the new component's tree edge join the two trees
      # without changing degrees. Unused spare edges remain redundant.
      rater[c(i, j)] <- rater[c(j, i)]
      spare <- c(spare[-length(spare)], cycles[[component]])
    }
  }
  pair <- rep(seq_along(person), each = length(criteria))
  data.frame(Person = paste0('p', person[pair]), Rater = paste0('r', rater[pair]),
             Criterion = rep(criteria, times = assignments), stringsAsFactors = FALSE)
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

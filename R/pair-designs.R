# Activity labels can be reused. The experimental unit is the speaker for
# individual work and the fixed pair for a conversation.
pair_workload <- function(records, stage, raters, caps) {
  observed <- stage == "Observed"
  x <- records[if (observed) records$Status == "rated" else records$Status != "planned_gap", ]
  if (observed) x$Rater <- x$ActualRater
  unit <- ifelse(x$Task == "shared", x$Group, x$Person)
  visits <- unique(data.frame(Rater = x$Rater, Task = x$Task, Unit = unit))
  count <- function(ids) tabulate(match(ids, raters), length(raters))
  n <- count(visits$Rater)
  data.frame(Stage = stage, Rater = raters, RatingCells = count(x$Rater),
             Assignments = n, Capacity = caps, WithinCapacity = n <= caps)
}

compare_pair_designs <- function(plans, observed = NULL, rating_min = 0L, rating_max = NULL,
                                 budget = NULL, rater_capacity = NULL) {
  check_list <- function(x) {
    is.list(x) && !is.data.frame(x) && length(x) && !is.null(names(x)) &&
      !anyNA(names(x)) && all(nzchar(trimws(names(x)))) && !anyDuplicated(names(x)) &&
      all(vapply(x, is.data.frame, logical(1)))
  }
  if (!check_list(plans)) stop("Supply uniquely named schedules in a list.", call. = FALSE)
  if (!is.null(observed) && (!check_list(observed) || !all(names(observed) %in% names(plans))))
    stop("Name each observed table after its planned design.", call. = FALSE)
  if (!is.null(budget) && (!whole_number(budget) || budget < 0))
    stop("Supply a nonnegative whole-number rating budget.", call. = FALSE)
  audits <- lapply(names(plans), function(id) {
    mfrmr::check_mfrm_connectivity(data = observed[[id]], pair_plan = plans[[id]],
                                   rating_min = rating_min, rating_max = rating_max)
  })
  names(audits) <- names(plans)
  ids <- function(x) unique(c(x$records$Rater, stats::na.omit(x$records$ActualRater)))
  raters <- unique(unlist(lapply(audits, ids), use.names = FALSE))
  caps <- stats::setNames(rep(NA_real_, length(raters)), raters)
  if (!is.null(rater_capacity)) {
    if (is.null(names(rater_capacity)))
      stop("Name capacities by rater ID and include any substitutions.", call. = FALSE)
    caps[] <- assignment_capacity(rater_capacity, raters, .Machine$integer.max, minimum = 0L)
  }
  collect <- function(f) {
    out <- do.call(rbind, lapply(names(audits), function(id) data.frame(Design = id, f(audits[[id]]))))
    rownames(out) <- NULL
    out
  }
  workload <- collect(function(x) {
    r <- ids(x)
    stages <- c("Planned", if (!is.null(x$observed)) "Observed")
    do.call(rbind, lapply(stages, function(stage) pair_workload(x$records, stage, r, unname(caps[r]))))
  })
  costs <- collect(function(x) {
    z <- x$records
    has_data <- !is.null(x$observed)
    n <- sum(z$Status != "planned_gap")
    data.frame(Persons = length(unique(z$Person)), Pairs = length(unique(z$Group)),
      Conversations = length(unique(z$Group[z$Task == "shared" & z$Status != "planned_gap"])),
      RatingCells = n, PlannedGaps = sum(z$Status == "planned_gap"),
      WithinBudget = if (is.null(budget)) NA else n <= budget,
      Rated = if (has_data) sum(z$Status == "rated") else NA_integer_,
      MissingRecords = if (has_data) sum(z$Status == "missing_record") else NA_integer_,
      MissingScores = if (has_data) sum(z$Status == "missing_score") else NA_integer_,
      Reassigned = if (has_data) sum(z$Reassigned) else NA_integer_)
  })
  planned <- workload[workload$Stage == "Planned", ]
  costs$Assignments <- vapply(costs$Design, function(id) sum(planned$Assignments[planned$Design == id]), 0L)
  costs$WithinCapacity <- vapply(costs$Design, function(id) all(planned$WithinCapacity[planned$Design == id]), NA)
  list(costs = costs, workload = workload, comparisons = collect(as.data.frame),
       rotation = collect(function(x) as.data.frame(x, component = "rotation")),
       plans = plans, audits = audits, budget = budget)
}

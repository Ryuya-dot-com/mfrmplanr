create_candidate_grid <- function(n_examinees, n_raters, criteria = NULL,
                                  extra_facets = NULL,
                                  topology = c("spiral", "balanced", "anchor", "panel_share", "crossed"),
                                  raters_per_examinee = 2L,
                                  anchor_examinees = 6L,
                                  budget = NULL,
                                  max_essays_per_rater = NULL,
                                  connected = NULL,
                                  network = TRUE,
                                  rater_panels = NULL, person_anchors = NULL, rater_contrasts = NULL) {
  topology <- unique(match.arg(topology, several.ok = TRUE))
  check_pos_vec <- function(x, nm, allow_zero = FALSE) {
    if (!is.numeric(x) || !is.null(dim(x)) || !length(x) || any(!is.finite(x)) ||
        any(x != trunc(x)) || any(if (allow_zero) x < 0 else x < 1)) {
      stop("`", nm, "` must contain ", if (allow_zero) "nonnegative" else "positive",
           " whole numbers.", call. = FALSE)
    }
    unique(as.integer(x))
  }
  p_vals <- check_pos_vec(n_examinees, "n_examinees")
  r_vals <- check_pos_vec(n_raters, "n_raters")
  k_vals <- check_pos_vec(raters_per_examinee, "raters_per_examinee")
  a_vals <- check_pos_vec(anchor_examinees, "anchor_examinees", allow_zero = TRUE)

  if (!is.null(connected) && (!is.logical(connected) || length(connected) != 1L || is.na(connected)))
    stop("`connected` must be TRUE, FALSE or NULL.", call. = FALSE)
  excluded <- list()
  rows <- list()
  designs <- list()
  for (tp in topology) {
    if (tp == "crossed") {
      combos <- expand.grid(P = p_vals, R = r_vals, K = NA_integer_, A = NA_integer_,
                            KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    } else if (tp %in% c("anchor", "panel_share")) {
      combos <- expand.grid(P = p_vals, R = r_vals, K = k_vals, A = a_vals,
                            KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    } else {
      combos <- expand.grid(P = p_vals, R = r_vals, K = k_vals, A = NA_integer_,
                            KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    }
    for (i in seq_len(nrow(combos))) {
      p_i <- combos$P[i]
      r_i <- combos$R[i]
      k_i <- if (tp == "crossed") r_i else combos$K[i]
      a_i <- if (tp %in% c("anchor", "panel_share")) combos$A[i] else NA_integer_
      conn_i <- if (!is.null(connected)) isTRUE(connected) else {
        if (tp == "anchor") (r_i == 1L || a_i > 0L) else
        if (tp == "panel_share") (r_i >= 2L && a_i > 0L && k_i >= 2L && as.double(p_i) * (k_i - 1L) >= r_i - 1L) else
          (k_i >= 2L && as.double(p_i) * (k_i - 1L) >= r_i - 1L)
      }
      label <- switch(
        tp,
        crossed = sprintf("P%d_R%d_crossed", p_i, r_i),
        anchor = sprintf("P%d_R%d_anchor%d_m%d", p_i, r_i, a_i, k_i),
        panel_share = sprintf("P%d_R%d_share%d_m%d", p_i, r_i, a_i, k_i),
        sprintf("P%d_R%d_%s%d", p_i, r_i, tp, k_i)
      )
      d <- tryCatch(create_rating_design(
        n_examinees = p_i,
        n_raters = r_i,
        criteria = criteria,
        raters_per_examinee = k_i,
        max_essays_per_rater = NULL,
        budget = NULL,
        connected = conn_i,
        extra_facets = extra_facets,
        topology = tp,
        anchor_examinees = if (tp %in% c("anchor", "panel_share")) a_i else NULL
      ), error = identity)
      if (inherits(d, "error")) {
        excluded[[label]] <- data.frame(Design = label, Examinees = p_i, Raters = r_i,
          Topology = tp, RatersPerExaminee = k_i, AnchorExaminees = a_i, Reason = conditionMessage(d))
        next
      }
      designs[[label]] <- d
      rows[[length(rows) + 1L]] <- data.frame(
        Design = label,
        Examinees = p_i,
        Raters = r_i,
        Topology = tp,
        RatersPerExaminee = k_i,
        AnchorExaminees = a_i,
        ConnectedRequested = conn_i,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(designs)) stop("No candidate was built. ", excluded[[1L]]$Reason, call. = FALSE)
  if (length(excluded)) warning("Skipped candidate combinations. See excluded_grid.", call. = FALSE)
  comp <- compare_rating_designs(
    designs,
    budget = budget,
    max_essays_per_rater = max_essays_per_rater,
    allow_varying_people = length(unique(p_vals)) > 1L,
    network = network,
    rater_panels = rater_panels, person_anchors = person_anchors, rater_contrasts = rater_contrasts
  )
  comp$excluded_grid <- do.call(rbind, unname(excluded))
  comp$grid_spec <- do.call(rbind, rows)
  comp
}

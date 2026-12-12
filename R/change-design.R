audit_change_design <- function(design, rows = NULL) {
  if (!inherits(design, "mfrm_change_design"))
    stop("Supply a design from mfrmr::mfrm_change_design().", call. = FALSE)
  data <- design$data
  if (is.null(rows)) rows <- list(planned = rep(TRUE, nrow(data)))
  if (is.logical(rows)) rows <- list(selected = rows)
  if (!is.list(rows) || !length(rows) || is.null(names(rows)) || anyNA(names(rows)) ||
      any(!nzchar(names(rows))) || anyDuplicated(names(rows)))
    stop("Use a logical row mask or a uniquely named list of masks.", call. = FALSE)
  w <- design$contrasts
  result <- lapply(names(rows), function(s) {
    keep <- rows[[s]]
    if (!is.logical(keep) || length(keep) != nrow(data) || !is.null(dim(keep)) || anyNA(keep))
      stop("Each mask must select rows from the original design without missing values.", call. = FALSE)
    cells <- unique(data.frame(Person = data$ChangeReference[keep], Rater = data$ChangeTarget[keep]))
    observed <- vapply(w, function(x) all(names(x) %in% cells$Rater), logical(1))
    tab <- data.frame(Scenario = s, Rows = sum(keep), Pairs = nrow(cells),
                      Contrast = names(w), Estimable = FALSE, Status = "unobserved_contrast_level")
    if (any(observed)) {
      audit <- audit_rating_design(cells, network = FALSE)
      targets <- benchmark_design_audit(cells, audit, NULL, w[observed], NULL)$contrasts
      tab$Estimable[observed] <- targets$GraphEstimable[match(tab$Contrast[observed], targets$Contrast)]
      tab$Status[observed] <- ifelse(tab$Estimable[observed], "estimable", "unidentified_contrast")
    }
    tab
  })
  do.call(rbind, result)
}

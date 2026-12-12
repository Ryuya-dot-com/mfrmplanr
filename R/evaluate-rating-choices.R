# Keep selection outside this function so evaluation outcomes cannot determine a choice.
evaluate_rating_choices <- function(choices, truth, loss_threshold, reasons = NULL) {
  valid_ids <- function(x) length(x) > 0L && !anyNA(x) && !anyDuplicated(x) && all(nzchar(trimws(x)))
  labelled <- function(x) is.matrix(x) && valid_ids(rownames(x)) && valid_ids(colnames(x))
  if (!labelled(choices) || !is.character(choices))
    stop("Supply a character matrix of choices with unique trial and rule names.", call. = FALSE)
  if (!labelled(truth) || !is.numeric(truth) || any(!is.finite(truth) | abs(truth) > 1) ||
      !setequal(rownames(choices), rownames(truth)))
    stop("Supply finite true error reductions in [-1, 1] for the same trials and named plans.", call. = FALSE)
  if (!is.numeric(loss_threshold) || length(loss_threshold) != 1L ||
      !is.finite(loss_threshold) || loss_threshold < 0 || loss_threshold > 2)
    stop("Use a loss_threshold in [0, 2] on the probability scale.", call. = FALSE)
  if (any(!is.na(choices) & !choices %in% colnames(truth)))
    stop("Every selected plan must occur in the truth matrix.", call. = FALSE)
  if (!is.null(reasons) && (!is.character(reasons) || !identical(dimnames(reasons), dimnames(choices)) ||
      !is.matrix(reasons) || any(!is.na(choices) & !is.na(reasons) & nzchar(trimws(reasons)))))
    stop("Supply reasons with the same dimensions and names as choices, only for missing choices.", call. = FALSE)

  n <- nrow(choices)
  trial <- rownames(choices)
  rule <- colnames(choices)
  truth <- truth[trial, , drop = FALSE]
  best <- do.call(pmax, unname(as.list(as.data.frame(truth))))
  pick <- as.vector(choices)
  selected <- !is.na(pick)
  why <- if (is.null(reasons)) rep(NA_character_, length(pick)) else trimws(as.vector(reasons))
  why[!selected & (is.na(why) | !nzchar(why))] <- "unspecified"
  why[selected] <- NA_character_
  gain <- truth[cbind(rep(seq_len(n), length(rule)), match(pick, colnames(truth)))]
  rows <- data.frame(Trial = rep(trial, length(rule)), Rule = rep(rule, each = n),
                     Choice = pick, Reason = why, Best = rep(best, length(rule)),
                     Gain = gain, Loss = best - gain, stringsAsFactors = FALSE, row.names = NULL)
  loss <- matrix(rows$Loss, nrow = n)
  avg <- function(x) if (length(x)) mean(x) else NA_real_
  se <- function(x) if (length(x) > 1L) stats::sd(x) / sqrt(length(x)) else NA_real_
  totals <- do.call(rbind, lapply(seq_along(rule), function(i) {
    l <- loss[, i]
    ok <- is.finite(l)
    g <- gain[(i - 1L) * n + which(ok)]
    x <- l[ok]
    data.frame(Rule = rule[i], Trials = n, Selected = length(x), Withheld = sum(!ok),
       SelectionRate = mean(ok), SelectionMCSE = se(ok), MeanGain = avg(g),
       MeanLoss = avg(x), LossMCSE = se(x),
       LossP95 = if (length(x)) unname(stats::quantile(x, .95, type = 1)) else NA_real_,
       LargeLoss = sum(x > loss_threshold), LargeLossRate = avg(x > loss_threshold),
       LargeLossMCSE = se(x > loss_threshold), Worse = sum(g < 0),
       WorseRate = avg(g < 0), WorseMCSE = se(g < 0))
  }))
  pairs <- if (length(rule) > 1L) {
    do.call(rbind, lapply(utils::combn(seq_along(rule), 2L, simplify = FALSE), function(ij) {
      a <- loss[, ij[1L]]
      b <- loss[, ij[2L]]
      first <- is.finite(a)
      second <- is.finite(b)
      both <- first & second
      delta <- a[both] - b[both]
      data.frame(RuleA = rule[ij[1L]], RuleB = rule[ij[2L]], Trials = n, Both = sum(both),
        OnlyA = sum(first & !second), OnlyB = sum(!first & second), Neither = sum(!first & !second),
        MeanLossDifference = avg(delta), MCSE = se(delta))
    }))
  }
  list(summary = totals, paired = pairs, trials = rows, loss_threshold = loss_threshold)
}

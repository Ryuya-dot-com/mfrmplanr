library(mfrmplanr)
if (requireNamespace("ggplot2", quietly = TRUE)) {
  # Replay a mixed design, a skipped design and a design returning every interval.
  rows <- data.frame(
    Design = rep(c("mixed", "skipped", "all"), each = 4L),
    Replicate = rep(1:4, 3L), Contrast = "B_minus_A", Level = 0.90, Truth = 0,
    Lower = c(-1, 1, NA, NA, rep(NA, 4), rep(-1, 4)),
    Upper = c(1, 2, NA, NA, rep(NA, 4), rep(1, 4))
  )
  rows$Attempted <- rows$Design != "skipped"
  rows$Provided <- is.finite(rows$Lower)
  rows$Covered <- rows$Lower <= rows$Truth & rows$Truth <= rows$Upper
  rows$Estimate <- (rows$Lower + rows$Upper) / 2
  sim <- structure(list(contrast_intervals = rows, settings = list(method = "JML")),
                   class = "mfrmplanr_simulation")
  en <- plot(sim, type = "coverage")
  d <- en$data
  stopifnot(identical(d$Label, c("2/4", "0/4", "4/4", "1/2", "0/0", "4/4", "1/4", "0/4", "4/4")),
            identical(d$Value, c(.5, 0, 1, .5, NA_real_, 1, .25, 0, 1)),
            all(d$IntervalBasis == "unrecorded"),
            all(is.na(c(d$Lower[5], d$Upper[5]))),
            d$Upper[2] > 0, d$Lower[3] < 1,
            all(d$Lower[-5] >= 0), all(d$Upper[-5] <= 1))
  ref <- suppressWarnings(stats::prop.test(1, 4, correct = FALSE))$conf.int
  stopifnot(isTRUE(all.equal(c(d$Lower[7], d$Upper[7]), as.numeric(ref))),
            grepl("90%", levels(d$Metric)[2], fixed = TRUE))
  built <- ggplot2::ggplot_build(en)$data
  stopifnot(length(built[[1L]]$xintercept) == 1L, built[[1L]]$xintercept == 0.90,
            nrow(built[[3L]]) == 8L)

  ja <- plot(sim, type = "coverage", language = "ja")
  stopifnot(identical(ja$data$Value, en$data$Value), identical(ja$data$Label, d$Label),
            grepl("\u63d0\u4f9b", levels(ja$data$Metric)[1L]),
            !identical(ja$labels$x, en$labels$x))
  if (requireNamespace("plotly", quietly = TRUE)) {
    w <- plot(sim, type = "coverage", language = "ja", interactive = TRUE)
    displayed <- unlist(lapply(w$x$data, function(trace) trace$text))
    stopifnot(inherits(w, "plotly"), "0/0" %in% displayed)
  }
  zones <- plot(sim, type = "contrasts")
  stopifnot(any(grepl("90%", levels(zones$data$Panel), fixed = TRUE)),
            identical(zones$data, plot(sim, type = "co")$data))
  sim$contrast_intervals <- rows[rows$Design == "skipped", ]
  skipped <- plot(sim, type = "coverage")
  stopifnot(identical(skipped$data$Label, c("0/4", "0/0", "0/4")))
  if (requireNamespace("plotly", quietly = TRUE)) {
    w <- plot(sim, type = "coverage", interactive = TRUE)
    stopifnot(inherits(w, "plotly"))
  }
  sim$contrast_intervals <- rbind(rows, transform(rows, Contrast = "other"))
  stopifnot(inherits(try(plot(sim, type = "coverage"), silent = TRUE), "try-error"),
            inherits(try(plot(sim, type = "coverage", contrast = "absent"), silent = TRUE), "try-error"),
            identical(plot(sim, type = "coverage", contrast = "other")$data$Label, d$Label))

  sim$contrast_intervals <- rows
  sim$contrast_intervals$Covered[1L] <- NA
  missing_truth <- plot(sim, type = "coverage")$data
  stopifnot(identical(missing_truth$Label[c(1, 4, 7)], c("2/4", "?/2", "?/4")),
            all(is.na(missing_truth$Value[c(4, 7)])))
}

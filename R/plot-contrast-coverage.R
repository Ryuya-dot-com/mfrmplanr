plot_contrast_coverage <- function(tb, language, palette, base_size) {
  level <- format(100 * tb$Level[1L], trim = TRUE)
  if (language == "ja") {
    panels <- c("\u533a\u9593\u63d0\u4f9b\u7387", sprintf("\u63d0\u4f9b\u6642\u306e\u88ab\u8986\u7387\n\uff08\u540d\u76ee%s%%\uff09", level), "\u5168\u53cd\u5fa9\u3067\u306e\u88ab\u8986\u7387")
    axis <- "\u5272\u5408\uff08%\uff09\u306895%\u30e2\u30f3\u30c6\u30ab\u30eb\u30ed\u533a\u9593"
    note <- "\u5404\u6b04\u306e\u5206\u6570\u306f\u8a72\u5f53\u56de\u6570\u3068\u5206\u6bcd\u30020/0\u306f\u7b97\u51fa\u4e0d\u80fd\u3002\u7834\u7dda\u306f\u5bfe\u6bd4\u306e\u540d\u76ee\u4fe1\u983c\u6c34\u6e96\u3002\u6a2a\u7dda\u306f\u5404\u5272\u5408\u306e95% Wilson\u533a\u9593\u3002"
  } else {
    panels <- c("Interval provision", sprintf("Coverage when provided\n(nominal %s%%)", level),
                "Coverage over all runs")
    axis <- "Rate (%) with 95% Monte Carlo intervals"
    note <- "Fractions give the count and denominator. 0/0 is undefined. The dashed line marks the nominal contrast interval level. Horizontal bars are 95% Wilson intervals for each rate."
  }
  d <- tb[rep(seq_len(nrow(tb)), times = 3L), c("Design", "Contrast", "Level", "IntervalBasis")]
  d$Metric <- factor(rep(panels, each = nrow(tb)), levels = panels)
  d$Design <- factor(d$Design, levels = rev(as.character(tb$Design)))
  d$Numerator <- c(tb$Provided, tb$Covered, tb$Covered)
  d$Denominator <- c(tb$Planned, tb$Provided, tb$Planned)
  d$Label <- paste0(ifelse(is.na(d$Numerator), "?", d$Numerator), "/", d$Denominator)
  d$Value <- d$Lower <- d$Upper <- NA_real_
  ok <- d$Denominator > 0 & !is.na(d$Numerator)
  n <- d$Denominator[ok]
  p <- d$Numerator[ok] / n
  z <- stats::qnorm(0.975)
  centre <- (n * p + z^2 / 2) / (n + z^2)
  half <- z * sqrt(n * p * (1 - p) + z^2 / 4) / (n + z^2)
  d$Value[ok] <- p
  d$Lower[ok] <- ifelse(p == 0, 0, centre - half)
  d$Upper[ok] <- ifelse(p == 1, 1, centre + half)

  colour <- mfrmplanr_palette(1L, palette)
  bounds <- d[ok, , drop = FALSE]
  ref <- unique(d[d$Metric == panels[2L], c("Metric", "Level")])
  g <- ggplot2::ggplot(d, ggplot2::aes(y = Design)) +
    ggplot2::facet_wrap(~ Metric, nrow = 1L) +
    ggplot2::geom_vline(data = ref, ggplot2::aes(xintercept = Level),
                        linetype = "dashed", colour = "grey45") +
    ggplot2::geom_segment(data = bounds, ggplot2::aes(x = Lower, xend = Upper, yend = Design),
                          colour = colour, linewidth = 0.9) +
    ggplot2::geom_point(data = bounds, ggplot2::aes(x = Value), colour = colour, size = 2) +
    ggplot2::geom_text(ggplot2::aes(label = Label), x = 1.1, hjust = 0, size = base_size / 3.3) +
    ggplot2::scale_x_continuous(limits = c(-0.04, 1.55), breaks = c(0, 0.5, 1),
                                labels = c("0", "50", "100")) +
    ggplot2::labs(x = axis, y = as.character(tb$Contrast[1L])) +
    ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  attr(g, "mfrmplanr_summary") <- tb
  attr(g, "mfrmplanr_notes") <- note
  attr(g, "mfrm_notes") <- note
  g
}

utils::globalVariables("Level")

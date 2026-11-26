library(mfrmplanr)
stopifnot(identical(eval(formals(simulate_rating_designs)$model), c("RSM", "PCM")),
          !any(c("discrimination", "slope_type", "slope_reference") %in%
                 names(formals(simulate_rating_designs))))
comparison <- compare_rating_designs(list(full = expand.grid(
  Person = c("p1", "p2"), Rater = c("r1", "r2"), Criterion = c("A", "B"))))
for (model in c("GMFRM", "GPCM")) {
  error <- tryCatch(simulate_rating_designs(comparison, model = model), error = identity)
  stopifnot(inherits(error, "error"), grepl("RSM", conditionMessage(error)),
            grepl("PCM", conditionMessage(error)))
}

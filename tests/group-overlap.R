library(mfrmplanr)

roster <- data.frame(Person = c("01", "1", "03", "04", "05", "06"),
                     Group = factor(c("A", "B", "A", "B", "C", "A")))
pairs <- data.frame(Person = rep(roster$Person, c(2,2,2,2,1,1)),
                    Rater = c("r1","r2", "r1","r2", "r1","r3", "r1","r3", "r4","r5"))
full <- merge(pairs, data.frame(Criterion = c("a", "b")), by = NULL)
partial <- subset(full, !(Person == "04" & Rater == "r1" & Criterion == "b"))
designs <- compare_rating_designs(list(full = full, partial = partial), network = FALSE)
audit <- function(x, groups = roster) audit_group_overlap(x, groups, "A", "B")
result <- audit(designs)
x <- subset(result$by_rater, Design == "partial")
stopifnot(identical(x$Status, c("some_have_counterpart","all_have_counterpart","no_common_plan",
                                "neither_group","one_group_only")),
          identical(x$PersonsRef, c(2L,1L,1L,0L,1L)),
          identical(x$PersonsFocal, c(2L,1L,1L,0L,0L)),
          identical(x$ObsRef, c(4L,2L,2L,0L,2L)),
          identical(x$ObsFocal, c(3L,2L,2L,0L,0L)),
          identical(x$SharedPlans, c(1L,1L,0L,0L,0L)),
          all(x$WithCounterpartRef == x$WithCounterpartFocal),
          identical(x$WithCounterpartRef, c(1L,1L,0L,0L,0L)),
          result$by_rater$SharedPlans[1] == 2L, all(nzchar(x$NextCheck)),
          nrow(result$shared) == 8L, all(result$shared$SharedPersons == 1L),
          all(result$shared$Rater1 == "r1"), !any(result$shared$Group == "C"))

# Renaming and reversing rows cannot alter which complete plans coincide.
renamed <- setNames(rev(roster$Person), roster$Person)
permute <- function(d) {
  d$Person <- renamed[d$Person]
  d[rev(seq_len(nrow(d))), rev(names(d))]
}
reordered <- compare_rating_designs(lapply(designs$designs, permute), network = FALSE)
path <- tempfile(fileext = ".rds")
saveRDS(designs, path)
stopifnot(identical(audit(reordered, permute(roster)), result),
          identical(audit(readRDS(path)), result))
reverse <- audit_group_overlap(designs, roster, "B", "A")
stopifnot(identical(reverse$by_rater$ObsRef, result$by_rater$ObsFocal),
          identical(reverse$by_rater$Status, result$by_rater$Status))
# More groups than the selected pair, no criteria, no co-raters, empty groups.
single <- compare_rating_designs(list(only = data.frame(Person = "05", Rater = "r1")))
stopifnot(!nrow(audit(single)$shared), audit(single)$by_rater$Status == "neither_group")
tiny <- compare_rating_designs(list(one = data.frame(Person = c("01","1"), Rater = "r1")))
stopifnot(!nrow(audit(tiny)$shared), audit(tiny)$by_rater$SharedPlans == 1L)
three <- audit_group_overlap(designs, roster, "A", "C")$by_rater
stopifnot(all(three$WithCounterpartFocal == 0), sum(three$PersonsFocal) == 2L)
# Equal numbers of criteria and co-raters can conceal different tasks.
tasks <- data.frame(Person = c("01","1"), Rater = "r",
                    Criterion = c("a b","a"), Task = c("c","b c"))
stopifnot(audit(compare_rating_designs(list(tasks = tasks)))$by_rater$Status == "no_common_plan")
# One person can have more than one counterpart. Each counts once.
many <- expand.grid(Person = roster$Person[1:3], Rater = c("r1","r2","r3"))
out <- audit(compare_rating_designs(list(many = many)))
stopifnot(all(out$by_rater$WithCounterpartRef == 2), all(out$by_rater$WithCounterpartFocal == 1),
          all(out$by_rater$Status == "all_have_counterpart"),
          nrow(out$shared) == 6, all(out$shared$SharedPersons == ifelse(out$shared$Group == "A", 2, 1)))

fails <- function(expr, pattern) {
  err <- tryCatch(expr, error = identity)
  stopifnot(inherits(err, "error"), grepl(pattern, conditionMessage(err), fixed = TRUE))
}
fails(audit(designs, roster[-1, ]), "Missing group assignment")
fails(audit(designs, rbind(roster, data.frame(Person = " 01 ", Group = "B"))), "one row")
fails(audit(designs, transform(roster, Group = NA)), "nonmissing")
fails(audit(designs, transform(roster, Group = "  ")), "blank")
fails(audit_group_overlap(designs, roster, "A", "A"), "distinct")
fails(audit_group_overlap(designs, roster, "B", "missing"), "distinct")
fails(audit_group_overlap(designs, roster), "reference")
fails(audit(compare_rating_designs(list(wrong = merge(full, roster)))), "Remove Group")

# Independent check for sparse rosters with recurring multi-facet plans.
set.seed(4410)
for (trial in 1:100) {
  ids <- sprintf("P%03d", 1:30)
  roster <- data.frame(Person = ids, Group = sample(c("A","B","C"), 30, TRUE))
  pool <- expand.grid(Rater = paste0("r", 1:5), Criterion = c("a","b"), Task = c("x","y"))
  menus <- replicate(7, sample(nrow(pool), sample(1:6, 1)), simplify = FALSE)
  assigned <- sample(7, 30, TRUE)
  d <- do.call(rbind, lapply(seq_along(ids), function(j)
    data.frame(Person = ids[j], pool[menus[[assigned[j]]], ])))
  check <- function(z) audit_group_overlap(compare_rating_designs(list(sparse = z), network = FALSE),
                                            roster, "A", "B")
  x <- check(d)
  stopifnot(identical(x, check(d[sample(nrow(d)), ])))
  # The audit lists raters assigned in this design, excluding unused factor levels.
  ref <- xtabs(~ Person + Rater + Criterion + Task, d, drop.unused.levels = TRUE)
  stopifnot(identical(dimnames(ref)$Rater, x$by_rater$Rater))
  mat <- matrix(ref, length(ids))
  grp <- roster$Group
  for (g in c("A", "B")) {
    suffix <- if (g == "A") "Ref" else "Focal"
    other <- mat[grp != g & grp != "C", , drop = FALSE]
    eligible <- vapply(which(grp == g), function(j)
      any(rowSums(abs(sweep(other, 2, mat[j, ], "-"))) == 0), logical(1))
    counts <- apply(ref[grp == g, , , , drop = FALSE], 1:2, sum)
    stopifnot(all(colSums(counts[eligible, , drop = FALSE] > 0) ==
                  x$by_rater[[paste0("WithCounterpart", suffix)]]))
    truth <- crossprod(counts > 0)
    links <- x$shared[x$shared$Group == g, ]
    stopifnot(nrow(links) == sum(truth[upper.tri(truth)] > 0),
              all(truth[cbind(links$Rater1, links$Rater2)] == links$SharedPersons))
  }
}

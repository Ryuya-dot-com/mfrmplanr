# mfrmplanr

`mfrmplanr` is a planned R package for comparing rating assignments before
collecting scores. When the numbers of examinees, raters, and rubric criteria
are fixed, the planner will help compare ways of allocating each rater's
limited scoring time.

A comparison will start with candidate assignment tables, the scoring budget,
and the comparisons or decisions the ratings must support. For example, two
assignments with the same workload can place shared examinees differently
across a fixed panel of raters. The planned workflow will check whether the
assignments support the intended comparisons, then use simulated ordinal
ratings to compare precision and the frequency of usable estimates under
stated assumptions. Results will include the number of planned and usable
replicates and Monte Carlo uncertainty.

The selected assignment should also serve as the expected design when checking
collected ratings with `mfrmr`. Simulation fits will reuse the public
`mfrmr::mfrm_batch_fit()` interface where supported. `tidymfrm` handles the
analysis workflow and reporting for collected ratings. The initial planning
scope is a fixed rater panel with an ordinal rubric. `glmmplanr` addresses
sample-size planning for binary participant-by-item designs.

Development status is design only.

library(mfrmplanr)
if(requireNamespace('mfrmr',quietly=TRUE)&&utils::packageVersion('mfrmr')>='0.3.2') {
 d<-create_rating_design(30,3,c('A','B'),2)
 a<-list(comparison=compare_rating_designs(list(test=d)),thresholds=c(-1,0,1),
   rater_severity=c(r1=-.3,r2=0,r3=.3),criterion_difficulty=c(A=-.2,B=.2),nsim=2L,seed=733)
 x<-do.call(simulate_rating_designs,a);a$keep_diagnostics<-TRUE;y<-do.call(simulate_rating_designs,a)
 stopifnot(identical(x$replicates,y$replicates),is.null(x$diagnostics),
   nrow(y$diagnostics$measures)==2*(30+3+2),nrow(y$diagnostics$reliability)==6,
   all(y$diagnostics$measures$Status=='computed'),all(y$diagnostics$measures$InferenceReady))
 r<-y$diagnostics$reliability
 stopifnot(max(abs(r$RealReliability-r$RealSeparation^2/(1+r$RealSeparation^2)))<1e-12,
   max(abs(r$Strata-(4*r$RealSeparation+1)/3))<1e-12)
 # Independent variance decompositions and valid-level counts.
 for(i in seq_len(nrow(r))) {
   m<-y$diagnostics$measures;m<-m[m$Replicate==r$Replicate[i]&m$Facet==r$Facet[i],]
   ok<-is.finite(m$Estimate)&is.finite(m$ModelSE)&m$ModelSE>0
   v<-var(m$Estimate[ok]);e<-mean(m$ModelSE[ok]^2)
   expected<-if(r$Facet[i]=='Person') v/(v+e) else max(0,v-e)/v
   stopifnot(abs(r$ModelReliability[i]-expected)<1e-12,r$ModelValidLevels[i]==sum(ok))
 }
 file<-tempfile();saveRDS(y,file);stopifnot(identical(readRDS(file)$diagnostics,y$diagnostics));unlink(file)
 a$cell_missing<-1;z<-do.call(simulate_rating_designs,a)
 stopifnot(all(z$diagnostics$measures$Status=='no_observed_ratings'),
   all(is.na(z$diagnostics$measures$Infit)),nrow(z$diagnostics$measures)==70)
 zero <- summary(z,type="diagnostics")
 stopifnot(all(zero$EvaluatedValues == 0), all(is.na(zero$Mean)), all(is.na(zero$OutsideRate)))
 mixed <- y
 # A missing value, an ineligible replication, and an old object without posterior fit.
 g <- mixed$diagnostics$measures
 ix <- which(g$Facet == "Rater" & g$Replicate == 1)
 g$Infit[ix] <- c(.7, 1.31, NA)
 g$InferenceReady[g$Replicate == 2] <- FALSE
 g$PostInfit <- NULL
 mixed$diagnostics$measures <- g
 tab <- subset(summary(mixed,type="diagnostics"),Facet=="Rater" & Metric=="Infit")
 stopifnot(tab$PlannedValues==6, tab$EvaluatedValues==2, tab$EvaluatedReplicates==1,
           tab$Below==0,tab$Above==1,tab$OutsideRate==.5,is.na(tab$MCSE))
 old <- subset(summary(mixed,type="diagnostics",fit_basis="posterior"),Metric=="PostInfit")
 stopifnot(all(old$EvaluatedValues==0),all(is.na(old$Mean)))
 # A panel is positive as soon as a crossing is known; otherwise gaps matter.
 g$Outfit[ix] <- c(.7, 1.3, 1)
 mixed$diagnostics$measures <- g
 bands <- list(c(.7, 1.3), c(.5, 1.5))
 screen <- summary(mixed, type = "fit_screen", rater = g$Level[ix[1]], mnsq_range = bands)
 family <- subset(screen, Scope == "any_rater" & Metric == "Either" & Direction == "outside")
 stopifnot(identical(family$Evaluable, c(1L, 0L)), identical(family$Flagged, c(1L, 0L)),
           identical(family$Planned, c(2L, 2L)), identical(family$FlaggedPerPlanned, c(.5, 0)),
           family$ConditionalRate[1] == 1, is.na(family$ConditionalRate[2]), all(is.na(family$MCSE)))
 target <- subset(screen, Scope == "target_rater" & Metric == "Either" & Direction == "outside")
 stopifnot(all(target$Evaluable == 1L), all(target$ConditionalRate == 0))
 stopifnot(all(subset(screen, Scope == "any_rater" & Metric == "Either" & Direction == "below")$Evaluable == 0))
 all_bands <- summary(mixed, type = "diagnostics", mnsq_range = c(bands, bands))
 stopifnot(!anyDuplicated(all_bands[c("Design", "Facet", "Metric", "LowerLimit", "UpperLimit")]),
           all(sort(unique(na.omit(all_bands$LowerLimit))) == c(.5, .7)))
 old_screen <- summary(mixed, type = "fit_screen", fit_basis = "posterior")
 stopifnot(all(old_screen$Evaluable[old_screen$Metric == "Infit"] == 0L))
 # Custom design and facet labels can contain identical punctuation.
 dotted <- y
 for (part in names(dotted$diagnostics)) {
   original <- subset(y$diagnostics[[part]], Facet == "Rater")
   dotted$diagnostics[[part]] <- rbind(transform(original, Design = "a.b", Facet = "c"),
                                       transform(original, Design = "a", Facet = "b.c"))
 }
 by_design <- subset(summary(dotted, type="diagnostics"), Metric=="Infit")
 stopifnot(nrow(by_design)==2, all(by_design$PlannedValues==6))
 # Extraction preserves missing planned levels.
 f<-mfrmr::fit_mfrm(transform(mfrmr::load_mfrmr_data('example_core')),person='Person',facets=c('Rater','Criterion'),score='Score')
 actual<-mfrmr::diagnose_mfrm(f, fit_method="plugin")
 design<-f$encoding$retained_data[c('Person','Rater','Criterion')]
 extra<-design[1,];extra$Person<-'unobserved_person';design<-rbind(design,extra)
 z<-mfrmplanr:::simulation_diagnostics(f,design,'test',1L,'ready')
 stopifnot(z$measures$Status[z$measures$Level=='unobserved_person']=='level_unavailable')
 for(facet in c('Person','Rater','Criterion')) {
   m<-z$measures[z$measures$Facet==facet,];ref<-actual$measures[actual$measures$Facet==facet,]
   j <- match(ref$Level,m$Level)
   for (measure in c("Infit", "Outfit", "PostInfit", "PostOutfit")) {
     expected <- ref[[paste0(measure, "MnSq")]]
     if (is.null(expected)) expected <- ref[[measure]]
     stopifnot(isTRUE(all.equal(m[[measure]][j], expected)))
   }
   direct <- mfrmr::fair_average_table(f)$raw_by_facet[[facet]]
   k <- match(direct$Level, m$Level)
   stopifnot(isTRUE(all.equal(m$FairM[k], direct$FairM)), isTRUE(all.equal(m$FairZ[k], direct$FairZ)))
 }
}

# Refit each draw and request both diagnostic methods independently.
s <- y
for (i in 1:2) {
  f <- fit_design_replicate(s, "test", i)
  plug <- mfrmr::diagnose_mfrm(f, fit_method = "plugin")$measures
  post <- mfrmr::diagnose_mfrm(f, fit_method = "posterior")$measures
  stored <- subset(s$diagnostics$measures, Replicate == i)
  key <- function(x) paste(x$Facet, x$Level)
  plug <- plug[match(key(stored), key(plug)), ]
  post <- post[match(key(stored), key(post)), ]
  for (metric in c("Infit", "Outfit", "InfitZSTD", "OutfitZSTD")) {
    col <- if (endsWith(metric, "ZSTD")) metric else paste0(metric, "MnSq")
    stopifnot(isTRUE(all.equal(stored[[metric]], plug[[col]], tolerance = 1e-9)),
              isTRUE(all.equal(stored[[paste0("Post", metric)]], post[[col]], tolerance = 1e-9)))
  }
}
flagged <- function(basis) {
  tab <- summary(s, type = "fit_screen", fit_basis = basis)
  subset(tab, Scope == "any_rater" & Metric == "Either" & Direction == "outside")$Flagged
}
stopifnot(identical(flagged("plugin"), 2L), identical(flagged("posterior"), 0L))

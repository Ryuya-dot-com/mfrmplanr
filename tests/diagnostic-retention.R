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
 # Extraction preserves missing planned levels.
 f<-mfrmr::fit_mfrm(transform(mfrmr::load_mfrmr_data('example_core')),person='Person',facets=c('Rater','Criterion'),score='Score')
 actual<-mfrmr::diagnose_mfrm(f)
 design<-f$encoding$retained_data[c('Person','Rater','Criterion')]
 extra<-design[1,];extra$Person<-'unobserved_person';design<-rbind(design,extra)
 z<-mfrmplanr:::simulation_diagnostics(f,design,'test',1L,'ready')
 stopifnot(z$measures$Status[z$measures$Level=='unobserved_person']=='level_unavailable')
 for(facet in c('Person','Rater','Criterion')) {
   m<-z$measures[z$measures$Facet==facet,];ref<-actual$measures[actual$measures$Facet==facet,]
   stopifnot(isTRUE(all.equal(m$Outfit[match(ref$Level,m$Level)],ref$Outfit)))
 }
}

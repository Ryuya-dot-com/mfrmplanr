# Known-step paired RSM: conditional on A+B=t, the probability for B=b is
# proportional to exp(b*delta - h[b] - h[t-b]), where delta=difficulty(A)-difficulty(B).
meta_grid <- function(steps, spacing, limits) {
  axis <- function(limit, positive = FALSE) {
    n <- ceiling(limit / spacing)
    if (positive) (0:n)*spacing else (-n:n)*spacing
  }
  mu <- axis(limits[1L])
  tau <- axis(limits[2L], TRUE)
  delta <- axis(limits[3L])
  h <- c(0, cumsum(steps))
  m <- length(steps)
  logz <- vapply(0:(2*m), function(total) {
    b <- seq.int(max(0, total-m), min(total, m))
    terms <- sweep(outer(delta, b), 2, h[b+1L]+h[total-b+1L], "-")
    mx <- apply(terms, 1, max)
    mx + log(rowSums(exp(terms-mx)))
  }, numeric(length(delta)))
  list(mu=mu, tau=tau, delta=delta, logz=logz, spacing=spacing)
}

meta_study <- function(design, steps, mu, tau, rater_sd) {
  n <- design$persons
  depth <- design$raters_per_response
  person <- rep(seq_len(n), each=depth)
  rater <- 1L + (person + rep(seq_len(depth), n) - 2L) %% design$raters
  truth <- stats::rnorm(1L, mu, tau)
  baseline <- stats::rnorm(n)[person] - stats::rnorm(design$raters, sd=rater_sd)[rater]
  score <- function(eta) {
    m <- length(steps)
    logits <- sweep(outer(eta, 0:m), 2L, c(0, cumsum(steps)), "-")
    p <- exp(logits - apply(logits, 1L, max))
    u <- stats::runif(length(eta)) * rowSums(p)
    draws <- integer(length(eta))
    cum <- numeric(length(eta))
    for (j in seq_len(m)) {
      cum <- cum + p[, j]
      draws <- draws + as.integer(u >= cum)
    }
    draws
  }
  a <- score(baseline-truth/2)
  b <- score(baseline+truth/2)
  d <- data.frame(Person=rep(person, 2L), Rater=rep(rater, 2L),
                  Criterion=rep(c("A","B"), each=length(a)), Score=c(a,b))
  fit <- tryCatch(mfrmr::fit_mfrm(d, person="Person", facets=c("Rater","Criterion"),
    score="Score", model="RSM", method="JML", rating_min=0L, rating_max=length(steps),
    step_constraints=data.frame(Level="shared", From=seq_along(steps)-1L,
                                To=seq_along(steps), Value=steps-mean(steps)),
    control=list(xtreme=0, jml_penalty="none", maxit=500L, reltol=1e-9)), error=identity)
  estimate <- se <- NA_real_
  converged <- !inherits(fit, "error") && isTRUE(fit$converged)
  status <- if (inherits(fit, "error")) conditionMessage(fit) else fit$readiness$status
  if (!inherits(fit, "error") && isTRUE(fit$readiness$ready)) {
    ad <- tryCatch({
      loc <- fit$facets[fit$facets$Facet=="Criterion", ]
      V <- stats::vcov(fit, facet="Criterion", se_type="model")
      w <- c(A=1,B=-1)
      c(sum(w * loc$Estimate[match(names(w),loc$Level)]),
        sqrt(drop(w %*% V[names(w),names(w)] %*% w)))
    }, error=function(e) c(NA_real_,NA_real_))
    estimate <- ad[1L]
    se <- ad[2L]
    if (!is.finite(estimate) || !is.finite(se) || se<=0) status <- "invalid_JML_estimate_or_SE"
  }
  counts <- tabulate(a+b+1L, 2L*length(steps)+1L)
  data.frame(Truth=truth, Estimate=estimate, SE=se, ADStatus=status, Converged=converged,
             Pairs=length(a), InformativePairs=sum(counts[-c(1L,length(counts))]),
             BTotal=sum(b), as.list(stats::setNames(counts,paste0("t",seq_along(counts)-1L))))
}

# Marginalize the latent contrast separately for each study, then combine the
# selected studies. Endpoint weights implement trapezoidal integration.
meta_posterior <- function(studies, method, g, prior_sd, level) {
  fail <- function(status) list(status=status, mu=rep(NA_real_,3L), tau=rep(NA_real_,3L),
                                study=rep(NA_real_,nrow(studies)))
  ipd <- method=="IPD"
  if (!ipd && any(!is.finite(studies$Estimate) | !is.finite(studies$SE) | studies$SE<=0))
    return(fail("unavailable_study_AD"))
  if (ipd && any(studies$InformativePairs==0)) return(fail("uninformative_study_IPD"))
  mu <- g$mu
  tau <- g$tau
  delta <- g$delta
  k <- nrow(studies)
  joint <- outer(stats::dnorm(mu,sd=prior_sd[1L],log=TRUE),
                 stats::dnorm(tau,sd=prior_sd[2L],log=TRUE), "+")
  conditional <- array(0,c(k,length(mu),length(tau)))
  if (ipd) {
    nt <- as.matrix(studies[paste0("t",seq_len(ncol(g$logz))-1L)])
    ll <- outer(studies$BTotal,delta) - tcrossprod(nt,g$logz)
    # A sharp study likelihood needs a delta grid fine enough to resolve it.
    if (any(apply(ll,1,function(x) sum(x >= max(x)-0.5)) < 3L))
      return(fail("study_grid_resolution"))
    ell <- exp(ll-apply(ll,1L,max))
    ends <- c(1L,length(delta))
    moment <- sweep(ell,2L,delta,"*")
    distance <- outer(delta,mu,"-")
    zero <- match(mu,delta)
    edge <- array(0,c(k,length(mu),length(tau)))
  }
  for (j in seq_along(tau)) {
    t <- tau[j]
    if (ipd) {
      if (t==0) {
        logmass <- ll[,zero,drop=FALSE] - apply(ll,1L,max)
        conditional[,,j] <- rep(mu,each=k)
      } else {
        kernel <- stats::dnorm(distance,sd=t) * g$spacing
        kernel[ends,] <- kernel[ends,] / 2
        mass <- ell %*% kernel
        logmass <- log(mass)
        den <- pmax(mass,.Machine$double.xmin)
        conditional[,,j] <- (moment %*% kernel)/den
        edge[,,j] <- (ell[,ends,drop=FALSE] %*% kernel[ends,,drop=FALSE])/den
      }
    } else {
      v <- studies$SE^2+t^2
      difference <- outer(studies$Estimate,mu,"-")
      logmass <- -0.5*(log(v)+difference^2/v)
      conditional[,,j] <- matrix(mu,k,length(mu),byrow=TRUE) + difference*(t^2/v)
    }
    joint[,j] <- joint[,j] + colSums(logmass)
  }
  if (!any(is.finite(joint))) return(fail("grid_has_no_posterior_mass"))
  density <- exp(joint-max(joint))
  weights <- density
  weights[c(1L,length(mu)),] <- weights[c(1L,length(mu)),]/2
  weights[,c(1L,length(tau))] <- weights[,c(1L,length(tau))]/2
  weights <- weights/sum(weights)
  pm <- rowSums(weights)
  pt <- colSums(weights)
  shrink <- as.vector(matrix(conditional,k) %*% as.vector(weights))
  if (sum(pm[c(1L,length(mu))])+pt[length(tau)] > 0.001 ||
      (ipd && max(matrix(edge,k) %*% as.vector(weights)) > 0.001))
    return(fail("grid_boundary_mass"))
  if (sum(pm >= max(pm)*exp(-0.5)) < 3L ||
      sum(pt >= max(pt)*exp(-0.5)) < 2L) return(fail("population_grid_resolution"))
  interval <- function(axis, p) {
    density <- p
    ends <- c(1L,length(axis))
    density[ends] <- density[ends]*2
    cdf <- c(0,cumsum((density[-1L]+density[-length(axis)])/2))
    cdf <- cdf/max(cdf)
    probs <- c((1-level)/2,(1+level)/2)
    # Invert the integral of the piecewise-linear density within each cell.
    quant <- vapply(probs, function(q) {
      i <- min(findInterval(q,cdf),length(axis)-1L)
      fraction <- (q-cdf[i])/(cdf[i+1L]-cdf[i])
      left <- density[i]
      right <- density[i+1L]
      s <- fraction*(left+right)
      root <- sqrt(max(0,left^2+(right-left)*s))
      axis[i]+g$spacing*if (s==0) 0 else s/(left+root)
    }, numeric(1))
    c(sum(axis*p),quant)
  }
  list(status="provided",mu=interval(mu,pm),tau=interval(tau,pt),study=shrink)
}

simulate_meta_design <- function(studies, nsim=100L, ipd_studies=nrow(studies),
                                 selection=c("random","effect_related"), mu=0.4, tau=0.3,
                                 steps=c(-1,0,1), rater_sd=0.4, prior_sd=c(1,0.5),
                                 level=0.95, target_half_width=0.2, seed=1L,
                                 spacing=0.04, limits=c(3.2,2.4,6.4), progress=NULL) {
  if (!is.null(progress) && !is.function(progress)) stop("`progress` must be a function.")
  selection <- match.arg(selection)
  cols <- c("persons","raters","raters_per_response")
  if (!is.data.frame(studies) || nrow(studies)<2L || !all(cols %in% names(studies)) ||
      any(!vapply(studies[cols],function(x) is.numeric(x) && all(is.finite(x) & x>=1 &
            x==floor(x) & x<=.Machine$integer.max),logical(1))))
    stop("Supply at least two study rows with positive integer persons, raters and raters_per_response.")
  if (any(studies$raters_per_response > studies$raters | studies$raters > studies$persons+studies$raters_per_response-1))
    stop("The cyclic allocation must use every planned rater and distinct raters per response.")
  k <- nrow(studies)
  scalar <- function(x) is.numeric(x) && length(x)==1L && is.finite(x)
  if (!whole_number(nsim) || nsim<1L || !whole_number(ipd_studies) || ipd_studies<2L ||
      ipd_studies>k || !whole_number(seed) || seed<0 || seed>.Machine$integer.max ||
      !scalar(mu) || !scalar(tau) || tau<0 || !scalar(rater_sd) || rater_sd<0 ||
      !scalar(target_half_width) || target_half_width<0 || !scalar(level) || level<=0 || level>=1 ||
      !is.numeric(steps) || !length(steps) || any(!is.finite(steps)) ||
      !is.numeric(prior_sd) || length(prior_sd)!=2L || any(!is.finite(prior_sd) | prior_sd<=0) ||
      !scalar(spacing) || spacing<=0 || !is.numeric(limits) || length(limits)!=3L ||
      any(!is.finite(limits) | limits<2*spacing) || limits[3L]<=limits[1L])
    stop("Invalid simulation size, IPD subset, scale, prior, interval or integration grid.")
  if (!requireNamespace("mfrmr",quietly=TRUE) || utils::packageVersion("mfrmr")<"0.4.0")
    stop("Install mfrmr >= 0.4.0 for study-level calibration.")
  kind <- RNGkind()
  if (kind[2L]=="Box-Muller") stop("Use a restorable normal RNG, such as Inversion.")
  old_seed <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
  on.exit({
    do.call(RNGkind,as.list(kind))
    if (is.null(old_seed)) rm(".Random.seed",envir=.GlobalEnv) else
      assign(".Random.seed",old_seed,envir=.GlobalEnv)
  })
  set.seed(seed,kind="L'Ecuyer-CMRG",normal.kind="Inversion",sample.kind="Rejection")
  streams <- get(".Random.seed",.GlobalEnv)
  g <- meta_grid(steps,spacing,limits)
  runs <- details <- vector("list",nsim)
  for (i in seq_len(nsim)) {
    assign(".Random.seed",streams,envir=.GlobalEnv)
    streams <- parallel::nextRNGStream(streams)
    d <- do.call(rbind,lapply(seq_len(k), function(s) meta_study(studies[s,],steps,mu,tau,rater_sd)))
    # An exponential race samples without replacement; one SD increases the
    # selection weight by exp(1). The same uniforms define both selection rules.
    priority <- log(stats::rexp(k))
    d$LogRetrievalTime <- priority
    if (selection=="effect_related" && tau>0) priority <- priority - (d$Truth-mu)/tau
    subset <- sort(order(priority)[seq_len(ipd_studies)])
    d$IPD <- seq_len(k) %in% subset
    d$Study <- seq_len(k)
    d$Replicate <- i
    sets <- list(AD_all=seq_len(k), AD_subset=subset, IPD_subset=subset)
    records <- vector("list",length(sets))
    for (j in seq_along(sets)) {
      ix <- sets[[j]]
      method <- names(sets)[j]
      posterior <- if (j==2L && length(ix)==k) all_ad else
        meta_posterior(d[ix,],if (j==3L) "IPD" else "AD",g,prior_sd,level)
      if (j==1L) all_ad <- posterior
      col <- paste0(method,"_study_mean")
      d[[col]] <- NA_real_
      d[[col]][ix] <- posterior$study
      records[[j]] <- data.frame(Replicate=i,Method=method,K=length(ix),Status=posterior$status,
        Mu=posterior$mu[1L],MuLower=posterior$mu[2L],MuUpper=posterior$mu[3L],
        Tau=posterior$tau[1L],TauLower=posterior$tau[2L],TauUpper=posterior$tau[3L])
    }
    runs[[i]] <- do.call(rbind,records)
    details[[i]] <- d
    if (!is.null(progress)) progress(i, nsim, "Meta-analysis replications processed")
  }
  runs <- do.call(rbind,runs)
  summarize <- function(r,target,truth) {
    estimate <- r[[target]]
    lo <- r[[paste0(target,"Lower")]]
    hi <- r[[paste0(target,"Upper")]]
    ok <- r$Status=="provided"
    covered <- ok & lo<=truth & hi>=truth
    width <- hi-lo
    met <- ok & width/2<=target_half_width
    rate_se <- function(p,n) if (n) sqrt(p*(1-p)/n) else NA_real_
    err <- estimate-truth
    data.frame(Method=r$Method[1L],Target=target,Truth=truth,K=r$K[1L],Planned=nrow(r),
      Provided=sum(ok),Covered=sum(covered),ProvisionRate=mean(ok),ProvisionMCSE=rate_se(mean(ok),nrow(r)),
      ConditionalCoverage=finite_mean(covered[ok]),CoverageMCSE=rate_se(finite_mean(covered[ok]),sum(ok)),
      ProvidedAndCoveredRate=mean(covered),ProvidedAndCoveredMCSE=rate_se(mean(covered),nrow(r)),
      Bias=finite_mean(err),BiasMCSE=mcse(err),RMSE=sqrt(finite_mean(err^2)),
      MeanWidth=finite_mean(width),WidthMCSE=mcse(width),MeanHalfWidth=finite_mean(width/2),
      TargetHalfWidth=if (target=="Mu") target_half_width else NA_real_,
      Met=if (target=="Mu") sum(met) else NA_integer_,
      ConditionalMetRate=if (target=="Mu") finite_mean(met[ok]) else NA_real_,
      AvailableAndMetRate=if (target=="Mu") mean(met) else NA_real_,
      AvailableAndMetMCSE=if (target=="Mu") rate_se(mean(met),nrow(r)) else NA_real_)
  }
  summary <- do.call(rbind,lapply(split(runs,runs$Method),function(r)
    rbind(summarize(r,"Mu",mu),summarize(r,"Tau",tau))))
  # Keep one row per replicate per comparison, including unavailable pairs.
  paired <- do.call(rbind,lapply(list(c("AD_subset","AD_all"),c("IPD_subset","AD_subset")),function(p) {
    a <- runs[runs$Method==p[1L],]
    b <- runs[runs$Method==p[2L],]
    data.frame(Replicate=a$Replicate,Comparison=paste(p,collapse=" minus "),
               MuDifference=a$Mu-b$Mu,TauDifference=a$Tau-b$Tau,
               WidthDifference=(a$MuUpper-a$MuLower)-(b$MuUpper-b$MuLower))
  }))
  paired_summary <- do.call(rbind,lapply(split(paired,paired$Comparison),function(p)
    data.frame(Comparison=p$Comparison[1L],Planned=nrow(p),Available=sum(is.finite(p$MuDifference)),
               MeanMuDifference=finite_mean(p$MuDifference),MCSE=mcse(p$MuDifference),
               MeanAbsoluteMuDifference=finite_mean(abs(p$MuDifference)),
               MeanWidthDifference=finite_mean(p$WidthDifference),WidthDifferenceMCSE=mcse(p$WidthDifference))))
  list(summary=summary,replicates=runs,paired=paired,paired_summary=paired_summary,
       studies=do.call(rbind,details),settings=list(design=studies[cols],mu=mu,tau=tau,
       ipd_studies=ipd_studies,selection=selection,steps=steps,rater_sd=rater_sd,
       prior_sd=prior_sd,level=level,target_half_width=target_half_width,seed=seed,
       nsim=nsim,spacing=spacing,limits=limits,mfrmr=as.character(utils::packageVersion("mfrmr"))))
}

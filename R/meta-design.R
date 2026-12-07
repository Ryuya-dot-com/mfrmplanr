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

meta_study_template <- function(n, raters, depth) {
  person <- rep(seq_len(n), each = depth)
  rater <- 1L + (person + rep(seq_len(depth), n) - 2L) %% raters
  list(
    n = n, raters = raters, pairs = length(person),
    person = person, rater = rater,
    template = data.frame(
      Person = rep(person, 2L),
      Rater = rep(rater, 2L),
      Criterion = rep(c("A", "B"), each = length(person)),
      Score = 0L
    )
  )
}

meta_study_draw <- function(tmpl, steps, mu, tau, rater_sd) {
  truth <- stats::rnorm(1L, mu, tau)
  baseline <- stats::rnorm(tmpl$n)[tmpl$person] -
    stats::rnorm(tmpl$raters, sd = rater_sd)[tmpl$rater]
  u_a <- stats::runif(tmpl$pairs)
  a <- draw_rating_scale(baseline - truth / 2, steps, u_a)
  u_b <- stats::runif(tmpl$pairs)
  b <- draw_rating_scale(baseline + truth / 2, steps, u_b)
  counts <- tabulate(a + b + 1L, 2L * length(steps) + 1L)
  list(
    truth = truth,
    scores = c(a, b),
    pairs = tmpl$pairs,
    informative = sum(counts[-c(1L, length(counts))]),
    b_total = sum(b),
    counts = counts
  )
}

meta_extract_fit <- function(fit) {
  estimate <- se <- NA_real_
  converged <- !inherits(fit, "error") && isTRUE(fit$converged)
  status <- if (inherits(fit, "error")) conditionMessage(fit) else fit$readiness$status
  if (!inherits(fit, "error") && isTRUE(fit$readiness$ready)) {
    ad <- tryCatch({
      loc <- fit$facets[fit$facets$Facet == "Criterion", ]
      V <- stats::vcov(fit, facet = "Criterion", se_type = "model")
      w <- c(A = 1, B = -1)
      c(sum(w * loc$Estimate[match(names(w), loc$Level)]),
        sqrt(drop(w %*% V[names(w), names(w)] %*% w)))
    }, error = function(e) c(NA_real_, NA_real_))
    estimate <- ad[1L]
    se <- ad[2L]
    if (!is.finite(estimate) || !is.finite(se) || se <= 0) status <- "invalid_JML_estimate_or_SE"
  }
  list(estimate = estimate, se = se, converged = converged, status = status)
}

meta_fit_group <- function(tmpl, score_mat, steps) {
  sc_df <- data.frame(
    Level = "shared",
    From = seq_along(steps) - 1L,
    To = seq_along(steps),
    Value = steps - mean(steps)
  )
  fits <- tryCatch(
    suppressWarnings(mfrmr::mfrm_batch_fit(
      tmpl$template, person = "Person", facets = c("Rater", "Criterion"),
      score = "Score", score_matrix = score_mat,
      model = "RSM", method = "JML",
      rating_min = 0L, rating_max = length(steps),
      step_constraints = sc_df,
      xtreme = 0, maxit = 500L, reltol = 1e-9, return_fits = TRUE
    )),
    error = identity
  )
  if (!inherits(fits, "error")) return(lapply(fits, meta_extract_fit))
  lapply(seq_len(ncol(score_mat)), function(col) {
    d <- tmpl$template
    d$Score <- score_mat[, col]
    fit <- tryCatch(
      mfrmr::fit_mfrm(
        d, person = "Person", facets = c("Rater", "Criterion"),
        score = "Score", model = "RSM", method = "JML",
        rating_min = 0L, rating_max = length(steps),
        step_constraints = sc_df,
        control = list(xtreme = 0, jml_penalty = "none", maxit = 500L, reltol = 1e-9)
      ),
      error = identity
    )
    meta_extract_fit(fit)
  })
}

# Marginalize the latent contrast separately for each study, then combine the
# selected studies. Endpoint weights implement trapezoidal integration without
# allocating 3D study x mu x tau arrays.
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
  n_mu <- length(mu)
  n_tau <- length(tau)
  joint <- outer(stats::dnorm(mu,sd=prior_sd[1L],log=TRUE),
                 stats::dnorm(tau,sd=prior_sd[2L],log=TRUE), "+")
  trap_mu <- rep.int(1, n_mu)
  trap_mu[c(1L, n_mu)] <- 0.5
  if (ipd) {
    nt <- as.matrix(studies[paste0("t",seq_len(ncol(g$logz))-1L)])
    ll <- outer(studies$BTotal,delta) - tcrossprod(nt,g$logz)
    # A sharp study likelihood needs a delta grid fine enough to resolve it.
    if (any(apply(ll,1,function(x) sum(x >= max(x)-0.5)) < 3L))
      return(fail("study_grid_resolution"))
    ll_max <- apply(ll,1L,max)
    ell <- exp(ll - ll_max)
    ends <- c(1L,length(delta))
    moment <- sweep(ell,2L,delta,"*")
    distance <- outer(delta,mu,"-")
    zero <- match(mu,delta)
    col_max <- rep.int(-Inf, n_tau)
    shrink_by_tau <- matrix(0, nrow = k, ncol = n_tau)
    edge_by_tau <- matrix(0, nrow = k, ncol = n_tau)
  } else {
    se_sq <- studies$SE^2
    difference <- outer(studies$Estimate, mu, "-")
    diff_sq <- difference^2
  }
  for (j in seq_len(n_tau)) {
    t <- tau[j]
    if (ipd) {
      if (t==0) {
        logmass <- ll[,zero,drop=FALSE] - ll_max
        col_j <- joint[, j] + colSums(logmass)
        joint[, j] <- col_j
        mj <- max(col_j)
        col_max[j] <- mj
        if (is.finite(mj)) {
          trap_t <- if (j == 1L || j == n_tau) 0.5 else 1
          w_u <- exp(col_j - mj) * trap_mu * trap_t
          shrink_by_tau[, j] <- rep.int(sum(mu * w_u), k)
        }
      } else {
        kernel <- stats::dnorm(distance,sd=t) * g$spacing
        kernel[ends,] <- kernel[ends,] / 2
        mass <- ell %*% kernel
        logmass <- log(mass)
        col_j <- joint[, j] + colSums(logmass)
        joint[, j] <- col_j
        mj <- max(col_j)
        col_max[j] <- mj
        if (is.finite(mj)) {
          trap_t <- if (j == 1L || j == n_tau) 0.5 else 1
          w_u <- exp(col_j - mj) * trap_mu * trap_t
          den <- pmax(mass,.Machine$double.xmin)
          shrink_by_tau[, j] <- as.vector(((moment %*% kernel) / den) %*% w_u)
          edge_by_tau[, j] <- as.vector(((ell[,ends,drop=FALSE] %*% kernel[ends,,drop=FALSE]) / den) %*% w_u)
        }
      }
    } else {
      v <- se_sq + t^2
      logmass <- -0.5 * (log(v) + diff_sq / v)
      joint[, j] <- joint[, j] + colSums(logmass)
    }
  }
  if (!any(is.finite(joint))) return(fail("grid_has_no_posterior_mass"))
  j_max <- max(joint)
  density <- exp(joint - j_max)
  weights <- density
  weights[c(1L, n_mu),] <- weights[c(1L, n_mu),]/2
  weights[,c(1L, n_tau)] <- weights[,c(1L, n_tau)]/2
  z_sum <- sum(weights)
  weights <- weights / z_sum
  pm <- rowSums(weights)
  pt <- colSums(weights)
  if (ipd) {
    scale_j <- ifelse(is.finite(col_max), exp(col_max - j_max) / z_sum, 0)
    shrink <- as.vector(shrink_by_tau %*% scale_j)
    edge_mass <- as.vector(edge_by_tau %*% scale_j)
  } else {
    mu_w_tau <- as.vector(crossprod(mu, weights))
    shrink <- numeric(k)
    for (j in seq_len(n_tau)) {
      t_sq <- tau[j]^2
      w_s <- t_sq / (se_sq + t_sq)
      shrink <- shrink + (1 - w_s) * mu_w_tau[j] + w_s * (studies$Estimate * pt[j])
    }
  }
  if (sum(pm[c(1L, n_mu)])+pt[n_tau] > 0.001 ||
      (ipd && max(edge_mass) > 0.001))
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
  templates <- lapply(seq_len(k), function(s) {
    meta_study_template(studies$persons[s], studies$raters[s], studies$raters_per_response[s])
  })
  design_keys <- paste(studies$persons, studies$raters, studies$raters_per_response, sep = ":")
  design_groups <- split(seq_len(k), design_keys)
  t_names <- paste0("t", seq_len(2L * length(steps) + 1L) - 1L)
  runs <- details <- vector("list",nsim)
  chunk_sz <- if (is.null(progress)) nsim else max(1L, as.integer(ceiling(nsim / 10)))

  for (w_start in seq.int(1L, nsim, by = chunk_sz)) {
    w_idx <- seq.int(w_start, min(nsim, w_start + chunk_sz - 1L))
    w_len <- length(w_idx)
    draws_wave <- vector("list", w_len)
    prio_wave <- vector("list", w_len)
    for (b in seq_len(w_len)) {
      assign(".Random.seed",streams,envir=.GlobalEnv)
      streams <- parallel::nextRNGStream(streams)
      draws_wave[[b]] <- lapply(seq_len(k), function(s) {
        meta_study_draw(templates[[s]], steps, mu, tau, rater_sd)
      })
      # An exponential race samples without replacement; one SD increases the
      # selection weight by exp(1). The same uniforms define both selection rules.
      prio_wave[[b]] <- log(stats::rexp(k))
    }

    fit_grid <- matrix(vector("list", k * w_len), nrow = k, ncol = w_len)
    for (s_ids in design_groups) {
      tmpl_g <- templates[[s_ids[1L]]]
      s_mat <- matrix(0L, nrow = 2L * tmpl_g$pairs, ncol = length(s_ids) * w_len)
      col_pos <- 0L
      for (b in seq_len(w_len)) {
        for (s in s_ids) {
          col_pos <- col_pos + 1L
          s_mat[, col_pos] <- draws_wave[[b]][[s]]$scores
        }
      }
      g_fits <- meta_fit_group(tmpl_g, s_mat, steps)
      col_pos <- 0L
      for (b in seq_len(w_len)) {
        for (s in s_ids) {
          col_pos <- col_pos + 1L
          fit_grid[[s, b]] <- g_fits[[col_pos]]
        }
      }
    }

    for (b in seq_len(w_len)) {
      i <- w_idx[b]
      dr_b <- draws_wave[[b]]
      ft_b <- fit_grid[, b]
      cnt_mat <- do.call(rbind, lapply(dr_b, `[[`, "counts"))
      colnames(cnt_mat) <- t_names
      d <- cbind(
        data.frame(
          Truth = vapply(dr_b, `[[`, numeric(1), "truth"),
          Estimate = vapply(ft_b, `[[`, numeric(1), "estimate"),
          SE = vapply(ft_b, `[[`, numeric(1), "se"),
          ADStatus = vapply(ft_b, `[[`, character(1), "status"),
          Converged = vapply(ft_b, `[[`, logical(1), "converged"),
          Pairs = vapply(dr_b, `[[`, integer(1), "pairs"),
          InformativePairs = vapply(dr_b, `[[`, integer(1), "informative"),
          BTotal = vapply(dr_b, `[[`, integer(1), "b_total"),
          stringsAsFactors = FALSE
        ),
        as.data.frame(cnt_mat)
      )
      priority <- prio_wave[[b]]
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
      runs[[i]] <- fast_rbind_dfs(records)
      details[[i]] <- d
      if (!is.null(progress)) progress(i, nsim, "Meta-analysis replications processed")
    }
  }
  runs <- fast_rbind_dfs(runs)
  summarize <- function(r,target,truth) {
    estimate <- r[[target]]
    lo <- r[[paste0(target,"Lower")]]
    hi <- r[[paste0(target,"Upper")]]
    ok <- r$Status=="provided"
    covered <- ok & lo<=truth & hi>=truth
    width <- hi-lo
    met <- ok & width/2<=target_half_width
    rate_se <- function(p,n) if (n>1L) sqrt(p*(1-p)/n) else NA_real_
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
       studies=fast_rbind_dfs(details),settings=list(design=studies[cols],mu=mu,tau=tau,
       ipd_studies=ipd_studies,selection=selection,steps=steps,rater_sd=rater_sd,
       prior_sd=prior_sd,level=level,target_half_width=target_half_width,seed=seed,
       nsim=nsim,spacing=spacing,limits=limits,mfrmr=as.character(utils::packageVersion("mfrmr"))))
}

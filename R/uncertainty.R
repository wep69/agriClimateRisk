.acr_uncertainty_case_data <- function(object) {
  if(inherits(object,"acr_risk")) {
    if(!is.null(object$source_event)&&inherits(object$source_event,"acr_event")) {
      z<-.acr_event_case_table(object$source_event)
      if(!nrow(z)) .acr_abort("No valid event exposures are available for bootstrap.")
      z$metric<-"probability"; z$outcome<-as.numeric(z$occurred); return(z)
    }
    .acr_abort("This acr_risk object does not retain its source event; recompute it with the current package version before bootstrap uncertainty.")
  }
  if(inherits(object,"acr_completion")) {
    z<-object$replicates[object$replicates$valid_exposure%in%TRUE,,drop=FALSE]
    if(!nrow(z)) .acr_abort("No valid cycle-completion exposures are available for bootstrap.")
    z$metric<-"completion_probability"; z$outcome<-as.numeric(z$complete); return(tibble::as_tibble(z))
  }
  if(inherits(object,"acr_compound")) {
    z<-object$cases; z$metric<-"compound_probability"; z$outcome<-as.numeric(z$compound_occurred); return(tibble::as_tibble(z))
  }
  .acr_abort("Bootstrap supports acr_risk, acr_completion, and acr_compound objects. Sowing decisions should bootstrap their component outcomes before decision ranking.")
}

# Cluster (year) bootstrap, joint across strata.  Fase 1 fixes:
#  * estimand is per stratum (site x sowing x stage x hazard), matching
#    climaterisk_probability(); stage is never collapsed into
#    P(event in some stage);
#  * the resampling unit is the year cluster: one year draw is applied to
#    every stratum simultaneously, preserving pairing across sowing dates,
#    stages, sites and hazards (identical paired outcomes keep difference 0);
#  * block_length implements a circular moving-block bootstrap over sorted
#    years instead of warning and doing iid resampling.
.acr_bootstrap_draws <- function(object,R,conf,block_length=NULL) {
  z<-.acr_uncertainty_case_data(object)
  if(!"year" %in% names(z) || all(is.na(z$year)))
    .acr_abort("Bootstrap requires a year (cluster) identifier on every case; none is available on this object.")
  group_cols<-intersect(c(".site_id","sowing_key","stage_id","hazard_id","metric"),names(z))
  group_cols<-group_cols[vapply(group_cols,function(nm) any(!is.na(z[[nm]])),logical(1))]
  if(!"metric" %in% group_cols) group_cols<-c(group_cols,"metric")
  years<-sort(unique(z$year[!is.na(z$year)]))
  ny<-length(years)
  if(ny<2L) .acr_abort("Bootstrap requires at least 2 distinct years (clusters); got {ny}. A single year has no resampling distribution.")
  if(!is.null(block_length)) {
    if(!.acr_scalar_finite(block_length)||block_length<1||block_length!=as.integer(block_length))
      .acr_abort("{.arg block_length} must be NULL or one positive integer.")
    block_length<-as.integer(block_length)
    if(block_length>ny) .acr_abort("{.arg block_length} ({block_length}) exceeds the number of distinct years ({ny}).")
  }
  key <- .acr_group_key(z, group_cols); sp <- split(seq_len(nrow(z)), key)
  # Per-stratum outcome sums/counts by year, aligned to `years`.
  strata <- lapply(sp, function(ii) {
    zz<-z[ii,,drop=FALSE]
    sums<-tapply(zz$outcome, factor(zz$year, levels=years), sum)
    cnts<-tapply(zz$outcome, factor(zz$year, levels=years), length)
    sums[is.na(sums)]<-0; cnts[is.na(cnts)]<-0
    list(first=zz[1,group_cols,drop=FALSE], sums=as.numeric(sums), cnts=as.numeric(cnts),
         n=nrow(zz), k=sum(zz$outcome))
  })
  rows<-vector("list", length(strata)*R); kk<-0L
  for(r in seq_len(R)) {
    if(is.null(block_length)) {
      draw_years<-sample.int(ny,ny,replace=TRUE)
    } else {
      starts<-sample.int(ny, ceiling(ny/block_length), replace=TRUE)
      draw_years<-unlist(lapply(starts,function(st) ((st-1L)+(0:(block_length-1L)))%%ny+1L))[seq_len(ny)]
    }
    w<-tabulate(draw_years, nbins=ny)
    for(g in seq_along(strata)) {
      st<-strata[[g]]
      denom<-sum(w*st$cnts)
      val<-if(denom>0) sum(w*st$sums)/denom else NA_real_
      kk<-kk+1L
      rows[[kk]]<-cbind(tibble::tibble(draw=r),st$first,tibble::tibble(value=val))
    }
  }
  draws<-tibble::as_tibble(do.call(rbind,rows))
  case_summary<-tibble::as_tibble(do.call(rbind,lapply(strata,function(st)
    cbind(st$first,tibble::tibble(n_cases=st$n,events=st$k,estimate=st$k/st$n)))))
  attr(draws,"case_summary")<-case_summary
  attr(draws,"n_year_clusters")<-ny
  draws
}

# Replace percentile limits for binary-probability bootstrap strata with the
# calibrated Wilson interval on the original counts.  The cluster-bootstrap
# draws remain available (aligned across strata) for contrasts; their sd and
# mc_se are reported, but the percentile interval of a Bernoulli mean is not
# a 95% interval in the small-p/small-n regime and is never reported as one.
.acr_bootstrap_summary <- function(draws, conf) {
  summary<-.acr_quantile_summary(draws,conf)
  cs<-attr(draws,"case_summary")
  keys<-intersect(c(".site_id","sowing_key","stage_id","hazard_id","metric"),names(cs))
  idx<-match(.acr_group_key(summary,keys), .acr_group_key(cs,keys))
  summary$n_cases<-cs$n_cases[idx]; summary$events<-cs$events[idx]
  summary$estimate<-cs$estimate[idx]
  ci<-t(vapply(seq_len(nrow(summary)),function(i)
    as.numeric(.acr_wilson(summary$events[i],summary$n_cases[i],conf)[1,]),numeric(2)))
  summary$percentile_lower<-summary$lower; summary$percentile_upper<-summary$upper
  summary$lower<-ci[,1]; summary$upper<-ci[,2]
  summary$interval_method<-"wilson_on_original_counts"
  summary$status<-.acr_prob_status(summary$events,summary$n_cases,10L)
  summary$degenerate<-summary$status %in% c("zero_events","all_events")
  summary
}

.acr_draw_distribution <- function(spec,R,name) {
  if(!is.list(spec)||is.null(spec$dist)) .acr_abort("Each distribution spec must be a list containing dist.")
  dist<-.acr_match_arg(as.character(spec$dist),c("normal","uniform","beta","triangular"),paste0("distribution for ",name))
  req <- switch(dist, normal=c("mean","sd"), uniform=c("min","max"),
                beta=c("shape1","shape2"), triangular=c("min","mode","max"))
  for(nm in req)
    if(!.acr_scalar_finite(spec[[nm]]))
      .acr_abort("Distribution for {.val {name}} requires one finite numeric {.arg {nm}} (got length {length(spec[[nm]])}); vector/NA parameters are not recycled.")
  if(dist=="normal") {
    if(spec$sd<=0) .acr_abort("Normal distributions require positive sd.")
    x<-stats::rnorm(R,spec$mean,spec$sd)
  } else if(dist=="uniform") {
    if(spec$max<=spec$min) .acr_abort("Uniform distributions require finite min < max.")
    x<-stats::runif(R,spec$min,spec$max)
  } else if(dist=="beta") {
    if(spec$shape1<=0||spec$shape2<=0) .acr_abort("Beta distributions require positive shape1 and shape2.")
    x<-stats::rbeta(R,spec$shape1,spec$shape2)
  } else {
    if(spec$min>spec$mode||spec$mode>spec$max||spec$max<=spec$min) .acr_abort("Triangular distributions require min <= mode <= max and min < max.")
    u<-stats::runif(R); fc<-(spec$mode-spec$min)/(spec$max-spec$min)
    x<-ifelse(u<fc,spec$min+sqrt(u*(spec$max-spec$min)*(spec$mode-spec$min)),spec$max-sqrt((1-u)*(spec$max-spec$min)*(spec$max-spec$mode)))
  }
  lo<-if(is.null(spec$lower)) -Inf else spec$lower; hi<-if(is.null(spec$upper)) Inf else spec$upper
  if(!is.numeric(lo)||!is.numeric(hi)||length(lo)!=1L||length(hi)!=1L||is.na(lo)||is.na(hi)||lo>hi) .acr_abort("Distribution lower/upper bounds are invalid.")
  if(any(x<lo|x>hi)) .acr_abort("Generated values for parameter {.val {name}} fall outside declared scientific bounds; choose a bounded distribution or compatible parameters rather than silently clipping draws.")
  x
}

.acr_monte_carlo_draws <- function(object,distributions,R,recompute) {
  if(!is.list(distributions)||!length(distributions)||is.null(names(distributions))||any(!nzchar(names(distributions)))||anyDuplicated(names(distributions))) .acr_abort("Monte Carlo {.arg distributions} must be a uniquely named list of distribution specifications.")
  if(!is.function(recompute)) .acr_abort("Monte Carlo propagation requires ...$recompute, a function(parameters, object) returning one or more finite named numeric metrics.")
  pars<-lapply(names(distributions),function(nm).acr_draw_distribution(distributions[[nm]],R,nm));names(pars)<-names(distributions)
  rows<-list();k<-0L; metric_names<-NULL
  for(r in seq_len(R)) {
    pr<-vapply(pars,function(v)v[r],numeric(1)); val<-recompute(pr,object)
    if(!is.numeric(val)||!length(val)||anyNA(val)||any(!is.finite(val))) .acr_abort("Monte Carlo recompute must return finite numeric values for every draw.")
    if(is.null(names(val))) names(val)<-paste0("metric_",seq_along(val))
    if(any(!nzchar(names(val)))||anyDuplicated(names(val))) .acr_abort("Monte Carlo recompute output names must be unique and non-empty.")
    if(is.null(metric_names)) metric_names<-names(val) else if(!identical(metric_names,names(val))) .acr_abort("Monte Carlo recompute must return the same named metrics for every draw.")
    for(j in seq_along(val)){k<-k+1L;rows[[k]]<-tibble::tibble(draw=r,metric=names(val)[j],value=as.numeric(val[j]))}
  }
  tibble::as_tibble(do.call(rbind,rows))
}

.acr_metric_table <- function(o,metric=NULL) {
  if(inherits(o,"acr_risk")) {z<-o$probability;z$metric<-"probability";z$value<-z$probability;return(z[,intersect(c(".site_id","sowing_key","stage_id","hazard_id","metric","value"),names(z)),drop=FALSE])}
  if(inherits(o,"acr_completion")) {z<-o$summary;z$metric<-"completion_probability";z$value<-z$probability;return(z[,intersect(c(".site_id","sowing_key","crop_id","cultivar","metric","value"),names(z)),drop=FALSE])}
  if(inherits(o,"acr_compound")) {z<-o$joint_summary;z$metric<-"compound_probability";z$value<-z$probability;return(z[,intersect(c(".site_id","sowing_key","stage_id","metric","value"),names(z)),drop=FALSE])}
  if(inherits(o,"acr_sowing")) {
    z<-o$candidates; risk_cols<-.acr_risk_metric_cols(names(z)); metrics<-if(is.null(metric))c("completion_probability",risk_cols)else metric
    if(any(!metrics%in%names(z))) .acr_abort("Requested ensemble sowing metric is absent.")
    rows<-lapply(metrics,function(m){q<-z[,c(".site_id","sowing_key"),drop=FALSE];q$metric<-m;q$value<-z[[m]];q});return(tibble::as_tibble(do.call(rbind,rows)))
  }
  .acr_abort("Unsupported result type for ensemble uncertainty.")
}


.acr_ensemble_signature <- function(o) {
  if (inherits(o,"acr_risk")) {
    h <- o$definitions$hazard
    return(.acr_hash(list(class="acr_risk",hazard=list(h@hazard_id,h@type,h@variable,h@direction,h@threshold,h@duration,h@aggregation,h@parameters,h@vulnerability))))
  }
  if (inherits(o,"acr_completion")) return(.acr_hash(list(class="acr_completion",crop_id=o$crop_id,cultivar=o$cultivar,definitions=o$definitions)))
  if (inherits(o,"acr_sowing")) return(.acr_hash(list(class="acr_sowing",signature=.acr_sowing_decision_signature(o),crop_id=o$crop_id,cultivar=o$cultivar)))
  if (inherits(o,"acr_compound")) return(.acr_hash(list(class="acr_compound",hazard_ids=o$hazard_ids,relation=o$relation,window=o$window,order=o$order)))
  .acr_abort("Unsupported result type for ensemble compatibility audit.")
}

# Ensemble draws: one value per member per stratum.  The summary (via
# .acr_quantile_summary, which excludes `member` from grouping) is the
# between-member dispersion: n_draws = n_members, sd across members, and
# lower/median/upper are member quantiles -- dispersion, not a confidence
# interval, and labelled as such in diagnostics.  Non-common strata are
# counted and warned about, never silently dropped.
.acr_ensemble_draws <- function(object,metric=NULL) {
  if(!is.list(object)||length(object)<2L) .acr_abort("Ensemble uncertainty requires a list of at least two compatible result objects.")
  cls<-vapply(object,function(z)class(z)[1],character(1));if(length(unique(cls))!=1L).acr_abort("All ensemble objects must share the same primary result class.")
  sig<-vapply(object,.acr_ensemble_signature,character(1));if(length(unique(sig))!=1L).acr_abort("Ensemble result definitions are not scientifically compatible; harmonize crop/hazard/decision definitions before summarizing member spread.")
  labs<-names(object);if(is.null(labs)||any(!nzchar(labs)))labs<-paste0("member_",seq_along(object))
  if(anyDuplicated(labs)) .acr_abort("Ensemble member names must be unique.")
  tabs<-lapply(seq_along(object),function(i){z<-.acr_metric_table(object[[i]],metric);z$member<-labs[i];z})
  # Identical members = pseudo-replication warning (dispersion understated).
  hashes<-vapply(tabs,function(z).acr_hash(z[,setdiff(names(z),"member"),drop=FALSE]),character(1))
  if(anyDuplicated(hashes)) .acr_warn("Ensemble contains identical member result(s): duplicated members do not add independent dispersion information and understate between-member spread.")
  all<-tibble::as_tibble(do.call(rbind,tabs));keys<-setdiff(names(all),c("value","member"))
  all$.key<-.acr_group_key(all,keys);cnt<-table(all$.key)
  keep<-names(cnt)[cnt==length(object)]
  dropped<-setdiff(names(cnt),keep)
  if(length(dropped)) .acr_warn("{length(dropped)} ensemble stratum/strata are not present in every member and were excluded from the common-strata summary (kept {length(keep)}); harmonize members to compare the excluded strata.")
  all<-all[all$.key%in%keep,,drop=FALSE]
  if (!nrow(all)) .acr_abort("No common comparable ensemble strata remain across members.")
  all$draw<-match(all$member,labs);all$.key<-NULL
  attr(all,"dropped_strata")<-length(dropped)
  attr(all,"n_members")<-length(object)
  all
}



# Scenario variance decomposition with degrees-of-freedom correction.
# Fase 1: the former between_ss/total_ss fraction has expectation
# (g-1)/(N-1) under a pure-noise null (0.47 for 10 GCM x 2 members), so
# "GCM dominates" was the expected reading of noise.  Reported now:
# method-of-moments variance components (unbalanced n0 coefficient),
# `between_fraction_corrected` from the raw (possibly negative) component --
# approximately centred at 0 under the null -- the null expectation of the
# raw SS fraction, nested member-within-GCM grouping, GCM/SSP
# confounding/nesting detection, and explicit NA rows for single-group
# sources.  Fractions across sources are not additive.
#
# Post-verification fix (1.0.0.9002): the 1.0.0.9001 jackknife SE was wrong
# twice over -- its variance carried a spurious extra (n-1) factor, and it
# deleted single members, which breaks the group structure the corrected
# fraction is about (median SE 2.28 under a 10x2 null whose empirical sd is
# 0.31).  The SE is now the standard delete-one-GROUP jackknife,
# sqrt(((g-1)/g) * sum((theta_(-i) - theta_(.))^2)), deleting whole groups
# (the independent units for a between-group fraction); simulation puts its
# median at the empirical sd under the null and under signal.  Where no
# valid jackknife exists (fewer than 3 groups, zero variance, no
# within-group df, degenerate delete-group replicate, crossed SSP groups
# sharing GCMs) the SE is NA and `status` says why -- never a silent number.
# GCM/SSP design relation is flagged per row: identical partitions are
# `confounded_with_<other>`; one factor nested in the other (each GCM run
# under a single SSP, the usual CMIP layout) is
# `<nested>_nested_within_<outer>_not_separable` on both rows, because the
# one-way between-SS of the nested factor is contained in the other's.
.acr_decompose_one <- function(values, groups) {
  N<-length(values); g<-length(unique(groups))
  if(g<2L||N<3L) return(NULL)
  sp<-split(values,groups); ns<-vapply(sp,length,integer(1))
  means<-vapply(sp,mean,numeric(1)); overall<-mean(values)
  ssb<-sum(ns*(means-overall)^2); ssw<-sum(vapply(sp,function(v)sum((v-mean(v))^2),numeric(1)))
  msb<-ssb/(g-1L); msw<-if(N>g) ssw/(N-g) else NA_real_
  n0<-(N-sum(ns^2)/N)/(g-1L)
  var_between_raw<-if(is.finite(msw)&&n0>0) (msb-msw)/n0 else NA_real_
  frac_raw_ss<-if(ssb+ssw>0) ssb/(ssb+ssw) else NA_real_
  frac_corr<-if(is.finite(var_between_raw)&&is.finite(msw)&&(var_between_raw+msw)!=0)
    var_between_raw/(var_between_raw+msw) else NA_real_
  list(N=N,g=g,ssb=ssb,ssw=ssw,msb=msb,msw=msw,n0=n0,
       var_between_raw=var_between_raw,frac_raw_ss=frac_raw_ss,frac_corr=frac_corr,
       null_expected=(g-1L)/(N-1L))
}

.acr_scenario_decompose <- function(object, sources) {
  if (!inherits(object, "acr_scenario")) .acr_abort("method='decompose' requires an acr_scenario object.")
  allowed <- c("gcm", "member", "ssp")
  src <- unique(as.character(sources))
  bad <- setdiff(src, allowed)
  if (length(bad)) .acr_abort("Scenario decomposition sources must be selected from gcm, member, and ssp.")
  d <- object$future
  .acr_required_cols(d, c("label", "gcm", "member", "ssp", "metric", "value"), "acr_scenario$future")
  keys <- intersect(c(".site_id", "sowing_key", "stage_id", "hazard_id", "metric"), names(d))
  rows <- list(); k <- 0L
  key_factor <- .acr_group_key(d, keys)
  for (ii in split(seq_len(nrow(d)), key_factor)) {
    z <- d[ii, , drop = FALSE]
    first <- z[1, keys, drop = FALSE]
    for (ss in src) {
      ok <- is.finite(z$value) & !is.na(z[[ss]]) & nzchar(as.character(z[[ss]]))
      zz <- z[ok, , drop = FALSE]
      grp <- if (ss=="member") paste(zz$gcm, zz$member, sep="\r") else as.character(zz[[ss]])
      # Design flags (composite, ";" separated).  GCM/SSP relation is judged
      # on the rows actually used, and only when both factors vary: a single
      # SSP is no contrast, not confounding.
      flags <- character()
      if (ss=="member") flags <- c(flags, "member_nested_within_gcm")
      gcm_v <- as.character(zz$gcm); ssp_v <- as.character(zz$ssp)
      determines <- function(a, b)
        all(vapply(split(b, a), function(v) length(unique(v))==1L, logical(1)))
      if (ss %in% c("gcm","ssp") &&
          length(unique(gcm_v))>=2L && length(unique(ssp_v))>=2L) {
        g_det_s <- determines(gcm_v, ssp_v); s_det_g <- determines(ssp_v, gcm_v)
        other <- if (ss=="gcm") "ssp" else "gcm"
        if (g_det_s && s_det_g) flags <- c(flags, paste0("confounded_with_", other))
        else if (g_det_s) flags <- c(flags, "ssp_nested_within_gcm_not_separable")
        else if (s_det_g) flags <- c(flags, "gcm_nested_within_ssp_not_separable")
      }
      # A member label that is constant within each GCM and distinct across
      # GCMs is an alias of GCM, not a replication label.
      if (ss=="gcm" && length(unique(gcm_v))>=2L &&
          determines(gcm_v, as.character(zz$member)) &&
          determines(as.character(zz$member), gcm_v))
        flags <- c(flags, "confounded_with_member")
      k <- k + 1L
      if (nrow(zz) < 3L || length(unique(grp)) < 2L) {
        rows[[k]] <- cbind(first, tibble::tibble(
          source=ss, n_members=nrow(zz), n_groups=length(unique(grp)),
          total_variance=NA_real_, between_variance=NA_real_, within_variance=NA_real_,
          between_fraction=NA_real_, within_fraction=NA_real_,
          between_fraction_corrected=NA_real_, between_fraction_jackknife_se=NA_real_,
          null_expected_between_fraction=NA_real_,
          status=paste(c("not_estimable_single_group_or_no_within_df", flags),
                       collapse=";")))
        next
      }
      dec <- .acr_decompose_one(zz$value, grp)
      zero_total <- (dec$ssb + dec$ssw) <= 0
      no_within_df <- !is.finite(dec$msw)
      zero_within <- is.finite(dec$msw) && dec$msw<=0 && !zero_total
      if (zero_total) flags <- c(flags, "zero_variance")
      else if (no_within_df) flags <- c(flags, "not_estimable_no_within_df")
      else if (zero_within) flags <- c(flags, "zero_within_variance")
      # Delete-one-GROUP jackknife SE of the corrected fraction (see header):
      # groups are the independent units; deleting single members breaks the
      # group structure.  Unavailable cases stay NA with the reason in flags.
      jk_se <- NA_real_
      if (!zero_total && !no_within_df && !zero_within) {
        if (dec$g < 3L) {
          flags <- c(flags, "jackknife_se_unavailable_fewer_than_3_groups")
        } else if (ss=="ssp" && any(vapply(split(ssp_v, gcm_v),
                     function(v) length(unique(v))>1L, logical(1)))) {
          # Crossed SSP groups share GCMs, so SSP groups are not the
          # independent units a delete-one-group jackknife requires.
          flags <- c(flags, "jackknife_se_unavailable_crossed_groups_share_gcm")
        } else {
          ug <- unique(grp)
          jk <- vapply(ug, function(u) {
            keep <- grp != u
            dd <- .acr_decompose_one(zz$value[keep], grp[keep])
            if (is.null(dd)) NA_real_ else dd$frac_corr
          }, numeric(1))
          if (any(!is.finite(jk))) {
            flags <- c(flags, "jackknife_se_unavailable_degenerate_delete_group")
          } else {
            jk_se <- sqrt(((dec$g-1L)/dec$g) * sum((jk-mean(jk))^2))
            if (dec$g < 5L) flags <- c(flags, "jackknife_se_few_groups")
          }
        }
      }
      rows[[k]] <- cbind(first, tibble::tibble(
        source=ss, n_members=dec$N, n_groups=dec$g,
        total_variance=if(dec$N>1L) (dec$ssb+dec$ssw)/(dec$N-1L) else NA_real_,
        between_variance=dec$var_between_raw,
        within_variance=dec$msw,
        between_fraction=dec$frac_raw_ss,
        within_fraction=if(is.finite(dec$frac_raw_ss)) 1-dec$frac_raw_ss else NA_real_,
        between_fraction_corrected=dec$frac_corr,
        between_fraction_jackknife_se=jk_se,
        null_expected_between_fraction=dec$null_expected,
        status=if(length(flags)) paste(flags, collapse=";") else "ok"))
    }
  }
  if (!length(rows)) .acr_abort("Scenario decomposition requires at least two groups with finite values for a requested source.")
  out <- tibble::as_tibble(do.call(rbind, rows))
  if (all(grepl("not_estimable", out$status)))
    .acr_warn("Scenario decomposition: no requested source is estimable (single group or no within-group degrees of freedom); all rows are NA with status declared.")
  attr(out, "design_flags") <- sort(unique(unlist(strsplit(out$status, ";", fixed=TRUE))))
  out
}

#' Propagate uncertainty in agroclimatic risk results
#'
#' Bootstrap resamples year clusters jointly across all strata (site, sowing,
#' stage, hazard), preserving pairing; the estimand is the stratum-specific
#' probability matching [climaterisk_probability()], never P(event in some
#' stage). Reported bootstrap intervals are Wilson intervals on the original
#' counts (calibrated; exact coverage 0.914-0.979 at nominal 95% on the
#' validated small-n/small-p grid); the aligned cluster-bootstrap draws are
#' retained for contrasts, with `sd` and finite-draw `mc_se`. The percentile
#' limits of the draws are kept only as `percentile_lower/upper` diagnostics.
#' `block_length` implements a circular moving-block bootstrap over years.
#' Ensemble summaries pool members: `n_draws` is the number of members, `sd`
#' the between-member sd, and `lower/median/upper` member quantiles
#' (dispersion, not a confidence interval). Monte Carlo never clips invalid
#' parameter draws silently. `R` must be at least 200 for bootstrap/Monte
#' Carlo so `mc_se` is meaningful. The caller's RNG stream is preserved.
#' Decomposition (`method="decompose"`) reports degrees-of-freedom-corrected
#' variance components: `between_fraction_corrected` is centred near 0 under
#' a pure-noise null, the raw fraction carries its null expectation
#' `(g-1)/(N-1)`, and `between_fraction_jackknife_se` is a delete-one-group
#' jackknife SE (groups are the independent units; it is `NA` with the reason
#' in `status` when no valid jackknife exists, e.g. fewer than 3 groups).
#' GCM/SSP confounding or nesting (each GCM under a single SSP) is flagged in
#' `status` and `diagnostics$design_flags`; fractions are not additive across
#' sources, and the SE is a scale, not a Wald interval calibration at small
#' group counts.
#'
#' @param object Supported result object, or a list of compatible objects for `ensemble`.
#' @param sources Uncertainty source labels, validated per method:
#'   bootstrap `"years"`, ensemble `"members"`, Monte Carlo `"parameters"`,
#'   decompose any of `"gcm"`, `"member"`, `"ssp"`. `NULL` (default) selects
#'   the method's sources.
#' @param method `bootstrap`, `monte_carlo`, `ensemble`, or `decompose`.
#' @param R Number of bootstrap/Monte Carlo draws (minimum 200).
#' @param block_length Optional moving-block length in years for bootstrap.
#' @param distributions Named Monte Carlo distribution specifications.
#' @param conf Interval level.
#' @param seed Reproducibility seed recorded in the result.
#' @param parallel Parallel execution request; must be `FALSE`.
#' @param ... Method options. Monte Carlo requires `recompute`; ensemble may use `metric`.
#' @return An S3 `acr_uncertainty` object.
#' @export
#' @seealso [climaterisk_probability()], [climaterisk_scenario()], [climaterisk_bayes_risk()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_uncertainty.R`.
#' @references
#'
#'   Efron, B. and Tibshirani, R. J. (1993). An Introduction to
#'   the Bootstrap. Chapman and Hall/CRC.
#'
#'   Wilson, E. B. (1927). Probable inference, the law of
#'   succession, and statistical inference. Journal of the American
#'   Statistical Association, 22(158), 209-212.
#'
#'   Hawkins, E. and Sutton, R. (2009). The potential to narrow
#'   uncertainty in regional climate predictions. Bulletin of the
#'   American Meteorological Society, 90(8), 1095-1107.
#' @examples
#'
#' w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
#'                            package = "agriClimateRisk"))
#' w <- climaterisk_weather(
#'   w0, station = "station",
#'   variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
#'   units = c(tmin = "degC", tmax = "degC", precip = "mm"))
#' ev <- climaterisk_extremes(
#'   w, climaterisk_hazard("heat", "heat", threshold = 36,
#'                         duration = 3))
#' r <- climaterisk_probability(ev, method = "wilson", min_n = 1)
#' u <- climaterisk_uncertainty(r, method = "bootstrap", R = 200,
#'                              seed = 1)
#' u$summary
climaterisk_uncertainty <- function(
  object,
  sources = NULL,
  method = c("bootstrap", "monte_carlo", "ensemble", "decompose"),
  R = 1000L,
  block_length = NULL,
  distributions = NULL,
  conf = 0.95,
  seed = 20260831L,
  parallel = FALSE,
  ...
) {
  method<-.acr_match_arg(method,c("bootstrap","monte_carlo","ensemble","decompose"),"method")
  if(!is.numeric(R)||length(R)!=1L||!is.finite(R)||R<1||R!=as.integer(R)) .acr_abort("{.arg R} must be one positive integer.")
  if(method %in% c("bootstrap","monte_carlo") && R<200L)
    .acr_abort("{.arg R} must be at least 200 for bootstrap/Monte Carlo so the finite-draw mc_se is meaningful (got {R}); increase R instead of reporting a degenerate interval.")
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  if(!is.numeric(seed)||length(seed)!=1L||!is.finite(seed)||seed<0||seed>.Machine$integer.max||seed!=as.integer(seed)) .acr_abort("{.arg seed} must be one non-negative integer.")
  allowed_sources<-switch(method, bootstrap="years", ensemble="members",
                          monte_carlo="parameters", decompose=c("gcm","member","ssp"))
  if(is.null(sources)) sources<-allowed_sources
  if(!is.character(sources)||!length(sources)||anyNA(sources)||any(!nzchar(sources))) .acr_abort("{.arg sources} must contain non-empty labels.")
  bad_sources<-setdiff(sources,allowed_sources)
  if(length(bad_sources)) .acr_abort("sources for method='{method}' must be selected from: {paste(allowed_sources,collapse=', ')} (got: {paste(bad_sources,collapse=', ')}). Free-text source labels are not recorded as audited uncertainty sources.")
  if(!is.logical(parallel)||length(parallel)!=1L||is.na(parallel)) .acr_abort("{.arg parallel} must be one non-missing logical value.")
  if(isTRUE(parallel)) .acr_abort("Parallel uncertainty execution remains disabled until cross-platform local validation is completed; use parallel=FALSE.")
  dots<-list(...);unknown<-setdiff(names(dots),c("recompute","metric"));if(length(unknown)) .acr_abort("Unknown arguments in ...: {paste(unknown,collapse=', ')}.")
  # Force caller promises before reseeding: otherwise a lazy argument such as
  # climaterisk_uncertainty(mk(rnorm(20)), ...) would be evaluated under the
  # package seed (identical draws every call) instead of the caller's stream.
  force(object); force(distributions)
  .acr_with_seed(seed, function() {
    if(method=="decompose") {
      summary <- .acr_scenario_decompose(object, sources)
      return(.acr_new_s3("acr_uncertainty", summary=summary, draws=NULL, sources=sources, method=method, distributions=NULL, sensitivity=NULL, seed=as.integer(seed),
        diagnostics=list(R=nrow(object$scenario_metadata), conf=conf, block_length=NULL, parallel=FALSE, clipping="none",
          decomposition="method-of-moments variance components with df correction; between_fraction_corrected is centred near 0 under a pure-noise null; raw between_fraction has null expectation (g-1)/(N-1), reported per row; fractions are not additive across sources; member is nested within gcm; gcm/ssp confounding or nesting is flagged in status/design_flags",
          jackknife_se="delete-one-group jackknife over whole groups (independent units), sqrt(((g-1)/g)*sum((theta_(-i)-theta_(.))^2)); NA with reason in status when unavailable (fewer than 3 groups, zero variance, no within-group df, degenerate delete-group replicate, crossed ssp groups sharing gcm); scale only, not a Wald calibration at small g",
          design_flags=attr(summary, "design_flags"),
          estimand="future_value_spread_by_source (identical SS for delta, baseline is a per-stratum constant)"),
        provenance=.acr_provenance("climaterisk_uncertainty", .acr_hash(object$provenance))))
    }
    if(method=="bootstrap") {
      draws<-.acr_bootstrap_draws(object,as.integer(R),conf,block_length)
      summary<-.acr_bootstrap_summary(draws,conf)
      n_deg<-sum(summary$status %in% c("zero_events","all_events","small_n"))
      if(n_deg) .acr_warn("{n_deg} bootstrap stratum/strata have zero/all events or n<10 cases: the reported Wilson interval remains non-degenerate, but read it (and mc_se) rather than the point estimate; percentile limits are diagnostics only.")
      diagnostics<-list(R=as.integer(R),conf=conf,block_length=block_length,parallel=FALSE,clipping="none",
        resampling_unit=if(is.null(block_length)) "year_cluster_joint_across_strata" else "circular_moving_block_of_years_joint_across_strata",
        n_year_clusters=attr(draws,"n_year_clusters"),
        estimand="stratum_specific_probability_site_sowing_stage_hazard",
        interval_method="wilson_on_original_counts",
        interval_coverage_note="Wilson exact coverage 0.914-0.979 at nominal 95% on validated grid n={5,10,20,30}, p={0.05,...,0.8}.",
        mc_se_definition="sd(draws)/sqrt(R): finite-draw error of the bootstrap mean, not sampling SE")
    } else if(method=="monte_carlo") {
      draws<-.acr_monte_carlo_draws(object,distributions,as.integer(R),dots$recompute)
      summary<-.acr_quantile_summary(draws,conf)
      summary$interval_method<-"monte_carlo_percentile"
      summary$status<-ifelse(summary$degenerate,"degenerate_draws","ok")
      if(any(summary$degenerate)) .acr_warn("Monte Carlo draws are degenerate (sd=0 or single draw) for at least one metric; the interval is a point and status='degenerate_draws'.")
      diagnostics<-list(R=as.integer(R),conf=conf,block_length=NULL,parallel=FALSE,clipping="none",
        estimand="user_recomputed_metric_under_independent_parameter_draws",
        parameter_dependence="independent_draws_only_no_correlation_model",
        mc_se_definition="sd(draws)/sqrt(R)")
    } else {
      draws<-.acr_ensemble_draws(object,dots$metric)
      summary<-.acr_quantile_summary(draws,conf)
      summary$n_members<-summary$n_draws
      summary$interval_method<-"member_dispersion_quantiles_not_confidence_interval"
      summary$status<-ifelse(summary$n_members<5L,"small_ensemble_dispersion_only",
                      ifelse(summary$degenerate,"degenerate_identical_members","ok"))
      if(any(summary$n_members<5L)) .acr_warn("Ensemble has fewer than 5 members: lower/median/upper are between-member dispersion (min/median/max-like), not a confidence interval; n_members and sd are reported per stratum.")
      diagnostics<-list(R=attr(draws,"n_members"),conf=conf,block_length=NULL,parallel=FALSE,clipping="none",
        estimand="between_member_dispersion_of_member_probabilities",
        interval_method="member_dispersion_quantiles_not_confidence_interval",
        dropped_noncommon_strata=attr(draws,"dropped_strata"),
        mc_se_definition="sd(members)/sqrt(n_members): standard error of the ensemble mean across members")
    }
    prov_input <- if(method=="ensemble") lapply(object,function(o)o$provenance) else object$provenance
    .acr_new_s3("acr_uncertainty",summary=summary,draws=draws,sources=sources,method=method,distributions=distributions,sensitivity=NULL,seed=as.integer(seed),
      diagnostics=diagnostics,provenance=.acr_provenance("climaterisk_uncertainty",.acr_hash(prov_input)))
  })
}

#' @exportS3Method
print.acr_uncertainty<-function(x,...) .acr_compact_print(x,"acr_uncertainty",c(paste0("method: ",x$method),paste0("summary rows: ",nrow(x$summary)),paste0("seed: ",x$seed)))
#' @exportS3Method
summary.acr_uncertainty<-function(object,...) object$summary
#' @exportS3Method
as.data.frame.acr_uncertainty<-function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$summary,row.names=row.names,optional=optional)

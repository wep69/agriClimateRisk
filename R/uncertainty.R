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
  .acr_abort("Bootstrap in version 0.7.0 supports acr_risk, acr_completion, and acr_compound objects. Sowing decisions should bootstrap their component outcomes before decision ranking.")
}

.acr_bootstrap_draws <- function(object,R,conf,block_length=NULL) {
  z<-.acr_uncertainty_case_data(object)
  if(!is.null(block_length)) {
    if(!is.numeric(block_length)||length(block_length)!=1L||!is.finite(block_length)||block_length<1||block_length!=as.integer(block_length)) .acr_abort("{.arg block_length} must be NULL or one positive integer.")
    .acr_warn("Version 0.7.0 records block_length but uses whole-year/exposure resampling; within-year moving-block bootstrap is not yet activated.")
  }
  group_cols<-intersect(c(".site_id","sowing_key","hazard_id","metric"),names(z))
  if(!length(group_cols)) group_cols<-"metric"
  key <- .acr_group_key(z, group_cols); sp <- split(seq_len(nrow(z)), key)
  rows<-list();k<-0L
  for(g in seq_along(sp)) {
    ii<-sp[[g]]; zz<-z[ii,,drop=FALSE]; n<-nrow(zz)
    for(r in seq_len(R)) {
      jj<-sample.int(n,n,replace=TRUE); k<-k+1L
      base<-zz[1,group_cols,drop=FALSE]; rows[[k]]<-cbind(tibble::tibble(draw=r),base,tibble::tibble(value=mean(zz$outcome[jj])))
    }
  }
  tibble::as_tibble(do.call(rbind,rows))
}

.acr_draw_distribution <- function(spec,R,name) {
  if(!is.list(spec)||is.null(spec$dist)) .acr_abort("Each distribution spec must be a list containing dist.")
  dist<-.acr_match_arg(as.character(spec$dist),c("normal","uniform","beta","triangular"),paste0("distribution for ",name))
  if(dist=="normal") {
    if(any(vapply(c("mean","sd"),function(nm)is.null(spec[[nm]])||!is.numeric(spec[[nm]])||length(spec[[nm]])!=1L||!is.finite(spec[[nm]]),logical(1)))||spec$sd<=0) .acr_abort("Normal distributions require finite mean and positive sd.")
    x<-stats::rnorm(R,spec$mean,spec$sd)
  } else if(dist=="uniform") {
    if(is.null(spec$min)||is.null(spec$max)||!is.finite(spec$min)||!is.finite(spec$max)||spec$max<=spec$min) .acr_abort("Uniform distributions require finite min < max.")
    x<-stats::runif(R,spec$min,spec$max)
  } else if(dist=="beta") {
    if(is.null(spec$shape1)||is.null(spec$shape2)||spec$shape1<=0||spec$shape2<=0) .acr_abort("Beta distributions require positive shape1 and shape2.")
    x<-stats::rbeta(R,spec$shape1,spec$shape2)
  } else {
    if(is.null(spec$min)||is.null(spec$mode)||is.null(spec$max)||!all(is.finite(c(spec$min,spec$mode,spec$max)))||spec$min>spec$mode||spec$mode>spec$max||spec$max<=spec$min) .acr_abort("Triangular distributions require min <= mode <= max and min < max.")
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
  if(inherits(o,"acr_compound")) {z<-o$joint_summary;z$metric<-"compound_probability";z$value<-z$probability;return(z[,c("metric","value"),drop=FALSE])}
  if(inherits(o,"acr_sowing")) {
    z<-o$candidates; metrics<-if(is.null(metric))c("completion_probability",grep("^risk_",names(z),value=TRUE))else metric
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

.acr_ensemble_draws <- function(object,metric=NULL) {
  if(!is.list(object)||length(object)<2L) .acr_abort("Ensemble uncertainty requires a list of at least two compatible result objects.")
  cls<-vapply(object,function(z)class(z)[1],character(1));if(length(unique(cls))!=1L).acr_abort("All ensemble objects must share the same primary result class.")
  sig<-vapply(object,.acr_ensemble_signature,character(1));if(length(unique(sig))!=1L).acr_abort("Ensemble result definitions are not scientifically compatible; harmonize crop/hazard/decision definitions before summarizing member spread.")
  labs<-names(object);if(is.null(labs)||any(!nzchar(labs)))labs<-paste0("member_",seq_along(object))
  tabs<-lapply(seq_along(object),function(i){z<-.acr_metric_table(object[[i]],metric);z$member<-labs[i];z})
  all<-tibble::as_tibble(do.call(rbind,tabs));keys<-setdiff(names(all),c("value","member"))
  # Keep only strata present in every member.
  all$.key<-do.call(paste,c(all[keys],sep="\r"));cnt<-table(all$.key);keep<-names(cnt)[cnt==length(object)];all<-all[all$.key%in%keep,,drop=FALSE]
  if (!nrow(all)) .acr_abort("No common comparable ensemble strata remain across members.")
  all$draw<-match(all$member,labs);all$.key<-NULL;all
}



.acr_scenario_decompose <- function(object, sources) {
  if (!inherits(object, "acr_scenario")) .acr_abort("method='decompose' requires an acr_scenario object in version 0.7.0.")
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
      if (nrow(zz) < 2L) next
      groups <- split(zz$value, as.character(zz[[ss]]))
      groups <- groups[vapply(groups, length, integer(1)) > 0L]
      if (length(groups) < 2L) next
      allv <- unlist(groups, use.names = FALSE); overall <- mean(allv)
      total_ss <- sum((allv - overall)^2)
      between_ss <- sum(vapply(groups, function(v) length(v) * (mean(v) - overall)^2, numeric(1)))
      within_ss <- sum(vapply(groups, function(v) sum((v - mean(v))^2), numeric(1)))
      denom <- length(allv) - 1L
      k <- k + 1L
      rows[[k]] <- cbind(first, tibble::tibble(
        source = ss, n_members = length(allv), n_groups = length(groups),
        total_variance = if (denom > 0L) total_ss/denom else NA_real_,
        between_variance = if (denom > 0L) between_ss/denom else NA_real_,
        within_variance = if (denom > 0L) within_ss/denom else NA_real_,
        between_fraction = if (total_ss > 0) between_ss/total_ss else NA_real_,
        within_fraction = if (total_ss > 0) within_ss/total_ss else NA_real_
      ))
    }
  }
  if (!length(rows)) .acr_abort("Scenario decomposition requires at least two groups with finite values for a requested source.")
  tibble::as_tibble(do.call(rbind, rows))
}

#' Propagate uncertainty in agroclimatic risk results
#'
#' Version 0.7.0 implements whole-exposure bootstrap, explicit Monte Carlo
#' propagation through a user-supplied recomputation function, and ensemble
#' spread across compatible result objects. It never clips scientifically
#' invalid parameter draws silently and always records the random seed.
#'
#' @param object Supported result object, or a list of compatible objects for `ensemble`.
#' @param sources Character labels for uncertainty sources.
#' @param method `bootstrap`, `monte_carlo`, `ensemble`, or `decompose`.
#' @param R Number of bootstrap/Monte Carlo draws.
#' @param block_length Optional block length. Whole exposure/year is the default resampling unit.
#' @param distributions Named Monte Carlo distribution specifications.
#' @param conf Interval level.
#' @param seed Reproducibility seed recorded in the result.
#' @param parallel Parallel execution request. Version 0.7.0 requires `FALSE` pending cross-platform validation.
#' @param ... Method options. Monte Carlo requires `recompute`; ensemble may use `metric`.
#' @return An S3 `acr_uncertainty` object.
#' @export
climaterisk_uncertainty <- function(
  object,
  sources = c("years"),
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
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  if(!is.numeric(seed)||length(seed)!=1L||!is.finite(seed)||seed<0||seed>.Machine$integer.max) .acr_abort("{.arg seed} must be a non-negative integer-compatible scalar.")
  if(!is.character(sources)||!length(sources)||anyNA(sources)||any(!nzchar(sources))) .acr_abort("{.arg sources} must contain non-empty labels.")
  if(!is.logical(parallel)||length(parallel)!=1L||is.na(parallel)) .acr_abort("{.arg parallel} must be one non-missing logical value.")
  if(isTRUE(parallel)) .acr_abort("Parallel uncertainty execution remains disabled in version 0.7.0 until cross-platform local validation is completed; use parallel=FALSE.")
  dots<-list(...);unknown<-setdiff(names(dots),c("recompute","metric"));if(length(unknown)) .acr_abort("Unknown arguments in ...: {paste(unknown,collapse=', ')}.")
  set.seed(as.integer(seed))
  if(method=="decompose") {
    summary <- .acr_scenario_decompose(object, sources)
    return(.acr_new_s3("acr_uncertainty", summary=summary, draws=NULL, sources=sources, method=method, distributions=NULL, sensitivity=summary, seed=as.integer(seed),
      diagnostics=list(R=nrow(object$scenario_metadata), conf=conf, block_length=NULL, parallel=FALSE, clipping="none", decomposition="source-wise exact between/within sum-of-squares partition; fractions are not additive across different sources"),
      provenance=.acr_provenance("climaterisk_uncertainty", .acr_hash(object$provenance))))
  }
  if(method=="bootstrap") draws<-.acr_bootstrap_draws(object,as.integer(R),conf,block_length)
  else if(method=="monte_carlo") draws<-.acr_monte_carlo_draws(object,distributions,as.integer(R),dots$recompute)
  else draws<-.acr_ensemble_draws(object,dots$metric)
  summary<-.acr_quantile_summary(draws,conf)
  prov_input <- if(method=="ensemble") lapply(object,function(o)o$provenance) else object$provenance
  .acr_new_s3("acr_uncertainty",summary=summary,draws=draws,sources=sources,method=method,distributions=distributions,sensitivity=NULL,seed=as.integer(seed),
    diagnostics=list(R=if(method=="ensemble")length(unique(draws$member))else as.integer(R),conf=conf,block_length=block_length,parallel=FALSE,clipping="none"),provenance=.acr_provenance("climaterisk_uncertainty",.acr_hash(prov_input)))
}

#' @exportS3Method
print.acr_uncertainty<-function(x,...) .acr_compact_print(x,"acr_uncertainty",c(paste0("method: ",x$method),paste0("summary rows: ",nrow(x$summary)),paste0("seed: ",x$seed)))
#' @exportS3Method
summary.acr_uncertainty<-function(object,...) object$summary
#' @exportS3Method
as.data.frame.acr_uncertainty<-function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$summary,row.names=row.names,optional=optional)

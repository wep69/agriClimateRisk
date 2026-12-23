.acr_compound_key_cols <- function(events) {
  cols <- c(".site_id","year","sowing_id")
  cols <- cols[vapply(cols, function(nm) all(vapply(events,function(e) nm %in% names(e$exposure),logical(1))), logical(1))]
  # Fase 1: when exposures are stage-aligned, a compound case must share a
  # common stage; disjoint stages have no common case (formerly the stage
  # was collapsed away and disjoint-stage hazards produced a joint n>0).
  stage_aligned <- all(vapply(events, function(e)
    "stage_id" %in% names(e$exposure) && any(!is.na(e$exposure$stage_id)), logical(1)))
  if (stage_aligned) cols <- c(cols, "stage_id")
  cols
}

.acr_compound_case_key <- function(df, cols) {
  if (!length(cols)) return(rep("all",nrow(df)))
  z <- df[cols]
  for (nm in names(z)) z[[nm]][is.na(z[[nm]])] <- ""
  do.call(paste,c(z,sep="\r"))
}

# Matching enumerates combinations with pruning and an explicit examined-
# combination cap; the former expand.grid materialised all pairs with no
# guardrail (500x500 events = 250,000 rows before any check).
.acr_match_cap <- 2000000L

.acr_match_concurrent_combo <- function(evlist, window) {
  if (any(vapply(evlist,nrow,integer(1))==0L)) return(NULL)
  total <- prod(vapply(evlist, nrow, numeric(1)))
  if (total > .acr_match_cap)
    .acr_abort("Compound matching would examine {format(total, scientific=FALSE)} event combinations in one case (cap {( .acr_match_cap)}); narrow the stage/window or aggregate frequent hazards before compound matching.")
  rows <- list(); k <- 0L; examined <- 0L
  chosen <- vector("list", length(evlist))
  recurse <- function(j, cur_start, cur_end) {
    if (j > length(evlist)) {
      starts <- as.Date(vapply(chosen,function(z)as.character(z$event_start[1]),character(1)))
      ends <- as.Date(vapply(chosen,function(z)as.character(z$event_end[1]),character(1)))
      overlap_start <- max(starts); overlap_end <- min(ends)
      gap <- max(0L, as.integer(overlap_start-overlap_end))
      if (gap <= window) {
        k <<- k+1L
        rows[[k]] <<- tibble::tibble(match_id=k,compound_start=min(starts),compound_end=max(ends),overlap_start=overlap_start,overlap_end=overlap_end,gap_days=gap,
          component_event_ids=paste(vapply(chosen,function(z)z$event_id[1],character(1)),collapse=";"),
          component_hazards=paste(vapply(chosen,function(z)z$hazard_id[1],character(1)),collapse=";"),
          severity_sum=sum(vapply(chosen,function(z)z$severity[1],numeric(1)),na.rm=TRUE),
          severity_sum_status="sum_across_hazards_may_mix_units_do_not_interpret_without_units")
      }
      return(invisible(NULL))
    }
    ev <- evlist[[j]]
    for (i in seq_len(nrow(ev))) {
      examined <<- examined + 1L
      if (examined > .acr_match_cap)
        .acr_abort("Compound matching exceeded the examined-combination cap ({( .acr_match_cap)}) in one case; narrow the stage/window or aggregate frequent hazards.")
      st <- ev$event_start[i]; en <- ev$event_end[i]
      ns <- if (is.null(cur_start)) st else max(cur_start, st)
      ne <- if (is.null(cur_end)) en else min(cur_end, en)
      # Prune: even the current partial overlap gap already exceeds window.
      if (max(0L, as.integer(ns-ne)) > window) next
      chosen[[j]] <<- ev[i,,drop=FALSE]
      recurse(j+1L, ns, ne)
    }
    invisible(NULL)
  }
  recurse(1L, NULL, NULL)
  if(length(rows)) tibble::as_tibble(do.call(rbind,rows)) else NULL
}

.acr_match_sequential_combo <- function(evlist, order_ids, window) {
  if (any(vapply(evlist,nrow,integer(1))==0L)) return(NULL)
  pos <- match(order_ids, vapply(evlist,function(z)z$hazard_id[1],character(1)))
  if(anyNA(pos)) .acr_abort("{.arg order} contains hazard IDs not found in x.")
  evlist <- evlist[pos]
  total <- prod(vapply(evlist, nrow, numeric(1)))
  if (total > .acr_match_cap)
    .acr_abort("Compound matching would examine {format(total, scientific=FALSE)} event combinations in one case (cap {( .acr_match_cap)}); narrow the stage/window or aggregate frequent hazards before compound matching.")
  rows<-list();k<-0L;examined<-0L
  chosen <- vector("list", length(evlist)); gaps <- integer(max(0L,length(evlist)-1L))
  recurse <- function(j, prev_end) {
    if (j > length(evlist)) {
      k<<-k+1L
      starts<-as.Date(vapply(chosen,function(z)as.character(z$event_start[1]),character(1)))
      ends<-as.Date(vapply(chosen,function(z)as.character(z$event_end[1]),character(1)))
      rows[[k]]<<-tibble::tibble(match_id=k,compound_start=min(starts),compound_end=max(ends),overlap_start=as.Date(NA),overlap_end=as.Date(NA),gap_days=if(length(gaps))max(gaps)else 0L,
        component_event_ids=paste(vapply(chosen,function(z)z$event_id[1],character(1)),collapse=";"),component_hazards=paste(order_ids,collapse=";"),
        severity_sum=sum(vapply(chosen,function(z)z$severity[1],numeric(1)),na.rm=TRUE),
        severity_sum_status="sum_across_hazards_may_mix_units_do_not_interpret_without_units")
      return(invisible(NULL))
    }
    ev <- evlist[[j]]
    for (i in seq_len(nrow(ev))) {
      examined <<- examined + 1L
      if (examined > .acr_match_cap)
        .acr_abort("Compound matching exceeded the examined-combination cap ({( .acr_match_cap)}) in one case; narrow the stage/window or aggregate frequent hazards.")
      if (j > 1L) {
        gap <- as.integer(ev$event_start[i] - prev_end)
        if (gap < 0L || gap > window) next
        gaps[j-1L] <<- gap
      }
      chosen[[j]] <<- ev[i,,drop=FALSE]
      recurse(j+1L, ev$event_end[i])
    }
    invisible(NULL)
  }
  recurse(1L, NULL)
  if(length(rows)) tibble::as_tibble(do.call(rbind,rows)) else NULL
}

#' Evaluate concurrent, sequential, or conditional compound hazards
#'
#' Matches events only within exposures that are valid for every component
#' hazard. Concurrent events overlap in time, with optional day tolerance.
#' Sequential events must follow an explicit order within the supplied window.
#' Cases are common valid exposures sharing site, year, sowing and (when
#' stage-aligned) stage; `joint_summary` is stratified by site/sowing/stage,
#' never silently pooled. Dependence output reports, per stratum, the joint
#' probability with a Wilson interval, the marginal-product expectation under
#' case-level independence, the both-occurred probability, and (for two
#' hazards) phi and the odds ratio with intervals. Phi measures case-level
#' co-occurrence, not temporal overlap: hazards in different months of the
#' same cases can have phi=1 with zero concurrent joint probability, which is
#' why both quantities are reported. `conditional_probability` is
#' P(compound match within the declared relation/window | first hazard
#' occurred in the case), with a Wilson interval; it is not the unconditional
#' P(later hazard | first hazard) unless the window covers the whole case.
#' Gap semantics: concurrent `gap_days = max(0, latest start - earliest end)`
#' (adjacent intervals have gap 1); sequential `gap = next start - previous
#' end` (same-day handover gap 0, adjacent gap 1), required in `[0, window]`.
#' Copula modeling is not enabled in this function; empirical
#' dependence with intervals is the supported inference here, and its
#' limits are declared in `diagnostics`. For copula dependence with
#' tail-dependence reporting use [climaterisk_dependence()].
#'
#' @param x List of at least two `acr_event` objects.
#' @param relation `concurrent`, `sequential`, or `conditional`.
#' @param window Non-negative tolerance/gap in days.
#' @param order Hazard-ID order for sequential/conditional relationships.
#' @param method `logical`, `empirical`, or `run`. `copula` errors in this function; use [climaterisk_dependence()] for copulas.
#' @param copula_family Reserved copula-family label.
#' @param stage Optional stage ID filter applied to all component event/exposure tables.
#' @param backend Native backend.
#' @param conf Interval level for joint/conditional/dependence intervals.
#' @param ... Reserved.
#' @return An S3 `acr_compound` object.
#' @export
#' @seealso [climaterisk_extremes()], [climaterisk_probability()], [climaterisk_dependence()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_compound.R`.
#' @references
#'
#'   Zscheischler, J. et al. (2018). Future climate risk from
#'   compound events. Nature Climate Change, 8, 469-477.
#'
#'   Wilson, E. B. (1927). Probable inference, the law of
#'   succession, and statistical inference. Journal of the American
#'   Statistical Association, 22(158), 209-212.
#' @examples
#'
#' w0 <- read.csv(system.file("extdata", "acr_demo_semiarid.csv",
#'                            package = "agriClimateRisk"))
#' w <- climaterisk_weather(
#'   w0, station = "station",
#'   variables = c(tmin = "tmin", tmax = "tmax", precip = "precip"),
#'   units = c(tmin = "degC", tmax = "degC", precip = "mm"))
#' heat_ev <- climaterisk_extremes(
#'   w, climaterisk_hazard("heat", "heat", threshold = 36,
#'                         duration = 3, hazard_id = "heat36"))
#' dry_ev <- climaterisk_extremes(
#'   w, climaterisk_hazard("dry spell", "dry_spell", threshold = 1,
#'                         duration = 7, hazard_id = "dry7"))
#' cp <- climaterisk_compound(list(heat_ev, dry_ev),
#'                            relation = "concurrent")
#' cp$joint_summary
#' cp$dependence
climaterisk_compound <- function(
  x,
  relation = c("concurrent", "sequential", "conditional"),
  window = 0L,
  order = NULL,
  method = c("logical", "empirical", "run", "copula"),
  copula_family = "auto",
  stage = NULL,
  backend = "native",
  conf = 0.95,
  ...
) {
  if(!is.list(x)||length(x)<2L||any(!vapply(x,inherits,logical(1),"acr_event"))) .acr_abort("{.arg x} must be a list of at least two acr_event objects.")
  relation<-.acr_match_arg(relation,c("concurrent","sequential","conditional"),"relation")
  method<-.acr_match_arg(method,c("logical","empirical","run","copula"),"method")
  if(method=="copula") .acr_abort("Copula modeling is not enabled. Use the empirical compound output with dependence intervals (expected-under-independence, phi/odds-ratio intervals); a copula backend requires separate validation before activation.")
  if(backend!="native") .acr_abort("Only backend='native' is implemented for compound events.")
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  if(length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  if(!is.numeric(window)||length(window)!=1L||!is.finite(window)||window<0||window!=as.integer(window)) .acr_abort("{.arg window} must be one non-negative integer number of days.")
  window<-as.integer(window)
  ids<-vapply(x,function(e)e$hazard@hazard_id,character(1))
  if(anyDuplicated(ids)) .acr_abort("Compound components must have unique hazard IDs.")
  crop_ids<-unique(stats::na.omit(vapply(x,function(e)if(is.null(e$crop_id))NA_character_ else as.character(e$crop_id),character(1))))
  if(length(crop_ids)>1L) .acr_abort("Compound components must refer to the same crop/cultivar definition.")
  # Balance and weather-derived events may have different immediate hashes, so compatibility is enforced through shared exposure keys and crop semantics.
  if(!is.null(stage)) {
    if(!is.character(stage)||!length(stage)||anyNA(stage)||any(!nzchar(stage))) .acr_abort("{.arg stage} must contain non-empty stage IDs.")
    x<-lapply(x,function(e){z<-e;if(nrow(z$events))z$events<-z$events[z$events$stage_id%in%stage,,drop=FALSE];if(nrow(z$exposure))z$exposure<-z$exposure[z$exposure$stage_id%in%stage,,drop=FALSE];z})
  }
  if(relation %in% c("sequential","conditional")) {
    if(is.null(order)) order<-ids
    if(!is.character(order)||length(order)!=length(ids)||!setequal(order,ids)||anyDuplicated(order)) .acr_abort("Sequential/conditional {.arg order} must list every hazard ID exactly once.")
  } else if(!is.null(order)) .acr_warn("{.arg order} is ignored for concurrent compound events.")
  keycols<-.acr_compound_key_cols(x)
  cases<-lapply(x,.acr_event_case_table)
  if(any(vapply(cases,nrow,integer(1))==0L)) .acr_abort("Every compound component must have at least one valid exposure.")
  keys<-lapply(cases,function(z)unique(.acr_compound_case_key(z,keycols)))
  common<-Reduce(intersect,keys)
  if(!length(common)) .acr_abort("No common valid exposures exist across the component hazards.")
  case_rows<-list(); match_rows<-list(); kc<-km<-0L
  for(key in common) {
    evlist<-lapply(x,function(e){z<-e$events;if(!nrow(z))return(z);z[.acr_compound_case_key(z,keycols)==key,,drop=FALSE]})
    mt<-if(relation=="concurrent") .acr_match_concurrent_combo(evlist,window) else .acr_match_sequential_combo(evlist,order,window)
    occurred<-!is.null(mt)&&nrow(mt)>0L
    first_case<-cases[[1]][.acr_compound_case_key(cases[[1]],keycols)==key,,drop=FALSE][1,,drop=FALSE]
    marg<-vapply(seq_along(cases),function(j){z<-cases[[j]];zz<-z[.acr_compound_case_key(z,keycols)==key,,drop=FALSE];any(zz$occurred)},logical(1))
    kc<-kc+1L
    row<-tibble::tibble(compound_case_id=kc,.site_id=first_case$.site_id,year=first_case$year,sowing_id=first_case$sowing_id,sowing_date=first_case$sowing_date,
      sowing_key=if("sowing_key" %in% names(first_case)) first_case$sowing_key else NA_character_,
      stage_id=if("stage_id" %in% names(first_case)) first_case$stage_id else NA_character_,
      compound_occurred=occurred)
    for(j in seq_along(ids)) row[[paste0("occurred_",ids[j])]]<-marg[j]
    case_rows[[kc]]<-row
    if(occurred) {
      mt$compound_case_id<-kc; mt$.site_id<-first_case$.site_id; mt$year<-first_case$year; mt$sowing_id<-first_case$sowing_id; mt$sowing_date<-first_case$sowing_date
      km<-km+1L;match_rows[[km]]<-mt
    }
  }
  case_tbl<-tibble::as_tibble(do.call(rbind,case_rows))
  matched<-if(length(match_rows))tibble::as_tibble(do.call(rbind,match_rows))else tibble::tibble()
  # Stratified joint summary (site x sowing x stage): no silent pooling.
  strat_cols <- c(".site_id","sowing_key","stage_id")
  strat_cols <- strat_cols[vapply(strat_cols, function(nm)
    nm %in% names(case_tbl) && any(!is.na(case_tbl[[nm]])), logical(1))]
  if (!length(strat_cols)) strat_cols <- ".site_id"
  first_id <- if (relation=="concurrent") ids[1] else order[1]
  joint_rows <- list(); dep_rows <- list()
  for (ii in split(seq_len(nrow(case_tbl)), .acr_group_key(case_tbl, strat_cols))) {
    z <- case_tbl[ii,,drop=FALSE]; n <- nrow(z); k <- sum(z$compound_occurred)
    ci <- .acr_wilson(k,n,conf)[1,]
    marg <- vapply(ids,function(id)mean(z[[paste0("occurred_",id)]]),numeric(1))
    both <- mean(Reduce(`&`, lapply(ids,function(id)z[[paste0("occurred_",id)]])))
    expected_indep <- prod(marg)
    first <- z[[paste0("occurred_",first_id)]]
    n_first <- sum(first); k_cond <- sum(z$compound_occurred & first)
    cond <- if (n_first>0L) k_cond/n_first else NA_real_
    cond_ci <- if (n_first>0L) .acr_wilson(k_cond,n_first,conf)[1,] else c(NA_real_,NA_real_)
    joint_rows[[length(joint_rows)+1L]] <- cbind(z[1,strat_cols,drop=FALSE], tibble::tibble(
      n=n, compound_events=k, probability=k/n,
      se=sqrt((k/n)*(1-k/n)/n), mc_se=NA_real_,
      lower=ci[1], upper=ci[2], conf=conf, interval_method="wilson",
      both_occurred_probability=both,
      expected_both_under_independence=expected_indep,
      excess_both_over_independence=both-expected_indep,
      conditional_probability=cond, conditional_n=n_first,
      conditional_lower=cond_ci[1], conditional_upper=cond_ci[2],
      conditional_definition="P(compound match within relation/window | first hazard occurred in case)",
      status=.acr_prob_status(k,n,10L)))
    for (j in seq_along(ids)) {
      kk <- sum(z[[paste0("occurred_",ids[j])]]); mci <- .acr_wilson(kk,n,conf)[1,]
      dep_rows[[length(dep_rows)+1L]] <- cbind(z[1,strat_cols,drop=FALSE], tibble::tibble(
        hazard_id=ids[j], n=n, events=kk, marginal_probability=marg[j],
        marginal_lower=mci[1], marginal_upper=mci[2],
        phi_with_other=NA_real_, phi_lower=NA_real_, phi_upper=NA_real_,
        odds_ratio=NA_real_, odds_ratio_lower=NA_real_, odds_ratio_upper=NA_real_,
        expected_both_under_independence=expected_indep,
        both_occurred_probability=both,
        phi_definition="case_level_cooccurrence_not_temporal_overlap",
        dependence_status="marginal_only"))
    }
    if (length(ids)==2L) {
      a<-as.numeric(z[[paste0("occurred_",ids[1])]]); b<-as.numeric(z[[paste0("occurred_",ids[2])]])
      phi <- if (stats::sd(a)>0&&stats::sd(b)>0) stats::cor(a,b) else NA_real_
      phi_lo <- phi_hi <- NA_real_
      # Fisher z is undefined at |phi|=1 (and cor() can return 1-1e-16 there,
      # which tanh() rounds back to a degenerate [1,1] interval): report the
      # interval as unavailable with a status flag, never as [1,1]/[-1,-1].
      phi_boundary <- is.finite(phi) && abs(phi) >= 1-1e-10
      if (is.finite(phi) && n>3L && !phi_boundary) {
        zz <- atanh(phi); sez <- 1/sqrt(n-3); zc <- stats::qnorm(1-(1-conf)/2)
        phi_lo <- tanh(zz-zc*sez); phi_hi <- tanh(zz+zc*sez)
      }
      n11<-sum(a==1&b==1); n10<-sum(a==1&b==0); n01<-sum(a==0&b==1); n00<-sum(a==0&b==0)
      corrected <- any(c(n11,n10,n01,n00)==0)
      cc <- if (corrected) 0.5 else 0
      or <- ((n11+cc)*(n00+cc))/((n10+cc)*(n01+cc))
      se_log_or <- sqrt(sum(1/(c(n11,n10,n01,n00)+cc)))
      zc <- stats::qnorm(1-(1-conf)/2)
      for (r in (length(dep_rows)-1L):length(dep_rows)) {
        dep_rows[[r]]$phi_with_other <- phi
        dep_rows[[r]]$phi_lower <- phi_lo; dep_rows[[r]]$phi_upper <- phi_hi
        dep_rows[[r]]$odds_ratio <- or
        dep_rows[[r]]$odds_ratio_lower <- exp(log(or)-zc*se_log_or)
        dep_rows[[r]]$odds_ratio_upper <- exp(log(or)+zc*se_log_or)
        dep_flags <- c(
          if (!is.finite(phi)) "phi_undefined_constant_marginal",
          if (phi_boundary) "phi_boundary_interval_unavailable",
          if (is.finite(phi) && !phi_boundary && n<=3L) "phi_interval_unavailable_small_n",
          if (corrected) "odds_ratio_haldane_corrected_zero_cell")
        dep_rows[[r]]$dependence_status <-
          if (length(dep_flags)) paste(dep_flags, collapse=";") else "ok"
      }
    }
  }
  joint <- tibble::as_tibble(do.call(rbind,joint_rows))
  dep <- tibble::as_tibble(do.call(rbind,dep_rows))
  .acr_new_s3("acr_compound",matched_events=matched,cases=case_tbl,relation=relation,joint_summary=joint,dependence=dep,hazard_ids=ids,order=if(relation=="concurrent")NULL else order,window=window,method=method,
    diagnostics=list(n_common_valid_exposures=nrow(case_tbl),stage_filter=stage,copula_family_requested=copula_family,backend=backend,conf=conf,
      estimand="compound_probability_by_site_sowing_stage_stratum",
      dependence_inference="wilson_joint_and_conditional; fisher_z_phi_interval; log_odds_ratio_interval; marginal_product_expected_under_independence",
      dependence_limitation="Empirical case-level dependence only; no copula/tail-dependence model is fitted. Phi is case co-occurrence, not temporal overlap.",
      gap_definition="concurrent: max(0, latest start - earliest end), adjacent=1; sequential: next start - previous end in [0, window], same-day=0, adjacent=1"),
    provenance=.acr_provenance("climaterisk_compound",.acr_hash(lapply(x,function(e)e$provenance))))
}

#' @exportS3Method
print.acr_compound<-function(x,...) .acr_compact_print(x,"acr_compound",c(paste0("relation: ",x$relation),paste0("hazards: ",paste(x$hazard_ids,collapse=", ")),paste0("valid cases: ",nrow(x$cases)),paste0("compound cases: ",sum(x$cases$compound_occurred))))
#' @exportS3Method
summary.acr_compound<-function(object,...) object$joint_summary
#' @exportS3Method
as.data.frame.acr_compound<-function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$matched_events,row.names=row.names,optional=optional)

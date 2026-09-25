.acr_compound_key_cols <- function(events) {
  cols <- c(".site_id","year","sowing_id")
  cols[vapply(cols, function(nm) all(vapply(events,function(e) nm %in% names(e$exposure),logical(1))), logical(1))]
}

.acr_compound_case_key <- function(df, cols) {
  if (!length(cols)) return(rep("all",nrow(df)))
  z <- df[cols]
  for (nm in names(z)) z[[nm]][is.na(z[[nm]])] <- ""
  do.call(paste,c(z,sep="\r"))
}

.acr_match_concurrent_combo <- function(evlist, window) {
  if (any(vapply(evlist,nrow,integer(1))==0L)) return(NULL)
  idx <- expand.grid(lapply(evlist, function(z) seq_len(nrow(z))), KEEP.OUT.ATTRS=FALSE, stringsAsFactors=FALSE)
  rows <- list(); k <- 0L
  for(i in seq_len(nrow(idx))) {
    chosen <- lapply(seq_along(evlist), function(j) evlist[[j]][idx[i,j],,drop=FALSE])
    starts <- as.Date(vapply(chosen,function(z)as.character(z$event_start[1]),character(1)))
    ends <- as.Date(vapply(chosen,function(z)as.character(z$event_end[1]),character(1)))
    overlap_start <- max(starts); overlap_end <- min(ends)
    gap <- max(0L, as.integer(overlap_start-overlap_end))
    if(gap <= window) {
      k<-k+1L
      rows[[k]]<-tibble::tibble(match_id=k,compound_start=min(starts),compound_end=max(ends),overlap_start=overlap_start,overlap_end=overlap_end,gap_days=gap,
        component_event_ids=paste(vapply(chosen,function(z)z$event_id[1],character(1)),collapse=";"),
        component_hazards=paste(vapply(chosen,function(z)z$hazard_id[1],character(1)),collapse=";"),
        severity_sum=sum(vapply(chosen,function(z)z$severity[1],numeric(1)),na.rm=TRUE))
    }
  }
  if(length(rows)) tibble::as_tibble(do.call(rbind,rows)) else NULL
}

.acr_match_sequential_combo <- function(evlist, order_ids, window) {
  if (any(vapply(evlist,nrow,integer(1))==0L)) return(NULL)
  pos <- match(order_ids, vapply(evlist,function(z)z$hazard_id[1],character(1)))
  if(anyNA(pos)) .acr_abort("{.arg order} contains hazard IDs not found in x.")
  evlist <- evlist[pos]
  idx <- expand.grid(lapply(evlist, function(z) seq_len(nrow(z))), KEEP.OUT.ATTRS=FALSE, stringsAsFactors=FALSE)
  rows<-list();k<-0L
  for(i in seq_len(nrow(idx))) {
    chosen<-lapply(seq_along(evlist),function(j)evlist[[j]][idx[i,j],,drop=FALSE])
    ok<-TRUE; gaps<-integer(max(0,length(chosen)-1L))
    if(length(chosen)>1L) for(j in seq_len(length(chosen)-1L)) {
      gap<-as.integer(chosen[[j+1]]$event_start[1]-chosen[[j]]$event_end[1])
      gaps[j]<-gap
      if(gap < 0L || gap > window) {ok<-FALSE;break}
    }
    if(ok) {
      k<-k+1L; starts<-as.Date(vapply(chosen,function(z)as.character(z$event_start[1]),character(1))); ends<-as.Date(vapply(chosen,function(z)as.character(z$event_end[1]),character(1)))
      rows[[k]]<-tibble::tibble(match_id=k,compound_start=min(starts),compound_end=max(ends),overlap_start=as.Date(NA),overlap_end=as.Date(NA),gap_days=if(length(gaps))max(gaps)else 0L,
        component_event_ids=paste(vapply(chosen,function(z)z$event_id[1],character(1)),collapse=";"),component_hazards=paste(order_ids,collapse=";"),severity_sum=sum(vapply(chosen,function(z)z$severity[1],numeric(1)),na.rm=TRUE))
    }
  }
  if(length(rows)) tibble::as_tibble(do.call(rbind,rows)) else NULL
}

#' Evaluate concurrent, sequential, or conditional compound hazards
#'
#' Matches events only within exposures that are valid for every component
#' hazard. Concurrent events overlap in time, with optional day tolerance.
#' Sequential events must follow an explicit order within the supplied window.
#' Conditional summaries report the empirical probability of all later hazards
#' given occurrence of the first hazard. Copula modeling is deliberately not a
#' default and is not enabled in the 0.7.0 core.
#'
#' @param x List of at least two `acr_event` objects.
#' @param relation `concurrent`, `sequential`, or `conditional`.
#' @param window Non-negative tolerance/gap in days.
#' @param order Hazard-ID order for sequential/conditional relationships.
#' @param method `logical`, `empirical`, or `run`. `copula` is reserved until a validated optional backend is selected.
#' @param copula_family Reserved copula-family label.
#' @param stage Optional stage ID filter applied to all component event/exposure tables.
#' @param backend Native backend in version 0.7.0.
#' @param ... Reserved.
#' @return An S3 `acr_compound` object.
#' @export
climaterisk_compound <- function(
  x,
  relation = c("concurrent", "sequential", "conditional"),
  window = 0L,
  order = NULL,
  method = c("logical", "empirical", "run", "copula"),
  copula_family = "auto",
  stage = NULL,
  backend = "native",
  ...
) {
  if(!is.list(x)||length(x)<2L||any(!vapply(x,inherits,logical(1),"acr_event"))) .acr_abort("{.arg x} must be a list of at least two acr_event objects.")
  relation<-.acr_match_arg(relation,c("concurrent","sequential","conditional"),"relation")
  method<-.acr_match_arg(method,c("logical","empirical","run","copula"),"method")
  if(method=="copula") .acr_abort("Copula modeling is intentionally not enabled in the 0.7.0 core. Use empirical compound-event output now; a copula backend requires separate local validation before activation.")
  if(backend!="native") .acr_abort("Version 0.7.0 implements backend='native' for compound events.")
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
    row<-tibble::tibble(compound_case_id=kc,.site_id=first_case$.site_id,year=first_case$year,sowing_id=first_case$sowing_id,sowing_date=first_case$sowing_date,compound_occurred=occurred)
    for(j in seq_along(ids)) row[[paste0("occurred_",ids[j])]]<-marg[j]
    case_rows[[kc]]<-row
    if(occurred) {
      mt$compound_case_id<-kc; mt$.site_id<-first_case$.site_id; mt$year<-first_case$year; mt$sowing_id<-first_case$sowing_id; mt$sowing_date<-first_case$sowing_date
      km<-km+1L;match_rows[[km]]<-mt
    }
  }
  case_tbl<-tibble::as_tibble(do.call(rbind,case_rows))
  matched<-if(length(match_rows))tibble::as_tibble(do.call(rbind,match_rows))else tibble::tibble()
  n<-nrow(case_tbl);k<-sum(case_tbl$compound_occurred);ci<-.acr_wilson(k,n,0.95)[1,]
  marginal<-vapply(ids,function(id)mean(case_tbl[[paste0("occurred_",id)]]),numeric(1))
  cond<-NA_real_
  if(relation%in%c("sequential","conditional")) {
    first<-case_tbl[[paste0("occurred_",order[1])]]
    cond<-if(sum(first)>0L)sum(case_tbl$compound_occurred & first)/sum(first)else NA_real_
  }
  joint<-tibble::tibble(n=n,compound_events=k,probability=k/n,lower=ci[1],upper=ci[2],conditional_probability=cond)
  dep<-tibble::tibble(hazard_id=ids,marginal_probability=as.numeric(marginal))
  if(length(ids)==2L) {
    a<-as.numeric(case_tbl[[paste0("occurred_",ids[1])]]);b<-as.numeric(case_tbl[[paste0("occurred_",ids[2])]])
    phi<-if(stats::sd(a)>0&&stats::sd(b)>0)stats::cor(a,b)else NA_real_
    dep$phi_with_other<-phi
  }
  .acr_new_s3("acr_compound",matched_events=matched,cases=case_tbl,relation=relation,joint_summary=joint,dependence=dep,hazard_ids=ids,order=if(relation=="concurrent")NULL else order,window=window,method=method,
    diagnostics=list(n_common_valid_exposures=n,stage_filter=stage,copula_family_requested=copula_family,backend=backend),provenance=.acr_provenance("climaterisk_compound",.acr_hash(lapply(x,function(e)e$provenance))))
}

#' @exportS3Method
print.acr_compound<-function(x,...) .acr_compact_print(x,"acr_compound",c(paste0("relation: ",x$relation),paste0("hazards: ",paste(x$hazard_ids,collapse=", ")),paste0("valid cases: ",nrow(x$cases)),paste0("compound cases: ",sum(x$cases$compound_occurred))))
#' @exportS3Method
summary.acr_compound<-function(object,...) object$joint_summary
#' @exportS3Method
as.data.frame.acr_compound<-function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$matched_events,row.names=row.names,optional=optional)

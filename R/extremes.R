.acr_event_input <- function(x, hazard) {
  if (inherits(x,"acr_weather")) return(list(data=x$data, hash=x$hash, weather_hash=x$hash, crop_id=NA_character_, source="weather"))
  if (inherits(x,"acr_balance")) return(list(data=x$daily, hash=.acr_hash(x$daily), weather_hash=x$provenance$input_hash, crop_id=x$provenance$crop_id, source="balance"))
  .acr_abort("{.arg x} must inherit from 'acr_weather' or 'acr_balance'.")
}

.acr_compare_hazard <- function(v, direction, threshold) {
  switch(direction,
    above = v > threshold,
    below = v < threshold,
    at_or_above = v >= threshold,
    at_or_below = v <= threshold,
    .acr_abort("Unsupported hazard direction {.val {direction}}.")
  )
}

.acr_eval_clause <- function(d, clause) {
  .acr_validate_clause(clause)
  v <- as.character(clause$variable)
  if (!v %in% names(d)) .acr_abort("Multivariate hazard clause requires variable {.val {v}}, which is absent from the input.")
  x <- d[[v]]
  if (clause$direction == "between") return(x >= clause$lower & x <= clause$upper)
  .acr_compare_hazard(x, clause$direction, clause$threshold)
}

.acr_hazard_flags <- function(d, h) {
  multi <- h@type %in% c("disease_favorable","lodging_proxy")
  if (!multi) {
    if (!h@variable %in% names(d)) .acr_abort("Hazard variable {.val {h@variable}} is not present in the input.")
    flag <- .acr_compare_hazard(d[[h@variable]], h@direction, h@threshold)
    return(list(flag=flag, valid=!is.na(flag), clause_flags=NULL, variables=h@variable))
  }
  clauses <- h@parameters$clauses
  flags <- lapply(clauses, function(cl) .acr_eval_clause(d, cl))
  mat <- do.call(cbind, flags)
  valid <- apply(!is.na(mat),1,all)
  flag <- apply(mat,1,function(z) if(anyNA(z)) NA else all(z))
  colnames(mat) <- vapply(clauses, function(cl) as.character(cl$variable), character(1))
  list(flag=flag, valid=valid, clause_flags=mat, variables=unique(vapply(clauses,function(cl)as.character(cl$variable),character(1))))
}

.acr_severity <- function(v, h) {
  if (h@aggregation=="duration") return(length(v))
  if (h@aggregation=="degree_excess") return(sum(pmax(v-h@threshold,0),na.rm=TRUE))
  if (h@aggregation=="degree_deficit") return(sum(pmax(h@threshold-v,0),na.rm=TRUE))
  if (h@aggregation=="stress_deficit") return(sum(pmax(h@threshold-v,0),na.rm=TRUE))
  if (h@aggregation=="max") return(max(v,na.rm=TRUE))
  if (h@aggregation=="min") return(min(v,na.rm=TRUE))
  sum(v,na.rm=TRUE)
}

#' Detect agroclimatic extreme, stress, and multivariate favorable events
#'
#' Detects scalar threshold/run events and version 0.7.0 multivariate
#' disease-favorable or lodging-proxy rules. Events can be aligned with dynamic
#' crop stages. Disease-favorable events are weather opportunities, not disease
#' incidence. Lodging-proxy events are not mechanistic lodging probabilities.
#'
#' @param x `acr_weather` or `acr_balance` object.
#' @param hazard `AcrHazard` definition.
#' @param crop Optional `AcrCrop` used for metadata/compatibility.
#' @param stages Optional `acr_stage` object used to restrict/label stage exposure.
#' @param method `threshold`, `runs`, or `eva`. EVA is scalar-only and requires `extRemes`.
#' @param eva Named settings for optional EVA.
#' @param backend `native` or `extRemes`.
#' @param na_policy Missing values break runs by default; `omit` is only allowed for single-step scalar events.
#' @param ... Reserved backend arguments.
#' @return An S3 `acr_event` object.
#' @export
climaterisk_extremes <- function(
  x,
  hazard,
  crop = NULL,
  stages = NULL,
  method = c("threshold", "runs", "eva"),
  eva = list(),
  backend = c("native", "extRemes"),
  na_policy = c("propagate", "break_run", "omit"),
  ...
) {
  if (!.acr_is_hazard(hazard)) .acr_abort("{.arg hazard} must be an AcrHazard.")
  if (!is.null(crop) && !.acr_is_crop(crop)) .acr_abort("{.arg crop} must be NULL or an AcrCrop.")
  if (!is.null(crop) && length(hazard@vulnerability) && length(names(hazard@vulnerability))) {
    bad_stage <- setdiff(names(hazard@vulnerability), crop@stages$stage_id)
    if (length(bad_stage)) .acr_abort("Hazard vulnerability references crop stages that do not exist: {paste(bad_stage, collapse=', ')}.")
  }
  method <- .acr_match_arg(method,c("threshold","runs","eva"),"method")
  backend <- .acr_match_arg(backend,c("native","extRemes"),"backend")
  na_policy <- .acr_match_arg(na_policy,c("propagate","break_run","omit"),"na_policy")
  multi <- hazard@type %in% c("disease_favorable","lodging_proxy")
  if (multi && (method=="eva" || backend=="extRemes")) .acr_abort("Extreme-value analysis is not defined for multivariate proxy rules in version 0.7.0.")
  if (na_policy=="omit" && hazard@duration>1L) .acr_abort("na_policy='omit' is not allowed for multi-step runs because removing dates can create artificial continuity.")
  if (multi && na_policy=="omit") .acr_abort("na_policy='omit' is not allowed for multivariate rules because all clause variables define exposure completeness.")
  inp <- .acr_event_input(x,hazard); d <- inp$data
  if (!is.null(stages)) {
    if (!inherits(stages,"acr_stage")) .acr_abort("{.arg stages} must inherit from 'acr_stage'.")
    if (!is.null(stages$provenance$input_hash) && !identical(stages$provenance$input_hash,inp$weather_hash)) .acr_abort("The stage object and event input do not descend from the same weather object.")
    if (!is.null(crop) && !identical(stages$crop_id,crop@crop_id)) .acr_abort("The supplied stage object and crop have different crop IDs.")
  }
  if (!is.null(crop) && !is.na(inp$crop_id) && !identical(inp$crop_id,crop@crop_id)) .acr_abort("The water-balance input was computed for a different crop ID.")
  if (!".site_id" %in% names(d) || !".date" %in% names(d)) .acr_abort("Input must contain .site_id and .date.")
  if (anyDuplicated(paste(d$.site_id,d$.date))) .acr_abort("Duplicated site/date rows must be resolved before event detection.")
  z <- .acr_stage_join_daily(d,stages)
  if (!nrow(z)) .acr_warn("No weather/balance rows overlap the supplied stage windows.")
  z$.year <- if (is.null(stages)) .acr_year(z$.date) else .acr_year(z$sowing_date)
  hf <- .acr_hazard_flags(z,hazard)
  z$.flag <- hf$flag
  z$.valid_exposure <- if (na_policy=="propagate") hf$valid else TRUE
  if (!is.null(hf$clause_flags)) {
    for (j in seq_len(ncol(hf$clause_flags))) z[[paste0(".clause_",j)]] <- hf$clause_flags[,j]
  }
  keys <- c(".site_id",".year")
  if (!is.null(stages)) keys <- c(keys,"sowing_id","sowing_date","stage_id")
  keystr <- interaction(z[keys],drop=TRUE,lex.order=TRUE)
  split_i <- split(seq_len(nrow(z)),keystr)
  ev <- list(); expo <- list(); k <- e <- 0L
  for (ii in split_i) {
    zz <- z[ii,,drop=FALSE]
    valid <- zz$.valid_exposure %in% TRUE
    if (all(c(".exposure_start",".exposure_end") %in% names(zz))) {
      exposure_start <- zz$.exposure_start[1]; exposure_end <- zz$.exposure_end[1]
    } else { exposure_start <- min(zz$.date); exposure_end <- max(zz$.date) }
    expected_steps <- as.integer(exposure_end-exposure_start)+1L
    complete_dates <- length(unique(zz$.date)) == expected_steps
    e <- e+1L
    expo[[e]] <- tibble::tibble(.site_id=zz$.site_id[1],year=zz$.year[1],sowing_id=zz$sowing_id[1],sowing_date=zz$sowing_date[1],stage_id=zz$stage_id[1],
      exposure_start=exposure_start,exposure_end=exposure_end,expected_steps=expected_steps,n_steps=nrow(zz),n_valid=sum(valid),complete_dates=complete_dates,
      valid_exposure=complete_dates && (all(valid) || na_policy!="propagate"))
    zz <- zz[order(zz$.date),,drop=FALSE]
    chunk_id <- cumsum(c(1L, as.integer(diff(zz$.date)!=1)))
    chunk_runs <- lapply(split(seq_len(nrow(zz)),chunk_id), function(cc) {
      rr <- .acr_run_groups(zz$.flag[cc],break_on_na=TRUE)
      if (!nrow(rr)) return(NULL)
      rr$start <- cc[rr$start]; rr$end <- cc[rr$end]; rr
    })
    chunk_runs <- chunk_runs[!vapply(chunk_runs,is.null,logical(1))]
    runs <- if (length(chunk_runs)) do.call(rbind,chunk_runs) else data.frame(start=integer(),end=integer(),duration=integer())
    runs <- runs[runs$duration>=hazard@duration,,drop=FALSE]
    if (!nrow(runs)) next
    for (r in seq_len(nrow(runs))) {
      jj <- runs$start[r]:runs$end[r]
      k <- k+1L
      if (multi) {
        peak <- NA_real_; severity <- length(jj); threshold <- NA_real_; variable <- paste(hf$variables,collapse="+")
      } else {
        vals <- zz[[hazard@variable]][jj]
        peak <- if(hazard@direction %in% c("above","at_or_above")) max(vals,na.rm=TRUE) else min(vals,na.rm=TRUE)
        severity <- .acr_severity(vals,hazard); threshold <- as.numeric(hazard@threshold); variable <- hazard@variable
      }
      ev[[k]] <- tibble::tibble(event_id=paste0(hazard@hazard_id,"_",k),hazard_id=hazard@hazard_id,hazard_type=hazard@type,
        .site_id=zz$.site_id[1],year=zz$.year[1],sowing_id=zz$sowing_id[1],sowing_date=zz$sowing_date[1],stage_id=zz$stage_id[1],
        event_start=min(zz$.date[jj]),event_end=max(zz$.date[jj]),duration=length(jj),peak=peak,severity=severity,
        threshold=threshold,variable=variable,direction=if(multi) "all_clauses" else hazard@direction)
    }
  }
  events <- if (length(ev)) tibble::as_tibble(do.call(rbind,ev)) else tibble::tibble(event_id=character(),hazard_id=character(),hazard_type=character(),.site_id=character(),year=integer(),sowing_id=character(),sowing_date=as.Date(character()),stage_id=character(),event_start=as.Date(character()),event_end=as.Date(character()),duration=integer(),peak=double(),severity=double(),threshold=double(),variable=character(),direction=character())
  exposure <- if (length(expo)) tibble::as_tibble(do.call(rbind,expo)) else tibble::tibble()
  eva_model <- NULL
  if (method=="eva" || backend=="extRemes") {
    if (!requireNamespace("extRemes",quietly=TRUE)) .acr_abort("EVA requires optional package 'extRemes'.")
    vals <- tapply(d[[hazard@variable]],list(d$.site_id,.acr_year(d$.date)),function(v) if (hazard@direction %in% c("above","at_or_above")) max(v,na.rm=TRUE) else -min(v,na.rm=TRUE))
    vals <- as.numeric(vals[is.finite(vals)])
    if (length(vals)<5L) .acr_abort("At least five finite annual block extrema are required for the 0.7.0 EVA adapter.")
    eva_model <- extRemes::fevd(vals,type=if(is.null(eva$type)) "GEV" else eva$type)
  }
  .acr_new_s3("acr_event",events=events,daily_flags=tibble::as_tibble(z),exposure=exposure,hazard=hazard,crop_id=if(!is.null(crop)) crop@crop_id else inp$crop_id,
    stage_aligned=!is.null(stages),eva_model=eva_model,diagnostics=list(na_policy=na_policy,method=method,backend=if(is.null(eva_model)) "native" else "extRemes",multivariate=multi,interpretation=hazard@parameters$interpretation),
    provenance=.acr_provenance("climaterisk_extremes",inp$hash,list(hazard_id=hazard@hazard_id)))
}

#' @exportS3Method
print.acr_event <- function(x, ...) .acr_compact_print(x,"acr_event",c(paste0("hazard: ",x$hazard@hazard_id),paste0("events: ",nrow(x$events)),paste0("exposures: ",nrow(x$exposure)),paste0("stage aligned: ",x$stage_aligned)))
#' @exportS3Method
summary.acr_event <- function(object, ...) tibble::tibble(hazard_id=object$hazard@hazard_id,n_events=nrow(object$events),n_exposures=nrow(object$exposure),mean_duration=if(nrow(object$events)) mean(object$events$duration) else 0,mean_severity=if(nrow(object$events)) mean(object$events$severity) else 0)
#' @exportS3Method
as.data.frame.acr_event <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$events,row.names=row.names,optional=optional)

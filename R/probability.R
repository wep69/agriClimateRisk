#' Estimate historical agroclimatic event probability
#'
#' Valid exposures define the denominator. Missing or invalid exposure periods
#' are never recoded as no-event years.
#'
#' @param x `acr_event` object.
#' @param group_by Grouping dimensions. Names absent from the object are ignored only when they are default dimensions; explicitly unknown names error.
#' @param occurrence Event occurrence definition. Version 0.7.0 implements `event`.
#' @param method `empirical`, `wilson`, or `beta`. `beta` uses a uniform Beta(1,1) prior.
#' @param conf Interval level.
#' @param weights Reserved for future weighted ensembles; must be `NULL` in 0.7.0.
#' @param min_n Minimum valid exposure count before a warning flag is stored.
#' @param vulnerability Whether to retain vulnerability metadata; numeric vulnerability-adjusted risk is introduced later.
#' @param ... Reserved.
#' @return An S3 `acr_risk` object.
#' @export
climaterisk_probability <- function(
  x,
  group_by = c("hazard_id", "stage_id", ".site_id"),
  occurrence = "event",
  method = c("empirical", "wilson", "beta"),
  conf = 0.95,
  weights = NULL,
  min_n = 10L,
  vulnerability = TRUE,
  ...
) {
  if (!inherits(x,"acr_event")) .acr_abort("{.arg x} must inherit from 'acr_event'.")
  method <- .acr_match_arg(method,c("empirical","wilson","beta"),"method")
  if (!identical(occurrence,"event")) .acr_abort("Version 0.7.0 implements occurrence='event'.")
  if (!is.null(weights)) .acr_abort("Weighted event probabilities remain disabled in version 0.7.0; use climaterisk_uncertainty(method='ensemble') for explicit ensemble summaries.")
  if (!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  if (!is.numeric(min_n)||length(min_n)!=1L||min_n<1) .acr_abort("{.arg min_n} must be a positive integer.")
  ex <- x$exposure; ev <- x$events
  if (!nrow(ex)) .acr_abort("No exposure rows are available for probability estimation.")
  ex$hazard_id <- x$hazard@hazard_id
  default_group <- c("hazard_id","stage_id",".site_id")
  unknown <- setdiff(group_by,names(ex))
  if (length(unknown) && any(!unknown %in% default_group)) .acr_abort("Unknown grouping fields: {paste(unknown,collapse=', ')}.")
  grp <- intersect(group_by,names(ex))
  grp <- grp[vapply(ex[grp], function(z) any(!is.na(z)), logical(1))]
  if (!length(grp)) grp <- "hazard_id"
  valid <- ex[ex$valid_exposure %in% TRUE,,drop=FALSE]
  if (!nrow(valid)) .acr_abort("No valid complete exposures remain after missing-data rules.")
  key <- interaction(valid[grp],drop=TRUE,lex.order=TRUE)
  sp <- split(seq_len(nrow(valid)),key)
  rows <- list(); krow <- 0L
  for (ii in sp) {
    ee <- valid[ii,,drop=FALSE]
    match_event <- rep(FALSE,nrow(ee))
    for (j in seq_len(nrow(ee))) {
      m <- ev$year==ee$year[j] & ev$.site_id==ee$.site_id[j]
      if ("stage_id" %in% names(ee) && !is.na(ee$stage_id[j])) m <- m & ev$stage_id==ee$stage_id[j]
      if ("sowing_id" %in% names(ee) && !is.na(ee$sowing_id[j])) m <- m & ev$sowing_id==ee$sowing_id[j]
      match_event[j] <- any(m,na.rm=TRUE)
    }
    n <- nrow(ee); k <- sum(match_event); p <- k/n
    if (method=="empirical") lo <- hi <- NA_real_
    else if (method=="wilson") { ci <- .acr_wilson(k,n,conf); lo<-ci[1,"lower"]; hi<-ci[1,"upper"] }
    else { a<-1+k; b<-1+n-k; alpha<-(1-conf)/2; lo<-stats::qbeta(alpha,a,b); hi<-stats::qbeta(1-alpha,a,b) }
    first <- ee[1,,drop=FALSE]
    krow <- krow+1L
    base <- tibble::tibble(n=n,events=k,probability=p,lower=lo,upper=hi,small_n=n<min_n)
    for (g in rev(grp)) base <- cbind(first[g],base)
    rows[[krow]] <- base
  }
  prob <- tibble::as_tibble(do.call(rbind,rows))
  .acr_new_s3("acr_risk",source_event=x,probability=prob,severity=if(nrow(ev)) ev[,intersect(c("hazard_id",".site_id","year","stage_id","severity","duration","peak"),names(ev)),drop=FALSE] else tibble::tibble(),
    vulnerability_risk=NULL,denominator=valid,definitions=list(hazard=x$hazard,method=method,conf=conf,vulnerability_metadata_retained=isTRUE(vulnerability)),
    diagnostics=list(min_n=min_n,n_invalid_exposures=sum(!ex$valid_exposure)),provenance=.acr_provenance("climaterisk_probability",.acr_hash(list(x$provenance,ex))))
}

#' @exportS3Method
print.acr_risk <- function(x, ...) .acr_compact_print(x,"acr_risk",c(paste0("groups: ",nrow(x$probability)),paste0("method: ",x$definitions$method),paste0("invalid exposures excluded: ",x$diagnostics$n_invalid_exposures)))
#' @exportS3Method
summary.acr_risk <- function(object, ...) object$probability
#' @exportS3Method
as.data.frame.acr_risk <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$probability,row.names=row.names,optional=optional)

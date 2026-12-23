#' Estimate historical agroclimatic event probability
#'
#' Valid exposures define the denominator. Missing, partial-calendar-year, or
#' otherwise invalid exposure periods are never recoded as no-event years;
#' they are counted per group (`n_invalid`) and propagated as sensitivity
#' bounds (`probability_min`/`probability_max`: invalid exposures treated as
#' all non-events / all events). The default interval is Wilson, whose exact
#' coverage at nominal 95% is 0.914-0.979 over the small-n/small-p grid
#' validated for this package; `k=0` never yields a degenerate `[0,0]`.
#' `method="empirical"` returns no interval and warns. `method="beta"` is a
#' Beta(1,1)-prior credible interval; `probability` remains the empirical
#' frequency `k/n` and `estimate` is the posterior mean `(k+1)/(n+2)`, so the
#' point summary coherent with the interval is explicit. `se` is the binomial
#' sampling standard error; `mc_se` is `NA` because no Monte Carlo is used
#' (Monte Carlo probabilities elsewhere report their finite-draw `mc_se`).
#' Grouping that pools distinct stages or sowing dates present in the
#' exposures warns, because the estimand then pools stage/sowing exposures
#' rather than estimating a stage-specific or annual probability.
#'
#' @param x `acr_event` object.
#' @param group_by Grouping dimensions. Names absent from the object are ignored only when they are default dimensions; explicitly unknown names error.
#' @param occurrence Event occurrence definition. Only `event` is implemented.
#' @param method `wilson` (default), `beta`, or `empirical` (no interval).
#' @param conf Interval level.
#' @param weights Reserved for future weighted ensembles; must be `NULL`.
#' @param min_n Minimum valid exposure count before a `small_n` status/warning.
#' @param vulnerability Whether to retain vulnerability metadata; numeric vulnerability-adjusted risk is not computed.
#' @param ... Reserved; must be empty.
#' @return An S3 `acr_risk` object.
#' @export
#' @seealso [climaterisk_extremes()], [climaterisk_uncertainty()], [climaterisk_bayes_risk()], [climaterisk_table()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_probability.R`.
#' @references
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
#' ev <- climaterisk_extremes(
#'   w, climaterisk_hazard("heat", "heat", threshold = 36,
#'                         duration = 3))
#' r <- climaterisk_probability(ev, method = "wilson", min_n = 1)
#' as.data.frame(r)
climaterisk_probability <- function(
  x,
  group_by = c("hazard_id", "stage_id", ".site_id"),
  occurrence = "event",
  method = c("wilson", "beta", "empirical"),
  conf = 0.95,
  weights = NULL,
  min_n = 10L,
  vulnerability = TRUE,
  ...
) {
  if (!inherits(x,"acr_event")) .acr_abort("{.arg x} must inherit from 'acr_event'.")
  method <- .acr_match_arg(method,c("wilson","beta","empirical"),"method")
  if (!identical(occurrence,"event")) .acr_abort("Only occurrence='event' is implemented.")
  if (!is.null(weights)) .acr_abort("Weighted event probabilities are not implemented; use climaterisk_uncertainty(method='ensemble') for explicit ensemble summaries.")
  if (!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  if (!is.numeric(min_n)||length(min_n)!=1L||!is.finite(min_n)||min_n<1||min_n!=as.integer(min_n)) .acr_abort("{.arg min_n} must be one positive integer.")
  if (length(list(...))) .acr_abort("Unknown arguments in ...: {paste(names(list(...)),collapse=', ')}.")
  ex <- x$exposure; ev <- x$events
  if (!nrow(ex)) .acr_abort("No exposure rows are available for probability estimation.")
  ex$hazard_id <- x$hazard@hazard_id
  if (!"sowing_key" %in% names(ex))
    ex$sowing_key <- if ("sowing_date" %in% names(ex)) ifelse(is.na(ex$sowing_date), NA_character_, format(ex$sowing_date, "%m-%d")) else NA_character_
  default_group <- c("hazard_id","stage_id",".site_id")
  unknown <- setdiff(group_by,names(ex))
  if (length(unknown) && any(!unknown %in% default_group)) .acr_abort("Unknown grouping fields: {paste(unknown,collapse=', ')}.")
  grp <- intersect(group_by,names(ex))
  grp <- grp[vapply(ex[grp], function(z) any(!is.na(z)), logical(1))]
  if (!length(grp)) grp <- "hazard_id"
  # Estimand guardrail: pooling stages/sowings changes the unit of n.
  pooled <- character()
  if ("stage_id" %in% names(ex) && !"stage_id" %in% grp &&
      length(unique(stats::na.omit(ex$stage_id))) > 1L) pooled <- c(pooled, "stage_id")
  if ("sowing_key" %in% names(ex) && !"sowing_key" %in% grp && !"sowing_date" %in% grp &&
      length(unique(stats::na.omit(ex$sowing_key))) > 1L) pooled <- c(pooled, "sowing_key")
  if (length(pooled)) .acr_warn("group_by pools distinct {paste(pooled,collapse=' and ')} values: n counts pooled exposures, not years, and the estimand is not stage/sowing-specific. Add {paste(pooled,collapse=', ')} to group_by for the stage-specific probability.")
  if (method=="empirical") .acr_warn("method='empirical' returns no interval (lower/upper are NA with interval_method='none_empirical'); use method='wilson' for a calibrated interval, especially when k=0 or k=n.")
  # All groups present in exposures, including all-invalid groups (never
  # silently dropped): they return n=0, probability=NA, status declared.
  key_all <- .acr_group_key(ex, grp)
  sp <- split(seq_len(nrow(ex)), key_all)
  rows <- list(); krow <- 0L
  for (ii in sp) {
    ee_all <- ex[ii,,drop=FALSE]
    ee <- ee_all[ee_all$valid_exposure %in% TRUE,,drop=FALSE]
    n_invalid <- nrow(ee_all) - nrow(ee)
    n <- nrow(ee); k <- 0L
    if (n) {
      match_event <- rep(FALSE,n)
      for (j in seq_len(n)) {
        m <- ev$year==ee$year[j] & ev$.site_id==ee$.site_id[j]
        if ("stage_id" %in% names(ee) && !is.na(ee$stage_id[j])) m <- m & !is.na(ev$stage_id) & ev$stage_id==ee$stage_id[j]
        if ("sowing_id" %in% names(ee) && !is.na(ee$sowing_id[j])) m <- m & !is.na(ev$sowing_id) & ev$sowing_id==ee$sowing_id[j]
        match_event[j] <- any(m,na.rm=TRUE)
      }
      k <- sum(match_event)
    }
    p <- if (n) k/n else NA_real_
    estimate <- if (!n) NA_real_ else if (method=="beta") (k+1)/(n+2) else p
    if (!n || method=="empirical") { lo <- hi <- NA_real_ }
    else { ci <- .acr_binom_interval(k,n,conf,method); lo<-ci[1,"lower"]; hi<-ci[1,"upper"] }
    denom_all <- n + n_invalid
    first <- ee_all[1,,drop=FALSE]
    krow <- krow+1L
    base <- tibble::tibble(
      n=n, events=k, n_invalid=n_invalid, probability=p, estimate=estimate,
      se=if (n) sqrt(p*(1-p)/n) else NA_real_, mc_se=NA_real_,
      lower=lo, upper=hi, conf=conf,
      interval_method=if (method=="empirical") "none_empirical" else method,
      probability_min=if (denom_all) k/denom_all else NA_real_,
      probability_max=if (denom_all) (k+n_invalid)/denom_all else NA_real_,
      small_n=n<min_n, status=.acr_prob_status(k,n,min_n))
    for (g in rev(grp)) base <- cbind(first[g],base)
    rows[[krow]] <- base
  }
  prob <- tibble::as_tibble(do.call(rbind,rows))
  if (!any(prob$n > 0)) .acr_abort("No valid complete exposures remain after missing-data rules; all {nrow(prob)} group(s) have status='no_valid_exposure' (partial years and missing-value exposures are not event-free years).")
  n_small <- sum(prob$n < min_n | prob$status=="no_valid_exposure")
  if (n_small) .acr_warn("{n_small} probability group(s) have n < min_n ({min_n}) or no valid exposure; read the Wilson interval, status and probability_min/max bounds, not the point estimate alone. Zero/all-event groups with adequate n carry status='zero_events'/'all_events' with a non-degenerate interval.")
  .acr_new_s3("acr_risk",source_event=x,probability=prob,severity=if(nrow(ev)) ev[,intersect(c("hazard_id",".site_id","year","stage_id","severity","duration","peak"),names(ev)),drop=FALSE] else tibble::tibble(),
    vulnerability_risk=NULL,denominator=ex[ex$valid_exposure %in% TRUE,,drop=FALSE],
    definitions=list(hazard=x$hazard,method=method,conf=conf,group_by=grp,pooled_dimensions=pooled,
      estimand=if (length(pooled)) "pooled_exposure_probability" else "exposure_probability_by_group",
      vulnerability_metadata_retained=isTRUE(vulnerability)),
    diagnostics=list(min_n=as.integer(min_n),n_invalid_exposures=sum(!ex$valid_exposure %in% TRUE),
      interval_coverage_note="Wilson exact coverage 0.914-0.979 at nominal 95% on validated grid n={5,10,20,30}, p={0.05,...,0.8}; see NEWS/report."),
    provenance=.acr_provenance("climaterisk_probability",.acr_hash(list(x$provenance,ex))))
}

#' @exportS3Method
print.acr_risk <- function(x, ...) .acr_compact_print(x,"acr_risk",c(paste0("groups: ",nrow(x$probability)),paste0("method: ",x$definitions$method),paste0("invalid exposures excluded: ",x$diagnostics$n_invalid_exposures)))
#' @exportS3Method
summary.acr_risk <- function(object, ...) object$probability
#' @exportS3Method
as.data.frame.acr_risk <- function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$probability,row.names=row.names,optional=optional)

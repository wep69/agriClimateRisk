.acr_compare_source <- function(x, metric) {
  if (inherits(x,"acr_completion")) {
    if (metric != "completion") .acr_abort("acr_completion objects support metric='completion'.")
    z <- x$summary[,c(".site_id","sowing_key","crop_id","cultivar","n","completed","probability","lower","upper"),drop=FALSE]
    z$hazard_id <- NA_character_; z$value <- z$probability; z$metric <- "completion_probability"
    return(z)
  }
  if (inherits(x,"acr_sowing")) {
    if (metric=="completion") {
      z <- x$candidates[,c(".site_id","sowing_key","crop_id","cultivar","n","completion_probability","completion_lower","completion_upper"),drop=FALSE]
      names(z)[names(z)=="completion_probability"]<-"value"; names(z)[names(z)=="completion_lower"]<-"lower"; names(z)[names(z)=="completion_upper"]<-"upper"
      z$completed <- NA_integer_; z$hazard_id <- NA_character_; z$metric <- "completion_probability"; return(z)
    }
    if (metric=="risk") {
      z <- x$risk_matrix
      z$crop_id<-x$crop_id; z$cultivar<-x$cultivar; z$value<-z$probability; z$metric<-paste0("risk_",z$hazard_id); return(z)
    }
    if (metric=="window") {
      z<-x$window; z$sowing_key<-NA_character_; z$hazard_id<-NA_character_; z$value<-z$feasible_fraction; z$lower<-NA_real_; z$upper<-NA_real_; z$metric<-"feasible_fraction"; return(z)
    }
  }
  if (inherits(x,"acr_risk")) {
    if (metric!="risk") .acr_abort("acr_risk objects support metric='risk'.")
    z<-x$probability; if(!"sowing_key"%in%names(z)) z$sowing_key<-if("sowing_date"%in%names(z)) format(z$sowing_date,"%m-%d") else NA_character_
    if(!"hazard_id"%in%names(z)) z$hazard_id<-x$definitions$hazard@hazard_id
    z$crop_id<-NA_character_;z$cultivar<-NA_character_;z$value<-z$probability;z$metric<-paste0("risk_",z$hazard_id);return(z)
  }
  if (inherits(x,"acr_scenario")) {
    if (metric != "scenario_change") .acr_abort("acr_scenario objects support metric='scenario_change'.")
    z <- x$ensemble_agreement
    if (!nrow(z)) .acr_abort("acr_scenario contains no ensemble-agreement rows to compare.")
    z$value <- z$mean_delta
    z$scenario_id <- x$spec@scenario_id
    z$crop_id <- x$definitions$crop@crop_id
    z$cultivar <- x$definitions$crop@cultivar
    return(z)
  }
  .acr_abort("Unsupported comparison object class.")
}



.acr_safe_weighted_mean <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  stats::weighted.mean(x[ok], w[ok])
}

.acr_safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  mean(x)
}

.acr_sowing_decision_signature <- function(o) {
  stopifnot(inherits(o, "acr_sowing"))
  hazard_ids <- sort(names(o$events))
  hazards <- lapply(hazard_ids, function(id) {
    h <- o$events[[id]]$hazard
    list(id = h@hazard_id, type = h@type, variable = h@variable,
      direction = h@direction, threshold = h@threshold, duration = h@duration,
      aggregation = h@aggregation, parameters = h@parameters, vulnerability = h@vulnerability)
  })
  cons <- as.data.frame(o$constraints)
  if (nrow(cons)) cons <- cons[order(cons$metric, cons$operator, cons$value), c("metric","operator","value"), drop=FALSE]
  obj <- o$objectives[order(names(o$objectives))]
  grid <- unique(o$candidates[, c(".site_id","sowing_key"), drop=FALSE])
  grid <- grid[order(grid$.site_id, grid$sowing_key), , drop=FALSE]
  list(
    hazard_ids = hazard_ids, hazards = hazards, constraints = cons, objectives = obj,
    candidate_grid = grid, pareto_enabled = o$pareto_enabled
  )
}

.acr_audit_sowing_decisions <- function(objects, labels) {
  specs <- lapply(objects, .acr_sowing_decision_signature)
  ref <- specs[[1]]
  rows <- lapply(seq_along(specs), function(i) {
    z <- specs[[i]]
    hazard_ok <- identical(ref$hazard_ids, z$hazard_ids) && identical(.acr_hash(ref$hazards), .acr_hash(z$hazards))
    constraints_ok <- identical(.acr_hash(ref$constraints), .acr_hash(z$constraints))
    objectives_ok <- identical(.acr_hash(ref$objectives), .acr_hash(z$objectives))
    grid_ok <- identical(.acr_hash(ref$candidate_grid), .acr_hash(z$candidate_grid))
    tibble::tibble(.label = labels[i], hazards_compatible = hazard_ok,
      constraints_compatible = constraints_ok, objectives_compatible = objectives_ok,
      candidate_grid_compatible = grid_ok, compatible = hazard_ok && constraints_ok && objectives_ok && grid_ok)
  })
  out <- tibble::as_tibble(do.call(rbind, rows))
  if (any(!out$compatible)) {
    bad <- paste(out$.label[!out$compatible], collapse = ", ")
    .acr_abort("Sowing-decision definitions are not comparable for: {bad}. Use the same candidate grid, hazards, objectives, and constraints before comparing windows or Pareto summaries.")
  }
  out
}

.acr_compare_key <- function(z, metric) {
  base<-c(".site_id","sowing_key","stage_id","hazard_id","metric")
  base[base%in%names(z)]
}

#' Compare cultivar, sowing, completion, or risk results
#'
#' Aligns compatible results without silently equating different hazard
#' definitions. Contrasts are descriptive differences relative to the first
#' supplied object; paired inferential intervals are not fabricated.
#'
#' @param ... Two or more compatible `acr_completion`, `acr_sowing`, or
#'   `acr_risk` objects.
#' @param metric `completion`, `risk`, `window`, or `scenario_change`.
#' @param align `intersection` for common strata or `union` to retain unmatched
#'   strata explicitly.
#' @param rank `none` or `pareto`. For sowing-window comparisons, `pareto`
#'   reports non-dominated cultivar summaries using larger feasible windows,
#'   larger mean completion probability, and lower mean hazard probability.
#' @param conf Retained as comparison metadata; source intervals remain those
#'   produced by their original analyses.
#' @param labels Optional unique labels for the compared objects.
#' @return An S3 `acr_comparison` object.
#' @export
#' @seealso [climaterisk_completion()], [climaterisk_sowing()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_compare.R`.
#' @references
#'
#'   Pareto, V. (1896). Cours d'economie politique. Rouge.
#'   (Non-dominated solutions are used here only with declared objectives
#'   and constraints; no preference is inferred.)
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
#' crop <- climaterisk_crop(
#'   "maize", "demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "vegetative", "flowering",
#'                  "grain_fill", "maturity"),
#'     thermal_end = c(50, 150, 200, 250, 300)),
#'   thermal = list(tbase = 10, tupper = 30),
#'   metadata = list(max_cycle_days = 120),
#'   source = "synthetic teaching profile")
#' late <- climaterisk_crop(
#'   "maize", "late_demo",
#'   stages = data.frame(
#'     stage_id = c("emergence", "vegetative", "flowering",
#'                  "grain_fill", "maturity"),
#'     thermal_end = c(60, 180, 260, 360, 500)),
#'   thermal = list(tbase = 10, tupper = 30),
#'   metadata = list(max_cycle_days = 160),
#'   source = "synthetic teaching profile")
#' ce <- climaterisk_completion(w, crop, c("02-01", "03-01"),
#'                              deadline = 120)
#' cl <- climaterisk_completion(w, late, c("02-01", "03-01"),
#'                              deadline = 120)
#' climaterisk_compare(ce, cl, metric = "completion",
#'                     labels = c("early", "late"))
climaterisk_compare <- function(
  ...,
  metric = c("risk","completion","window","scenario_change"),
  align = c("intersection","union"),
  rank = c("none","pareto"),
  conf = 0.95,
  labels = NULL
) {
  objects<-list(...)
  if(length(objects)<2L) .acr_abort("At least two result objects are required.")
  metric<-.acr_match_arg(metric,c("risk","completion","window","scenario_change"),"metric")
  align<-.acr_match_arg(align,c("intersection","union"),"align")
  rank<-.acr_match_arg(rank,c("none","pareto"),"rank")
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1) .acr_abort("{.arg conf} must lie in (0,1).")
  cls<-vapply(objects,function(z)class(z)[1],character(1))
  if(length(unique(cls))!=1L) .acr_abort("All compared objects must share the same primary result class in the current version.")
  if(is.null(labels)) labels<-paste0("object_",seq_along(objects))
  if(!is.character(labels)||length(labels)!=length(objects)||anyNA(labels)||any(!nzchar(labels))||anyDuplicated(labels)) .acr_abort("{.arg labels} must be unique non-empty labels matching the number of objects.")
  tabs<-lapply(seq_along(objects),function(i){z<-.acr_compare_source(objects[[i]],metric);z$.label<-labels[i];z})

  decision_audit <- tibble::tibble()
  if (all(vapply(objects, inherits, logical(1), "acr_sowing")) && (metric == "window" || rank == "pareto")) {
    decision_audit <- .acr_audit_sowing_decisions(objects, labels)
  }
  if (metric == "scenario_change" && all(vapply(objects, inherits, logical(1), "acr_scenario"))) {
    modes <- vapply(objects, function(o) o$mode, character(1))
    if (length(unique(modes)) != 1L) .acr_abort("Scenario changes with different analysis modes cannot be compared.")
    hz <- lapply(objects, function(o) lapply(o$definitions$hazards, function(h) list(h@hazard_id,h@type,h@variable,h@direction,h@threshold,h@duration,h@aggregation,h@parameters,h@vulnerability)))
    if (length(unique(vapply(hz, .acr_hash, character(1)))) != 1L) .acr_abort("Scenario changes use incompatible hazard definitions.")
    if (modes[1] == "sowing") {
      decision_audit <- .acr_audit_sowing_decisions(lapply(objects, function(o) o$baseline_result), labels)
    }
  }

  # Definition audit: same hazard_id must represent the same scientific rule.
  audit<-list();ka<-0L
  if(metric=="risk"){
    defs<-lapply(objects,function(o){
      if(inherits(o,"acr_sowing")) lapply(o$events,function(e)e$hazard)
      else if(inherits(o,"acr_risk")) list(o$definitions$hazard)
      else list()
    })
    ids<-unique(unlist(lapply(defs,function(dd)vapply(dd,function(h)h@hazard_id,character(1)))))
    for(id in ids){
      sig<-vapply(defs,function(dd){h<-Filter(function(q)q@hazard_id==id,dd);if(!length(h))return(NA_character_);h<-h[[1]];.acr_hash(list(h@type,h@variable,h@direction,h@threshold,h@duration,h@aggregation,h@parameters,h@vulnerability))},character(1))
      ok<-length(unique(stats::na.omit(sig)))<=1L;ka<-ka+1L;audit[[ka]]<-tibble::tibble(hazard_id=id,compatible=ok,signatures=paste(sig,collapse=" || "))
      if(!ok) .acr_abort("Hazard {.val {id}} has incompatible definitions across objects; comparison would be scientifically invalid.")
    }
  }
  audit_tbl<-if(length(audit))tibble::as_tibble(do.call(rbind,audit))else tibble::tibble(hazard_id=character(),compatible=logical(),signatures=character())

  if (any(vapply(tabs, nrow, integer(1)) == 0L)) .acr_abort("At least one comparison object has no rows for the requested metric.")
  raw_long<-tibble::as_tibble(do.call(rbind,tabs)); key<-.acr_compare_key(raw_long,metric)
  keys_by_label<-lapply(tabs,function(z)do.call(paste,c(z[key],sep="\r")))
  keep_keys<-if(align=="intersection")Reduce(intersect,keys_by_label)else Reduce(union,keys_by_label)
  master<-unique(raw_long[key]); master$.key<-do.call(paste,c(master[key],sep="\r")); master<-master[master$.key%in%keep_keys,,drop=FALSE]; master$.key<-NULL
  if (!nrow(master)) .acr_abort("No comparable strata remain under the requested alignment rule.")
  aligned_list<-lapply(seq_along(tabs),function(i){z<-tabs[[i]];z$.label<-NULL;out<-merge(master,z,by=key,all.x=TRUE,sort=FALSE);out$.label<-labels[i];out})
  long<-tibble::as_tibble(do.call(rbind,aligned_list)); long$.key<-do.call(paste,c(long[key],sep="\r"))

  reference<-long[long$.label==labels[1],c(".key","value"),drop=FALSE];names(reference)[2]<-"reference_value"
  contrasts<-merge(long,reference,by=".key",all.x=TRUE,sort=FALSE);contrasts$difference<-contrasts$value-contrasts$reference_value;contrasts$reference_label<-labels[1]
  contrasts<-contrasts[contrasts$.label!=labels[1],,drop=FALSE]

  ranked<-NULL
  if(rank=="pareto"){
    if(!all(vapply(objects,inherits,logical(1),"acr_sowing"))) .acr_abort("rank='pareto' is available for acr_sowing comparisons in the current version.")
    rows<-lapply(seq_along(objects),function(i){
      o<-objects[[i]]
      w<-o$window
      tibble::tibble(.label=labels[i],crop_id=o$crop_id,cultivar=o$cultivar,
        n_candidates=sum(w$n_candidates),n_evaluable=sum(w$n_evaluable),n_feasible=sum(w$n_feasible),
        evaluable_fraction=.acr_safe_weighted_mean(w$evaluable_fraction,w$n_candidates),
        feasible_fraction=.acr_safe_weighted_mean(w$feasible_fraction,w$n_evaluable),
        mean_completion=.acr_safe_mean(o$candidates$completion_probability[o$candidates$evaluable]),
        mean_risk=if(nrow(o$risk_matrix)).acr_safe_mean(o$risk_matrix$probability)else NA_real_)
    })
    r<-tibble::as_tibble(do.call(rbind,rows))
    if (all(is.na(r$mean_risk))) obj<-c(feasible_fraction="maximize",mean_completion="maximize")
    else {
      if (anyNA(r$mean_risk)) .acr_abort("Pareto comparison cannot mix sowing analyses with and without hazard-risk metrics.")
      obj<-c(feasible_fraction="maximize",mean_completion="maximize",mean_risk="minimize")
    }
    if (any(!stats::complete.cases(r[, names(obj), drop=FALSE]))) .acr_abort("Pareto comparison requires evaluable aggregate decision metrics for every compared sowing object.")
    r$pareto<-.acr_pareto_rows(r,obj,rep(TRUE,nrow(r)));ranked<-r
  }

  .acr_new_s3("acr_comparison",aligned=long,contrasts=tibble::as_tibble(contrasts),uncertainty=list(source_intervals_preserved=TRUE,contrast_interval="not_computed_without_paired_design"),definition_audit=audit_tbl,decision_audit=decision_audit,ranked=ranked,metric=metric,align=align,labels=labels,conf=conf,provenance=.acr_provenance("climaterisk_compare",.acr_hash(lapply(objects,function(o)o$provenance))))
}

#' @exportS3Method
print.acr_comparison<-function(x,...) .acr_compact_print(x,"acr_comparison",c(paste0("metric: ",x$metric),paste0("objects: ",length(x$labels)),paste0("aligned rows: ",nrow(x$aligned)),paste0("contrasts: ",nrow(x$contrasts))))
#' @exportS3Method
summary.acr_comparison<-function(object,...) object$contrasts
#' @exportS3Method
as.data.frame.acr_comparison<-function(x,row.names=NULL,optional=FALSE,...) as.data.frame(x$contrasts,row.names=row.names,optional=optional)

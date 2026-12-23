#' Diagnose whether a planned analysis can run in the current installation
#'
#' This function only inspects; it never installs packages or changes the system.
#'
#' @param plan Optional `AcrPlan`.
#' @param features Optional features to inspect.
#' @param python Inspect optional Python tooling used by xsdba scenario and xskillscore forecast-verification backends.
#' @param system Inspect R/platform details.
#' @param verbose Print concise diagnostics.
#' @return An `acr_doctor` object.
#' @usage
#' climaterisk_doctor(
#'   plan = NULL,
#'   features = NULL,
#'   python = FALSE,
#'   system = TRUE,
#'   verbose = TRUE
#' )
#' @export
#' @seealso [climaterisk_capabilities()], [climaterisk_plan()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_doctor.R`.
#' @references
#'
#'   Pereira, W. E. and Pereira Martinez, M. H. (2026).
#'   agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
#'   R package version 1.2.0 (see DESCRIPTION and NEWS).
#' @examples
#'
#' d <- climaterisk_doctor(verbose = FALSE)
#' d
climaterisk_doctor <- function(plan=NULL,features=NULL,python=FALSE,system=TRUE,verbose=TRUE) {
  checks<-list(); k<-0L
  add<-function(id,status,message){k<<-k+1L;checks[[k]]<<-tibble::tibble(check=id,status=status,message=message)}
  add("R_version",if(getRversion()>="4.3.0")"ok" else "error",paste("R",getRversion()))
  add("S7",if(requireNamespace("S7",quietly=TRUE))"ok" else "error",if(requireNamespace("S7",quietly=TRUE))paste("S7",utils::packageVersion("S7")) else "S7 not installed")
  if(requireNamespace("S7",quietly=TRUE)&&utils::packageVersion("S7")<"0.2.2") add("S7_minimum","error","S7 >= 0.2.2 is required")
  cap<-climaterisk_capabilities(feature=features)$capabilities
  for(i in seq_len(nrow(cap))){status<-if(cap$status[i]=="implemented"&&cap$installed[i])"ok" else if(cap$status[i] %in% c("planned","optional"))cap$status[i] else "missing";add(paste0("feature:",cap$feature[i]),status,paste(cap$feature[i],"via",cap$engine[i],"is",cap$status[i]))}
  if(!is.null(plan)){
    if(!.acr_is_plan(plan)) .acr_abort("{.arg plan} must be an AcrPlan.")
    vars<-plan@weather$schema$canonical
    if(!is.null(plan@crop)){miss<-setdiff(c("tmin","tmax"),vars);add("plan:thermal_phenology",if(length(miss))"error" else "ok",if(length(miss))paste("Missing",paste(miss,collapse=", ")) else "Tmin/Tmax available")}
    for(h in plan@hazards){
      if(h@type %in% c("heat","frost","dry_spell","harvest_rain")) add(paste0("plan:hazard:",h@hazard_id),if(h@variable %in% vars)"ok" else "error",paste("requires",h@variable))
      else if(h@type %in% c("disease_favorable","lodging_proxy")) {req<-unique(vapply(h@parameters$clauses,function(cl)as.character(cl$variable),character(1)));miss<-setdiff(req,vars);add(paste0("plan:hazard:",h@hazard_id),if(length(miss))"error" else "ok",if(length(miss))paste("missing",paste(miss,collapse=", "))else paste("requires",paste(req,collapse=", ")))}
      else add(paste0("plan:hazard:",h@hazard_id),"info","requires climaterisk_balance() output before event detection")
    }
    if(!is.null(plan@sowing_dates)){
      nd <- length(unique(plan@sowing_dates))
      ready <- !is.null(plan@crop) && nd >= 2L
      add("plan:sowing_decision",if(ready)"ok" else "error",if(ready)paste(nd,"candidate sowing dates available") else "sowing decisions require a crop and at least two candidate dates")
    }
    add("plan:uncertainty",if(is.null(plan@uncertainty))"info" else "ok",if(is.null(plan@uncertainty))"no uncertainty specification" else "uncertainty specification stored")
    if (is.null(plan@scenario)) add("plan:scenario","info","no AcrScenarioSpec stored") else {
      add("plan:scenario","ok",paste("scenario",plan@scenario@scenario_id,"with",length(plan@scenario@member),"member metadata records"))
      if (plan@scenario@bias_adjustment == "qmap") add("plan:bias_qmap",if(requireNamespace("qmap",quietly=TRUE))"ok" else "optional",if(requireNamespace("qmap",quietly=TRUE))paste("qmap",utils::packageVersion("qmap")) else "qmap not installed")
      if (plan@scenario@bias_adjustment == "xsdba") add("plan:bias_xsdba",if(requireNamespace("reticulate",quietly=TRUE))"info" else "optional",if(requireNamespace("reticulate",quietly=TRUE))"reticulate available; use python=TRUE to inspect xsdba" else "reticulate not installed")
    }
  }
  if ("spatial_sf" %in% cap$feature) add("spatial:sf_runtime", if(requireNamespace("sf",quietly=TRUE))"ok" else "optional", if(requireNamespace("sf",quietly=TRUE)) paste("sf",utils::packageVersion("sf")) else "sf not installed; vector mapping unavailable")
  if ("spatial_native_grid" %in% cap$feature) add("spatial:terra_runtime", if(requireNamespace("terra",quietly=TRUE))"ok" else "optional", if(requireNamespace("terra",quietly=TRUE)) paste("terra",utils::packageVersion("terra")) else "terra not installed; native-grid mapping unavailable")
  if(isTRUE(python)) {
    if(!requireNamespace("reticulate",quietly=TRUE)) add("python","optional","reticulate is not installed; xsdba backend unavailable")
    else {
      pyok <- tryCatch(reticulate::py_available(initialize=FALSE), error=function(e) FALSE)
      xok <- tryCatch(reticulate::py_module_available("xsdba"), error=function(e) FALSE)
      msg <- if(xok) {
        xv <- tryCatch(as.character(reticulate::py_to_r(reticulate::import("xsdba",delay_load=FALSE)$`__version__`)), error=function(e) "unknown")
        paste("xsdba",xv,"available through reticulate")
      } else if(pyok) "Python available but xsdba not found" else "Python environment not initialized/available"
      add("python:xsdba",if(xok)"ok" else "optional",msg)
      skok <- tryCatch(reticulate::py_module_available("xskillscore"), error=function(e) FALSE)
      skmsg <- if(skok) {
        sv <- tryCatch(as.character(reticulate::py_to_r(reticulate::import("xskillscore",delay_load=FALSE)$`__version__`)), error=function(e) "unknown")
        paste("xskillscore",sv,"available for optional forecast golden tests")
      } else "xskillscore not found; native forecast verification remains available"
      add("python:xskillscore",if(skok)"ok" else "optional",skmsg)
    }
  }
  crop_pkgs <- c(Rwofost="Rwofost", apsimx="apsimx", DSSAT="DSSAT")
  for (nm in names(crop_pkgs)) {
    pkg <- crop_pkgs[[nm]]
    add(paste0("cropmodel:", tolower(nm)), if(requireNamespace(pkg,quietly=TRUE)) "ok" else "optional",
        if(requireNamespace(pkg,quietly=TRUE)) paste(pkg,utils::packageVersion(pkg),"available") else paste(pkg,"not installed; table/CSV adapter remains available without the package"))
  }
  if (isTRUE(python) && requireNamespace("reticulate",quietly=TRUE)) {
    for (mod in c("pcse","aquacrop")) {
      ok <- tryCatch(reticulate::py_module_available(mod), error=function(e) FALSE)
      msg <- if(ok) {
        vv <- tryCatch(as.character(reticulate::py_to_r(reticulate::import(mod,delay_load=FALSE)$`__version__`)), error=function(e) "unknown")
        paste(mod,vv,"available")
      } else paste(mod,"not found; exported CSV/data.frame output can still be imported")
      add(paste0("python:",mod),if(ok)"ok" else "optional",msg)
    }
  }
  if ("report_rmarkdown" %in% cap$feature) add("report:rmarkdown_runtime", if(requireNamespace("rmarkdown",quietly=TRUE)) "ok" else "optional", if(requireNamespace("rmarkdown",quietly=TRUE)) paste("rmarkdown",utils::packageVersion("rmarkdown")) else "rmarkdown not installed; native Markdown reporting remains available")
  if ("report_quarto" %in% cap$feature) add("report:quarto_runtime", if(nzchar(Sys.which("quarto"))) "ok" else "optional", if(nzchar(Sys.which("quarto"))) paste("quarto executable:",Sys.which("quarto")) else "Quarto executable not found; native Markdown reporting remains available")
  if(isTRUE(system)) add("platform","info",paste(R.version$platform,R.version$os))
  out<-.acr_new_s3("acr_doctor",checks=tibble::as_tibble(do.call(rbind,checks)),status=if(any(vapply(checks,function(z)z$status=="error",logical(1))))"problems" else "ok",versions=list(R=as.character(getRversion()),S7=if(requireNamespace("S7",quietly=TRUE))as.character(utils::packageVersion("S7")) else NA_character_),plan_compatibility=!is.null(plan),provenance=.acr_provenance("climaterisk_doctor"))
  if(isTRUE(verbose)) print(out); out
}
#' @exportS3Method
print.acr_doctor <- function(x,...) {.acr_compact_print(x,"acr_doctor",c(paste0("overall status: ",x$status),paste0("checks: ",nrow(x$checks))));print(x$checks,n=nrow(x$checks));invisible(x)}

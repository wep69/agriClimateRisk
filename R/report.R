# Reporting layer for agriClimateRisk 1.0.0.

.acr_report_supported <- function(x) {
  inherits(x, c(
    "acr_weather", "acr_qc", "acr_index", "acr_stage", "acr_balance",
    "acr_event", "acr_risk", "acr_completion", "acr_sowing", "acr_comparison",
    "acr_compound", "acr_uncertainty", "acr_map", "acr_zarc", "acr_scenario",
    "acr_forecast", "acr_workflow"
  ))
}

.acr_md_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "NA"
  x <- gsub("\\|", "\\\\|", x)
  x <- gsub("[\r\n]+", " ", x)
  x
}

.acr_md_table <- function(x, max_rows = 20L) {
  if (is.null(x) || !is.data.frame(x) || !ncol(x)) return(character())
  z <- as.data.frame(x, stringsAsFactors = FALSE)
  if (nrow(z) > max_rows) z <- z[seq_len(max_rows), , drop = FALSE]
  vals <- lapply(z, function(v) {
    if (inherits(v, "Date")) format(v)
    else if (is.numeric(v)) ifelse(is.na(v), "NA", format(signif(v, 6), trim = TRUE, scientific = FALSE))
    else .acr_md_escape(v)
  })
  z <- as.data.frame(vals, stringsAsFactors = FALSE)
  header <- paste0("| ", paste(.acr_md_escape(names(z)), collapse = " | "), " |")
  rule <- paste0("| ", paste(rep("---", ncol(z)), collapse = " | "), " |")
  body <- if (nrow(z)) apply(z, 1, function(r) paste0("| ", paste(.acr_md_escape(r), collapse = " | "), " |")) else character()
  c(header, rule, body)
}

.acr_report_class_summary <- function(x) {
  out <- tryCatch(summary(x), error = function(e) NULL)
  if (is.data.frame(out)) return(out)
  if (inherits(x, "acr_workflow")) return(x$graph)
  if (inherits(x, "acr_zarc")) return(x$zarc)
  if (inherits(x, "acr_scenario")) return(x$change)
  if (inherits(x, "acr_forecast")) return(x$scores)
  if (inherits(x, "acr_map")) return(x$coverage)
  NULL
}

.acr_report_hazards <- function(x) {
  if (inherits(x, "acr_event") && .acr_is_hazard(x$hazard)) return(list(x$hazard))
  if (inherits(x, "acr_workflow")) return(x$plan@hazards)
  if (inherits(x, "acr_sowing") && length(x$events)) return(lapply(x$events, function(e) e$hazard))
  list()
}

.acr_report_methods <- function(x, language) {
  pt <- identical(language, "pt-BR")
  cls <- class(x)[1]
  lines <- c(
    if (pt) paste0("Objeto analisado: `", cls, "`.") else paste0("Analysed object: `", cls, "`."),
    if (pt) "Os resultados s\u00e3o apresentados com as defini\u00e7\u00f5es, limiares e proveni\u00eancia armazenados no pr\u00f3prio objeto; o relat\u00f3rio n\u00e3o recalcula a an\u00e1lise."
    else "Results are reported from definitions, thresholds, and provenance already stored in the object; reporting does not recompute the analysis."
  )
  hazards <- .acr_report_hazards(x)
  if (length(hazards)) {
    lines <- c(lines, "", if (pt) "Hazards armazenados:" else "Stored hazards:")
    for (h in hazards) {
      th <- if (is.numeric(h@threshold) && length(h@threshold) == 1L) as.character(h@threshold) else "multivariate/custom"
      lines <- c(lines, paste0(
        "- `", h@hazard_id, "`: type=", h@type, "; variable=", h@variable,
        "; direction=", h@direction, "; threshold=", th, "; duration=", h@duration, "."
      ))
    }
  }
  if (inherits(x, "acr_forecast")) {
    lines <- c(lines, "", if (pt) "Verifica\u00e7\u00e3o probabil\u00edstica:" else "Probabilistic verification:",
      paste0("- reference: `", x$definitions$reference, "`"),
      paste0("- fair finite-ensemble correction: `", x$definitions$fair, "`"),
      if (pt) "- Skill probabil\u00edstico n\u00e3o \u00e9 interpretado automaticamente como benef\u00edcio agron\u00f4mico."
      else "- Probabilistic skill is not automatically interpreted as agronomic benefit."
    )
  }
  if (inherits(x, "acr_zarc")) {
    lines <- c(lines, "", if (pt)
      "**Importante:** qualquer compara\u00e7\u00e3o com ZARC neste relat\u00f3rio \u00e9 uma compara\u00e7\u00e3o de inclus\u00e3o em janela de plantio, n\u00e3o uma reprodu\u00e7\u00e3o oficial da metodologia ZARC."
      else "**Important:** any ZARC comparison in this report is a planting-window inclusion comparison, not an official reproduction of ZARC methodology."
    )
  }
  if (inherits(x, "acr_scenario")) {
    lines <- c(lines, "", if (pt)
      "Cen\u00e1rios futuros s\u00e3o comparados mantendo as defini\u00e7\u00f5es agron\u00f4micas do baseline, salvo adapta\u00e7\u00e3o explicitamente documentada."
      else "Future scenarios are compared using the baseline agronomic definitions unless an adaptation is explicitly documented."
    )
  }
  lines
}

.acr_report_uncertainty <- function(x, language) {
  pt <- identical(language, "pt-BR")
  if (inherits(x, "acr_uncertainty")) return(.acr_md_table(x$summary))
  if (inherits(x, "acr_workflow") && !is.null(x$results$uncertainty)) return(.acr_md_table(x$results$uncertainty$summary))
  if (inherits(x, "acr_scenario") && !is.null(x$uncertainty) && is.data.frame(x$uncertainty)) return(.acr_md_table(x$uncertainty))
  if (inherits(x, "acr_map") && isTRUE(x$uncertainty_retained)) {
    return(if (pt) "A camada espacial preserva limites de incerteza quando dispon\u00edveis." else "The spatial layer preserves uncertainty bounds when available.")
  }
  if (pt) "Nenhum objeto formal de propaga\u00e7\u00e3o de incerteza est\u00e1 anexado a este resultado." else "No formal uncertainty-propagation object is attached to this result."
}

.acr_flatten_provenance <- function(x, prefix = "") {
  if (is.null(x)) return(character())
  if (!is.list(x)) return(paste0(prefix, .acr_md_escape(x)))
  out <- character()
  for (nm in names(x)) {
    val <- x[[nm]]
    key <- if (nzchar(prefix)) paste0(prefix, ".", nm) else nm
    if (is.list(val)) out <- c(out, .acr_flatten_provenance(val, key))
    else if (length(val) <= 8L) out <- c(out, paste0("- `", key, "`: ", paste(.acr_md_escape(val), collapse = ", ")))
    else out <- c(out, paste0("- `", key, "`: [", length(val), " values]"))
  }
  out
}

.acr_report_provenance <- function(x) {
  p <- x$provenance
  if (inherits(x, "acr_workflow")) {
    p <- c(p, list(plan_hash = x$plan@metadata$plan_hash, cache = x$cache, performance = x$performance))
  }
  .acr_flatten_provenance(p)
}

.acr_report_results <- function(x, language) {
  pt <- identical(language, "pt-BR")
  if (inherits(x, "acr_workflow")) {
    lines <- c(if (pt) "### Fluxo executado" else "### Executed workflow", "", .acr_md_table(x$graph), "")
    if (nrow(x$timings)) lines <- c(lines, if (pt) "### Perfil de execu\u00e7\u00e3o" else "### Execution profile", "", .acr_md_table(x$timings), "")
    for (nm in names(x$results)) {
      if (nm == "weather") next
      z <- x$results[[nm]]
      if (is.list(z) && !inherits(z, "agriClimateRisk_result")) {
        lines <- c(lines, paste0("### ", nm), "")
        for (sub in names(z)) {
          tab <- .acr_report_class_summary(z[[sub]])
          lines <- c(lines, paste0("#### ", sub), "", .acr_md_table(tab), "")
        }
      } else {
        tab <- .acr_report_class_summary(z)
        lines <- c(lines, paste0("### ", nm), "", .acr_md_table(tab), "")
      }
    }
    return(lines)
  }
  tab <- .acr_report_class_summary(x)
  if (is.null(tab)) {
    return(c("```text", capture.output(print(x)), "```"))
  }
  .acr_md_table(tab)
}

.acr_report_build <- function(x, template, language, include) {
  pt <- identical(language, "pt-BR")
  title <- switch(template,
    standard = if (pt) "Relat\u00f3rio agriClimateRisk" else "agriClimateRisk report",
    technical = if (pt) "Relat\u00f3rio t\u00e9cnico de risco agroclim\u00e1tico" else "Technical agroclimatic risk report",
    zarc_compare = if (pt) "Compara\u00e7\u00e3o agriClimateRisk e ZARC" else "agriClimateRisk and ZARC comparison",
    scenario = if (pt) "Relat\u00f3rio de cen\u00e1rios clim\u00e1ticos" else "Climate-scenario report"
  )
  lines <- c(paste0("# ", title), "",
    paste0(if (pt) "**Gerado em:** " else "**Generated:** ", .acr_now()), "",
    paste0(if (pt) "**Classe do objeto:** `" else "**Object class:** `", class(x)[1], "`"), ""
  )
  if ("methods" %in% include) lines <- c(lines, paste0("## ", if (pt) "M\u00e9todos e defini\u00e7\u00f5es" else "Methods and definitions"), "", .acr_report_methods(x, language), "")
  if ("results" %in% include) lines <- c(lines, paste0("## ", if (pt) "Resultados" else "Results"), "", .acr_report_results(x, language), "")
  if ("uncertainty" %in% include) lines <- c(lines, paste0("## ", if (pt) "Incerteza" else "Uncertainty"), "", .acr_report_uncertainty(x, language), "")
  if ("provenance" %in% include) lines <- c(lines, paste0("## ", if (pt) "Proveni\u00eancia e rastreabilidade" else "Provenance and traceability"), "", .acr_report_provenance(x), "")
  lines
}

.acr_report_yaml <- function(format, title) {
  fmt <- switch(format, html = "html_document", pdf = "pdf_document", docx = "word_document")
  c("---", paste0("title: \"", gsub('"', "'", title), "\""), paste0("output: ", fmt), "---", "")
}

.acr_report_render_rmarkdown <- function(source_lines, format, output_file) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    .acr_abort("Rendering {.val {format}} requires the optional package {.pkg rmarkdown} or a Quarto installation. Use format='md' or render=FALSE for a renderer-free route.")
  }
  ext <- switch(format, html = "html", pdf = "pdf", docx = "docx")
  input <- tempfile(fileext = ".Rmd")
  on.exit(unlink(input), add = TRUE)
  title <- sub("^#\\s+", "", source_lines[1])
  body <- source_lines[-1]
  writeLines(c(.acr_report_yaml(format, title), body), input, useBytes = TRUE)
  outdir <- dirname(output_file)
  if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  rendered <- tryCatch(
    rmarkdown::render(
      input = input,
      output_format = switch(format, html = "html_document", pdf = "pdf_document", docx = "word_document"),
      output_file = basename(output_file),
      output_dir = outdir,
      quiet = TRUE,
      envir = new.env(parent = baseenv())
    ),
    error = function(e) .acr_abort("Report rendering failed: {conditionMessage(e)}")
  )
  normalizePath(rendered, winslash = "/", mustWork = FALSE)
}

.acr_report_render_quarto <- function(source_lines, format, output_file) {
  q <- Sys.which("quarto")
  if (!nzchar(q)) .acr_abort("Quarto executable was requested but is not available. Install Quarto, choose renderer='rmarkdown', use format='md', or set render=FALSE.")
  input <- tempfile(fileext = ".qmd")
  on.exit(unlink(input), add = TRUE)
  title <- sub("^#\\s+", "", source_lines[1])
  qfmt <- switch(format, html = "html", pdf = "pdf", docx = "docx")
  body <- source_lines[-1]
  yaml <- c("---", paste0("title: \"", gsub('"', "'", title), "\""), paste0("format: ", qfmt), "---", "")
  writeLines(c(yaml, body), input, useBytes = TRUE)
  outdir <- dirname(output_file)
  if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  args <- c("render", input, "--to", qfmt, "--output", basename(output_file), "--output-dir", outdir)
  status <- suppressWarnings(system2(q, args = args, stdout = TRUE, stderr = TRUE))
  code <- attr(status, "status")
  if (!is.null(code) && code != 0L) .acr_abort("Quarto rendering failed: {paste(status, collapse=' ')}")
  normalizePath(output_file, winslash = "/", mustWork = FALSE)
}

#' Create a reproducible agriClimateRisk report
#'
#' Converts an already computed result into a Markdown source and optionally
#' renders HTML, PDF, or DOCX. Reporting never recomputes scientific analyses.
#' Markdown output requires no external renderer.
#'
#' @param x Major agriClimateRisk result or `acr_workflow`.
#' @param format Output format: `html`, `pdf`, `docx`, or `md`.
#' @param template `standard`, `technical`, `zarc_compare`, or `scenario`.
#' @param output_file Optional output path.
#' @param language `en` or `pt-BR`.
#' @param include Sections to include: `methods`, `results`, `uncertainty`,
#'   and/or `provenance`.
#' @param render Render the requested output. If `FALSE`, only prepared source
#'   is returned and no renderer is required.
#' @param ... Optional `renderer = "auto"`, `"quarto"`, or `"rmarkdown"`.
#' @return An S3 `acr_report` with prepared source, optional file, renderer
#'   metadata, object hash, and provenance.
#' @export
climaterisk_report <- function(
  x,
  format = c("html", "pdf", "docx", "md"),
  template = c("standard", "technical", "zarc_compare", "scenario"),
  output_file = NULL,
  language = c("en", "pt-BR"),
  include = c("methods", "results", "uncertainty", "provenance"),
  render = TRUE,
  ...
) {
  if (!.acr_report_supported(x)) .acr_abort("{.arg x} is not a supported agriClimateRisk result.")
  format <- .acr_match_arg(format, c("html", "pdf", "docx", "md"), "format")
  template <- .acr_match_arg(template, c("standard", "technical", "zarc_compare", "scenario"), "template")
  language <- .acr_match_arg(language, c("en", "pt-BR"), "language")
  if (!is.character(include) || anyNA(include)) .acr_abort("{.arg include} must be a character vector.")
  include <- unique(include)
  allowed_sections <- c("methods", "results", "uncertainty", "provenance")
  bad <- setdiff(include, allowed_sections)
  if (length(bad)) .acr_abort("Unknown report sections: {paste(bad, collapse=', ')}.")
  if (!is.logical(render) || length(render) != 1L || is.na(render)) .acr_abort("{.arg render} must be one non-missing logical value.")
  if (template == "zarc_compare" && !inherits(x, "acr_zarc")) .acr_abort("template='zarc_compare' requires an acr_zarc object.")
  if (template == "scenario" && !inherits(x, "acr_scenario")) .acr_abort("template='scenario' requires an acr_scenario object.")

  dots <- list(...)
  unknown <- setdiff(names(dots), "renderer")
  if (length(unknown)) .acr_abort("Unknown report options in {.arg ...}: {paste(unknown, collapse=', ')}.")
  renderer <- dots$renderer
  if (is.null(renderer)) renderer <- "auto"
  renderer <- .acr_match_arg(renderer, c("auto", "quarto", "rmarkdown"), "renderer")

  source_lines <- .acr_report_build(x, template, language, include)
  object_hash <- .acr_hash(x)
  file <- NULL
  used <- "none"

  if (isTRUE(render)) {
    ext <- switch(format, md = "md", html = "html", pdf = "pdf", docx = "docx")
    if (is.null(output_file)) output_file <- file.path(getwd(), paste0("agriClimateRisk-report.", ext))
    if (!is.character(output_file) || length(output_file) != 1L || is.na(output_file) || !nzchar(output_file)) {
      .acr_abort("{.arg output_file} must be NULL or one non-empty path.")
    }
    if (format == "md") {
      dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
      writeLines(source_lines, output_file, useBytes = TRUE)
      file <- normalizePath(output_file, winslash = "/", mustWork = FALSE)
      used <- "native_markdown"
    } else {
      if (renderer == "auto") renderer <- if (nzchar(Sys.which("quarto"))) "quarto" else "rmarkdown"
      file <- if (renderer == "quarto") .acr_report_render_quarto(source_lines, format, output_file)
      else .acr_report_render_rmarkdown(source_lines, format, output_file)
      used <- renderer
    }
  }

  .acr_new_s3(
    "acr_report",
    source = source_lines,
    file = file,
    format = format,
    template = template,
    language = language,
    sections = include,
    object_hash = object_hash,
    render_metadata = list(
      render = isTRUE(render), renderer = used,
      renderer_requested = renderer,
      recomputed_scientific_results = FALSE
    ),
    provenance = .acr_provenance(
      "climaterisk_report", object_hash,
      list(runtime = .acr_runtime_fingerprint())
    )
  )
}

#' @exportS3Method
print.acr_report <- function(x, ...) {
  .acr_compact_print(x, "acr_report", c(
    paste0("format: ", x$format),
    paste0("template: ", x$template),
    paste0("language: ", x$language),
    paste0("rendered: ", !is.null(x$file)),
    paste0("renderer: ", x$render_metadata$renderer)
  ))
}

#' @exportS3Method
summary.acr_report <- function(object, ...) {
  tibble::tibble(
    format = object$format, template = object$template, language = object$language,
    rendered = !is.null(object$file), renderer = object$render_metadata$renderer,
    object_hash = object$object_hash
  )
}

#' @exportS3Method
as.data.frame.acr_report <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(summary(x), row.names = row.names, optional = optional)
}

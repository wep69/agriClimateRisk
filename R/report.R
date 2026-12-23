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

# Registry of complete tables behind the rendered report, for CSV export.
# Truncation in the printed report is always declared; the CSV is complete.
.acr_table_registry <- new.env(parent = emptyenv())
.acr_register_table <- function(name, x) {
  if (is.null(x) || !is.data.frame(x) || !ncol(x)) return(invisible(NULL))
  nm <- gsub("[^A-Za-z0-9_.-]", "_", name)
  base <- nm; i <- 2L
  while (exists(nm, envir = .acr_table_registry, inherits = FALSE)) {
    nm <- paste0(base, "_", i); i <- i + 1L
  }
  assign(nm, as.data.frame(x, stringsAsFactors = FALSE), envir = .acr_table_registry)
  invisible(nm)
}

.acr_format_cell <- function(v, nm) {
  if (inherits(v, "Date")) return(format(v))
  if (is.logical(v)) return(ifelse(is.na(v), "NA", as.character(v)))
  if (!is.numeric(v)) return(.acr_md_escape(v))
  prob_like <- grepl("probab|_pp$|agreement|sharpness|prevalence|fraction|rate|skill|auc|phi|ks$|lower|upper|estimate|delta|difference|mc_se|^se$|_se$", nm)
  count_like <- grepl("^n($|_)|events|completed|cases|members|blocks|days|duration|year|bin$|count", nm)
  out <- if (prob_like) format(round(v, 3), nsmall = 3, trim = TRUE, scientific = FALSE)
         else format(signif(v, 4), trim = TRUE, scientific = FALSE)
  # A small non-zero value (e.g. mc_se = 0.0004) must never display as
  # 0.000: use significant digits / scientific notation below 0.001.
  if (prob_like) {
    small <- is.finite(v) & v != 0 & abs(v) < 0.001
    if (any(small)) out[small] <- formatC(v[small], format = "g", digits = 3)
  }
  if (count_like) {
    whole <- !is.na(v) & v == round(v)
    out[whole] <- format(as.integer(round(v[whole])), trim = TRUE)
  }
  out[is.na(v)] <- "NA"
  out
}

# csv_status declares what will actually happen to the complete table:
# "written" (CSV beside the rendered report), "disabled"
# (write_table_csv = FALSE) or "not_rendered" (render = FALSE). The
# Markdown never claims a CSV exists unless it will be written.
.acr_md_table <- function(x, max_rows = 50L, caption = NULL, note = NULL,
                          language = "en", register_as = NULL,
                          csv_status = "not_rendered") {
  if (is.null(x) || !is.data.frame(x) || !ncol(x)) return(character())
  pt <- identical(language, "pt-BR")
  csv_nm <- if (!is.null(register_as)) .acr_register_table(register_as, x) else NULL
  z <- as.data.frame(x, stringsAsFactors = FALSE)
  n_total <- nrow(z)
  truncated <- is.finite(max_rows) && n_total > max_rows
  if (truncated) z <- z[seq_len(max_rows), , drop = FALSE]
  vals <- Map(.acr_format_cell, z, names(z))
  zf <- as.data.frame(vals, stringsAsFactors = FALSE, check.names = FALSE)
  header <- paste0("| ", paste(.acr_md_escape(names(zf)), collapse = " | "), " |")
  rule <- paste0("| ", paste(rep("---", ncol(zf)), collapse = " | "), " |")
  body <- if (nrow(zf)) apply(zf, 1, function(r) paste0("| ", paste(.acr_md_escape(r), collapse = " | "), " |")) else character()
  out <- c(if (!is.null(caption)) c(paste0("**", caption, "**"), ""),
           header, rule, body, "")
  csv_written <- identical(csv_status, "written") && !is.null(csv_nm)
  no_csv_reason <- if (identical(csv_status, "disabled"))
      if (pt) "write_table_csv=FALSE, nenhum CSV foi gravado" else "write_table_csv=FALSE, so no CSV was written"
    else if (pt) "render=FALSE, nenhum CSV foi gravado" else "render=FALSE, so no CSV was written"
  if (truncated) {
    out <- c(out, if (csv_written) {
      if (pt) sprintf("> **Tabela truncada na exibicao: mostrando %d de %d linhas** (primeiras %d, ordem do objeto). A tabela completa (%d linhas) esta no CSV `%s.csv` gravado junto ao relatorio; nenhum resultado foi omitido silenciosamente.",
                      max_rows, n_total, max_rows, n_total, csv_nm)
      else sprintf("> **Table truncated for display: showing %d of %d rows** (first %d, object order). The complete table (%d rows) is in the CSV `%s.csv` written beside the report; no result was silently omitted.",
                   max_rows, n_total, max_rows, n_total, csv_nm)
    } else {
      if (pt) sprintf("> **Tabela truncada na exibicao: mostrando %d de %d linhas** (primeiras %d, ordem do objeto). A tabela completa (%d linhas) NAO esta em CSV (%s); ela esta em `report$tables$%s` no objeto retornado. As linhas alem de %d nao sao exibidas aqui.",
                      max_rows, n_total, max_rows, n_total, no_csv_reason,
                      if (is.null(csv_nm)) "tabela" else csv_nm, max_rows)
      else sprintf("> **Table truncated for display: showing %d of %d rows** (first %d, object order). The complete table (%d rows) is NOT in a CSV (%s); it is in `report$tables$%s` in the returned object. Rows beyond %d are not shown here.",
                   max_rows, n_total, max_rows, n_total, no_csv_reason,
                   if (is.null(csv_nm)) "table" else csv_nm, max_rows)
    }, "")
  } else if (!is.null(csv_nm)) {
    out <- c(out, if (csv_written) {
      if (pt) sprintf("> Tabela completa (%d linhas); CSV identico: `%s.csv`.", n_total, csv_nm)
      else sprintf("> Complete table (%d rows); identical CSV: `%s.csv`.", n_total, csv_nm)
    } else {
      if (pt) sprintf("> Tabela completa (%d linhas) exibida; nenhum CSV gravado (%s).", n_total, no_csv_reason)
      else sprintf("> Complete table (%d rows) shown; no CSV written (%s).", n_total, no_csv_reason)
    }, "")
  }
  if (!is.null(note)) out <- c(out, paste0("> ", note), "")
  out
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
  out <- list()
  add <- function(h) if (.acr_is_hazard(h)) out[[h@hazard_id]] <<- h
  if (inherits(x, "acr_event")) add(x$hazard)
  if (inherits(x, "acr_risk")) add(x$definitions$hazard)
  if (inherits(x, "acr_workflow")) for (h in x$plan@hazards) add(h)
  if (inherits(x, "acr_sowing") && length(x$events)) for (e in x$events) add(e$hazard)
  if (inherits(x, "acr_scenario")) for (h in x$definitions$hazards) add(h)
  if (inherits(x, "acr_completion") && length(x$fatal_events))
    for (e in x$fatal_events) if (inherits(e, "acr_event")) add(e$hazard)
  if (inherits(x, "acr_compound") && !is.null(x$hazards))
    for (h in x$hazards) add(h)
  unname(out)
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
      unit <- h@parameters$unit
      lines <- c(lines, paste0(
        "- `", h@hazard_id, "`: type=", h@type, "; variable=", h@variable,
        "; direction=", h@direction, "; threshold=", th,
        if (!is.null(unit) && nzchar(unit)) paste0(" ", unit) else " (unit not declared)",
        "; duration=", h@duration,
        if (length(h@vulnerability)) paste0("; vulnerable stages=", paste(names(h@vulnerability), collapse = ",")) else "",
        if (!is.null(h@parameters$interpretation)) paste0("; interpretation safeguard: ", h@parameters$interpretation) else "",
        "."
      ))
      if (!is.null(h@parameters$clauses)) {
        for (cl in h@parameters$clauses)
          lines <- c(lines, paste0("  - clause: ", cl$variable, " ", cl$direction, " ", cl$threshold,
                                   if (!is.null(cl$unit)) paste0(" ", cl$unit) else ""))
      }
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

.acr_report_uncertainty <- function(x, language, max_rows = 50L, csv_status = "not_rendered") {
  pt <- identical(language, "pt-BR")
  note_kind <- if (pt)
    "Intervalos sao rotulados por tipo na tabela de interpretacao: intervalo de confianca/credibilidade, dispersao entre membros (nao e IC), dispersao/limites de sensibilidade. NA e explicito e nunca lido como zero."
  else
    "Intervals are labelled by kind in the interpretation table: confidence/credible interval, between-member dispersion (not a CI), sensitivity dispersion/bounds. NA is explicit and never read as zero."
  if (inherits(x, "acr_uncertainty"))
    return(c(note_kind, "", .acr_md_table(x$summary, max_rows, language = language,
             csv_status = csv_status, register_as = "uncertainty_summary",
             caption = if (pt) "Resumo de incerteza" else "Uncertainty summary",
             note = paste0("method=", x$method, "; interval kind is declared per row in the interpretation table; mc_se is the finite-draw/member error."))))
  if (inherits(x, "acr_workflow") && !is.null(x$results$uncertainty))
    return(c(note_kind, "", .acr_md_table(x$results$uncertainty$summary, max_rows,
             language = language, csv_status = csv_status,
             register_as = "uncertainty_summary")))
  if (inherits(x, "acr_scenario"))
    return(c(note_kind, "",
      if (pt) "A dispersao entre membros esta desenhada/tabularizada nos resultados (ensemble_agreement e delta por membro em change); quantis de membros nao sao intervalos de confianca."
      else "Between-member dispersion is tabulated with the results (ensemble_agreement and per-member deltas in change); member quantiles are not confidence intervals."))
  if (inherits(x, "acr_map") && isTRUE(x$uncertainty_retained))
    return(c(note_kind, "",
      if (pt) "A camada espacial preserva limites lower/upper quando disponiveis; eles nao foram descartados."
      else "The spatial layer preserves lower/upper bounds when available; they were not dropped."))
  c(note_kind, "",
    if (pt) "Nenhum objeto formal de propagacao de incerteza esta anexado; os intervalos ja presentes nas tabelas de resultados (ex.: Wilson) continuam valendo e estao rotulados na tabela de interpretacao."
    else "No formal uncertainty-propagation object is attached; intervals already in the result tables (e.g. Wilson) still apply and are labelled in the interpretation table.")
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

.acr_report_results <- function(x, language, max_rows = 50L, csv_status = "not_rendered",
                                threshold = NULL) {
  pt <- identical(language, "pt-BR")
  cap <- function(en, pt_txt) if (pt) pt_txt else en
  lines <- character()
  # Interpretation table first (rule-based reading), when supported. A
  # declared threshold is passed through; if the class has no
  # interpretation table the omission (and the unused threshold) is
  # declared in the report and warned, never silent.
  interp <- tryCatch(climaterisk_table(x, threshold = threshold, language = language),
                     error = function(e) e)
  if (inherits(interp, "error")) {
    # A threshold-validation error (e.g. outside [0, 1] for a probability)
    # is a caller error and propagates; only an unsupported class degrades
    # to a declared omission.
    if (grepl("threshold.*lie in|threshold.*one finite", conditionMessage(interp)))
      stop(interp)
    if (!is.null(threshold))
      .acr_warn("Declared threshold {threshold} was not applied: no interpretation table for class {class(x)[1]} ({conditionMessage(interp)}).")
    lines <- c(lines, paste0("> ", cap(
      sprintf("No interpretation table for class `%s`: %s Class tables below are reported without a declared-threshold reading.",
              class(x)[1], conditionMessage(interp)),
      sprintf("Sem tabela de interpretacao para a classe `%s`: %s As tabelas da classe abaixo sao reportadas sem leitura contra limiar declarado.",
              class(x)[1], conditionMessage(interp)))), "")
    interp <- NULL
  }
  if (!is.null(interp) && nrow(interp)) {
    lines <- c(lines, paste0("### ", cap("Interpretation table (declared reading rules)",
                                         "Tabela de interpretacao (regras de leitura declaradas)")), "",
      .acr_md_table(interp, max_rows, language = language, csv_status = csv_status,
        register_as = "interpretation",
        caption = cap("Estimate, interval kind, declared reference, MC-SE, n, status and non-causal reading",
                      "Estimativa, tipo de intervalo, referencia declarada, MC-SE, n, status e leitura nao causal"),
        note = cap("Reading rules: interval entirely below/above/crosses the declared reference; dispersion is never upgraded to a confidence interval; NA is not zero; no recommendation without a declared threshold.",
                   "Regras: intervalo inteiramente abaixo/acima/cruza a referencia declarada; dispersao nunca vira intervalo de confianca; NA nao e zero; sem recomendacao sem limiar declarado.")))
  }
  add_table <- function(tab, name, en, pt_txt, note = NULL) {
    if (is.null(tab) || !is.data.frame(tab) || !ncol(tab) || !nrow(tab)) return()
    lines <<- c(lines, paste0("### ", cap(en, pt_txt)), "",
      .acr_md_table(tab, max_rows, language = language, csv_status = csv_status,
                    register_as = name,
                    caption = cap(en, pt_txt), note = note))
  }
  if (inherits(x, "acr_workflow")) {
    add_table(x$graph, "workflow_graph", "Executed workflow", "Fluxo executado")
    if (nrow(x$timings)) add_table(x$timings, "workflow_timings", "Execution profile", "Perfil de execucao")
    for (nm in names(x$results)) {
      if (nm == "weather") next
      z <- x$results[[nm]]
      if (is.list(z) && !inherits(z, "agriClimateRisk_result")) {
        for (sub in names(z))
          add_table(.acr_report_class_summary(z[[sub]]), paste0(nm, "_", sub), paste(nm, sub), paste(nm, sub))
      } else {
        add_table(.acr_report_class_summary(z), nm, nm, nm)
      }
    }
    return(lines)
  }
  if (inherits(x, "acr_forecast")) {
    add_table(x$scores, "forecast_scores", "Verification scores", "Escores de verificacao",
      cap("Read calibration (reliability), discrimination (ROC/AUC) and sharpness separately; skill is not agronomic benefit.",
          "Ler calibracao (reliability), discriminacao (ROC/AUC) e sharpness separadamente; skill nao e beneficio agronomico."))
    add_table(x$reliability, "forecast_reliability", "Reliability bins (Wilson interval, n per bin)",
              "Bins de reliability (intervalo de Wilson, n por bin)")
    add_table(x$roc, "forecast_roc", "ROC points and AUC", "Pontos ROC e AUC")
    add_table(x$calibration, "forecast_calibration", "Calibration diagnostics", "Diagnosticos de calibracao")
    add_table(x$decisions, "forecast_decisions", "Decision diagnostics", "Diagnosticos de decisao")
    return(lines)
  }
  if (inherits(x, "acr_scenario")) {
    add_table(x$ensemble_agreement, "scenario_ensemble_agreement",
              "Ensemble agreement (member dispersion, not a CI)", "Concordancia do ensemble (dispersao entre membros, nao e IC)")
    add_table(x$change, "scenario_change", "Per-member change (delta/ratio vs baseline)",
              "Mudanca por membro (delta/razao vs baseline)")
    add_table(x$baseline, "scenario_baseline", "Baseline metrics", "Metricas do baseline")
    add_table(x$window_change, "scenario_window_change", "Sowing-window change", "Mudanca da janela de semeadura")
    return(lines)
  }
  if (inherits(x, "acr_compound")) {
    add_table(x$joint_summary, "compound_joint", "Compound joint/conditional summary",
              "Resumo conjunto/condicional do compound",
      cap("Expected joint under independence and excess over independence are reported; phi is case co-occurrence, not temporal overlap.",
          "Conjunta esperada sob independencia e excesso sao reportados; phi e coocorrencia de caso, nao overlap temporal."))
    add_table(x$dependence, "compound_dependence", "Marginals and dependence (phi/odds ratio with intervals)",
              "Marginais e dependencia (phi/razao de chances com intervalos)")
    return(lines)
  }
  if (inherits(x, "acr_event")) {
    add_table(summary(x), "event_summary", "Event summary", "Resumo de eventos",
      cap("With zero events, mean duration/severity are NA (undefined), never 0.",
          "Com zero eventos, duracao/severidade medias sao NA (indefinidas), nunca 0."))
    if (!is.null(x$return_levels))
      add_table(x$return_levels, "eva_return_levels", "EVA return levels with interval",
                "Niveis de retorno EVA com intervalo",
        cap("Per-site GEV on complete annual blocks; profile interval measured coverage ~0.90-0.91 at nominal 95%.",
            "GEV por local em blocos anuais completos; cobertura medida do intervalo de perfil ~0,90-0,91 no nominal 95%."))
    add_table(x$events, "events", "Events", "Eventos")
    return(lines)
  }
  if (inherits(x, "acr_sowing")) {
    add_table(x$candidates, "sowing_candidates", "Sowing candidates (completion and risk intervals retained)",
              "Candidatos de semeadura (intervalos de completion e risco retidos)",
      cap("Feasibility/Pareto use point estimates; the interpretation table reads each interval against the stored constraint.",
          "Viabilidade/Pareto usam estimativas pontuais; a tabela de interpretacao le cada intervalo contra a restricao armazenada."))
    add_table(x$risk_matrix, "sowing_risk_matrix", "Risk matrix (long, with n/events/interval)",
              "Matriz de risco (longa, com n/eventos/intervalo)")
    add_table(x$window, "sowing_window", "Sowing window summary", "Resumo da janela de semeadura")
    return(lines)
  }
  if (inherits(x, "acr_risk")) {
    add_table(x$probability, "risk_probability", "Event probability by stratum",
              "Probabilidade do evento por estrato",
      cap("Denominator = valid exposures; n_invalid and sensitivity bounds (probability_min/max) are reported, never recoded as non-events.",
          "Denominador = exposicoes validas; n_invalid e limites de sensibilidade reportados, nunca recodificados como nao-eventos."))
    return(lines)
  }
  tab <- .acr_report_class_summary(x)
  if (is.null(tab)) return(c(lines, "```text", capture.output(print(x)), "```"))
  c(lines, .acr_md_table(tab, max_rows, language = language, csv_status = csv_status,
                         register_as = paste0(class(x)[1], "_summary"),
                         caption = cap("Result summary", "Resumo do resultado")))
}

.acr_report_build <- function(x, template, language, include, max_rows = 50L,
                              csv_status = "not_rendered", threshold = NULL) {
  pt <- identical(language, "pt-BR")
  # fresh registry per report so CSV export matches this report exactly
  rm(list = ls(envir = .acr_table_registry), envir = .acr_table_registry)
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
  if ("results" %in% include) lines <- c(lines, paste0("## ", if (pt) "Resultados" else "Results"), "", .acr_report_results(x, language, max_rows, csv_status, threshold), "")
  if ("uncertainty" %in% include) lines <- c(lines, paste0("## ", if (pt) "Incerteza" else "Uncertainty"), "", .acr_report_uncertainty(x, language, max_rows, csv_status), "")
  if ("provenance" %in% include) lines <- c(lines, paste0("## ", if (pt) "Proveni\u00eancia e rastreabilidade" else "Provenance and traceability"), "", .acr_report_provenance(x), "")
  tables <- as.list(.acr_table_registry)
  list(lines = lines, tables = tables)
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
#' @param table_max_rows Maximum rows displayed per table in the report
#'   (default 50; `Inf` shows all). Display truncation is always declared
#'   in the report with the total row count, never silent.
#' @param write_table_csv When rendering, also write every report table in
#'   full as CSV beside `output_file` (default `TRUE`), so a truncated
#'   display never loses results. Paths are returned in `table_csv`. With
#'   `FALSE` (or `render = FALSE`) the report text says explicitly that no
#'   CSV was written and points to `tables` in the returned object; it
#'   never claims a CSV exists.
#' @param threshold Optional single finite declared decision threshold,
#'   passed to [climaterisk_table()] for the interpretation table (same
#'   validation: outside `[0, 1]` errors for probability quantities).
#'   `NULL` keeps the automatic references (stored sowing constraints,
#'   zero change for scenario deltas, calibration reference for forecast
#'   bins). If the class has no interpretation table, the report declares
#'   the omission and warns that the threshold was not applied.
#' @param ... Optional `renderer = "auto"`, `"quarto"`, or `"rmarkdown"`.
#' @return An S3 `acr_report` with prepared source, optional file, renderer
#'   metadata, object hash, and provenance.
#' @export
#' @seealso [climaterisk_table()], [climaterisk_workflow()], [climaterisk_zarc()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_report.R`.
#' @references
#'
#'   Pereira, W. E. and Pereira Martinez, M. H. (2026).
#'   agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
#'   R package version 1.2.0 (see DESCRIPTION and NEWS).
#' @examples
#'
#' z <- climaterisk_zarc(source = "bundled")
#' r <- climaterisk_report(z, format = "md",
#'                         template = "zarc_compare",
#'                         language = "en", render = FALSE)
#' head(r$source)
climaterisk_report <- function(
  x,
  format = c("html", "pdf", "docx", "md"),
  template = c("standard", "technical", "zarc_compare", "scenario"),
  output_file = NULL,
  language = c("en", "pt-BR"),
  include = c("methods", "results", "uncertainty", "provenance"),
  render = TRUE,
  table_max_rows = 50L,
  write_table_csv = TRUE,
  threshold = NULL,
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
  if (!is.numeric(table_max_rows) || length(table_max_rows) != 1L || is.na(table_max_rows) ||
      table_max_rows < 1 || (is.finite(table_max_rows) && table_max_rows != as.integer(table_max_rows)))
    .acr_abort("{.arg table_max_rows} must be one positive integer or Inf.")
  if (!is.logical(write_table_csv) || length(write_table_csv) != 1L || is.na(write_table_csv))
    .acr_abort("{.arg write_table_csv} must be one non-missing logical value.")
  if (!is.null(threshold) &&
      (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold)))
    .acr_abort("{.arg threshold} must be NULL or one finite number (a declared decision threshold).")
  if (!is.null(threshold) && !"results" %in% include)
    .acr_warn("Declared threshold {threshold} was not applied: the 'results' section (with the interpretation table) is not included in this report.")
  if (template == "zarc_compare" && !inherits(x, "acr_zarc")) .acr_abort("template='zarc_compare' requires an acr_zarc object.")
  if (template == "scenario" && !inherits(x, "acr_scenario")) .acr_abort("template='scenario' requires an acr_scenario object.")

  dots <- list(...)
  unknown <- setdiff(names(dots), "renderer")
  if (length(unknown)) .acr_abort("Unknown report options in {.arg ...}: {paste(unknown, collapse=', ')}.")
  renderer <- dots$renderer
  if (is.null(renderer)) renderer <- "auto"
  renderer <- .acr_match_arg(renderer, c("auto", "quarto", "rmarkdown"), "renderer")

  csv_status <- if (!isTRUE(render)) "not_rendered"
                else if (isTRUE(write_table_csv)) "written" else "disabled"
  built <- .acr_report_build(x, template, language, include, table_max_rows,
                             csv_status = csv_status, threshold = threshold)
  source_lines <- built$lines
  report_tables <- built$tables
  table_csv <- character()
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

  if (isTRUE(render) && isTRUE(write_table_csv) && length(report_tables)) {
    csv_dir <- dirname(output_file)
    dir.create(csv_dir, recursive = TRUE, showWarnings = FALSE)
    for (nm in names(report_tables)) {
      path <- file.path(csv_dir, paste0(nm, ".csv"))
      utils::write.csv(report_tables[[nm]], path, row.names = FALSE, na = "NA")
      table_csv[nm] <- normalizePath(path, winslash = "/", mustWork = FALSE)
    }
  }
  if (isTRUE(render) && !isTRUE(write_table_csv) &&
      any(vapply(report_tables, nrow, integer(1)) > table_max_rows))
    .acr_warn("Report display truncates at least one table at {table_max_rows} rows (declared in the report) and write_table_csv=FALSE, so no complete CSV was written. Set write_table_csv=TRUE or table_max_rows=Inf to keep every row.")

  .acr_new_s3(
    "acr_report",
    source = source_lines,
    file = file,
    format = format,
    template = template,
    language = language,
    sections = include,
    tables = report_tables,
    table_csv = table_csv,
    table_max_rows = table_max_rows,
    threshold = threshold,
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

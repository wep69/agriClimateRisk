\name{climaterisk_report}
\alias{climaterisk_report}
\title{Create a reproducible agriClimateRisk report}
\usage{
climaterisk_report(
  x,
  format = c("html", "pdf", "docx", "md"),
  template = c("standard", "technical", "zarc_compare", "scenario"),
  output_file = NULL,
  language = c("en", "pt-BR"),
  include = c("methods", "results", "uncertainty", "provenance"),
  render = TRUE,
  ...
)
}
\arguments{
\item{x}{A major agriClimateRisk result or \code{acr_workflow}.}
\item{format}{Output format: \code{html}, \code{pdf}, \code{docx}, or renderer-free \code{md}.}
\item{template}{Report template: \code{standard}, \code{technical}, \code{zarc_compare}, or \code{scenario}.}
\item{output_file}{Optional destination path.}
\item{language}{\code{en} or \code{pt-BR}.}
\item{include}{Sections to include: methods, results, uncertainty, and/or provenance.}
\item{render}{Render a file. If \code{FALSE}, return prepared source without requiring an external renderer.}
\item{...}{Optional \code{renderer="auto"}, \code{"quarto"}, or \code{"rmarkdown"}.}
}
\value{An \code{acr_report} object containing prepared Markdown source, optional rendered file path, format/template metadata, source object hash, renderer metadata, and provenance.}
\description{Transforms existing agriClimateRisk results into reproducible technical reports without recomputing scientific analyses. Markdown output is native and requires no Pandoc, LaTeX, Quarto, or R Markdown installation.}
\details{When rendering HTML, PDF, or DOCX, \code{renderer="auto"} prefers an available Quarto executable and otherwise uses the optional \pkg{rmarkdown} package. The ZARC comparison template explicitly states that package-derived planting-window inclusion is not an official reproduction of ZARC methodology. Scenario reports preserve the distinction between baseline definitions and future-climate changes.}

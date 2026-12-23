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
  table_max_rows = 50L,
  write_table_csv = TRUE,
  threshold = NULL,
  ...
)
}
\arguments{
\item{x}{A major agriClimateRisk result or \code{acr_workflow}.}
\item{format}{Output format: \code{html}, \code{pdf}, \code{docx}, or renderer-free
\code{md}.}
\item{template}{Report template: \code{standard}, \code{technical}, \code{zarc_compare},
or \code{scenario}.}
\item{output_file}{Optional destination path.}
\item{language}{\code{en} or \code{pt-BR}.}
\item{include}{Sections to include: methods, results, uncertainty, and/or provenance.}
\item{render}{Render a file. If \code{FALSE}, return prepared source without requiring
an external renderer.}
\item{table_max_rows}{Maximum rows displayed per table (default 50; \code{Inf} shows
all). Display truncation is always declared with the total row count, never silent.}
\item{write_table_csv}{When rendering, write every report table in full as CSV beside
\code{output_file} (default \code{TRUE}); paths returned in \code{table_csv}. With
\code{FALSE} (or \code{render=FALSE}) the report text says explicitly that no CSV was
written and points to \code{tables} in the returned object; it never claims a CSV
exists.}
\item{threshold}{Optional single finite declared decision threshold passed to
\code{climaterisk_table()} for the interpretation table (outside [0,1] errors for
probability quantities). \code{NULL} keeps the automatic references. If the class has no
interpretation table, the omission is declared in the report and the unused threshold is
warned.}
\item{...}{Optional \code{renderer="auto"}, \code{"quarto"}, or \code{"rmarkdown"}.}
}
\value{An \code{acr_report} object containing prepared Markdown source, optional
rendered file path, format/template metadata, source object hash, renderer metadata, and
provenance.}
\description{Transforms existing agriClimateRisk results into reproducible technical
reports without recomputing scientific analyses. Markdown output is native and requires
no Pandoc, LaTeX, Quarto, or R Markdown installation.}
\details{When rendering HTML, PDF, or DOCX, \code{renderer="auto"} prefers an available
Quarto executable and otherwise uses the optional \pkg{rmarkdown} package. The ZARC
comparison template explicitly states that package-derived planting-window inclusion is
not an official reproduction of ZARC methodology. Scenario reports preserve the
distinction between baseline definitions and future-climate changes.}
\references{
Pereira, W. E. and Pereira Martinez, M. H. (2026).
agriClimateRisk: Stage-Aware Agroclimatic Risk Analysis for Crops.
R package version 1.2.0 (see DESCRIPTION and NEWS).
}
\seealso{
\code{\link{climaterisk_table}}, \code{\link{climaterisk_workflow}},
\code{\link{climaterisk_zarc}}

Extended executable examples are installed
in \file{inst/examples/climaterisk_report.R}.
}
\examples{
z <- climaterisk_zarc(source = "bundled")
r <- climaterisk_report(z, format = "md",
                        template = "zarc_compare",
                        language = "en", render = FALSE)
head(r$source)
}

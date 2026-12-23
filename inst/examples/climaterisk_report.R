library(agriClimateRisk)
# Three agronomic examples for climaterisk_report().
# Reporting does not recompute scientific analyses.

fc <- utils::read.csv(system.file("extdata", "acr_demo_hindcast.csv", package = "agriClimateRisk"))
obs <- utils::read.csv(system.file("extdata", "acr_demo_hindcast_obs.csv", package = "agriClimateRisk"))
skill <- climaterisk_forecast(
  fc[fc$hazard_id == "heat35", ],
  obs[obs$hazard_id == "heat35", ],
  group_by = c("hazard_id", "stage_id", "sowing_key", "lead")
)

# Example 1: renderer-free Portuguese technical Markdown report
r1 <- climaterisk_report(
  skill, format = "md", template = "technical",
  language = "pt-BR", output_file = tempfile(fileext = ".md")
)
r1$file

# Example 2: prepare an English HTML report source without rendering
r2 <- climaterisk_report(
  skill, format = "html", template = "standard",
  language = "en", render = FALSE
)
head(r2$source)

# Example 3: ZARC comparison report preserves the methodological disclaimer
z <- climaterisk_zarc(source = "bundled")
r3 <- climaterisk_report(
  z, format = "md", template = "zarc_compare",
  language = "pt-BR", render = FALSE
)
grep("ZARC", r3$source, value = TRUE)

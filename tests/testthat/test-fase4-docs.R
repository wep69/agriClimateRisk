test_that("citation declares final version 1.2.0, publication pending", {
  cit <- utils::citation("agriClimateRisk")
  txt <- paste(format(cit, style = "text"), collapse = "\n")
  expect_match(txt, as.character(utils::packageVersion("agriClimateRisk")),
               fixed = TRUE)
  expect_match(txt, "not published", ignore.case = TRUE)
  expect_no_match(txt, "development version", ignore.case = TRUE)
})

test_that("Fase 4: reference notes ship inside the package", {
  path <- system.file("REFERENCE_NOTES.md", package = "agriClimateRisk")
  expect_true(nzchar(path) && file.exists(path))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(txt, "climdex.pcic", fixed = TRUE)
  expect_match(txt, "extRemes", fixed = TRUE)
  expect_match(txt, "no primacy claim", fixed = TRUE)
  expect_match(txt, "not published", fixed = TRUE)
})

test_that("Fase 4: one executable example script per exported function", {
  dir <- system.file("examples", package = "agriClimateRisk")
  scripts <- list.files(dir, pattern = "\\.R$")
  exports <- getNamespaceExports("agriClimateRisk")
  functions <- setdiff(exports,
                       c("AcrCrop", "AcrHazard", "AcrPlan",
                         "AcrScenarioSpec"))
  expect_setequal(sub("\\.R$", "", scripts), functions)
  for (f in file.path(dir, scripts)) {
    lines <- readLines(f, warn = FALSE)
    code <- lines[nzchar(trimws(lines)) & !grepl("^\\s*#", lines)]
    expect_true(length(code) > 0, info = f)
    expect_true(any(grepl("library\\(agriClimateRisk\\)", lines)),
                info = f)
  }
})

test_that("Fase 4: forecast plots run with long stratum labels", {
  fc <- utils::read.csv(system.file("extdata", "acr_demo_hindcast.csv",
                                    package = "agriClimateRisk"))
  obs <- utils::read.csv(system.file("extdata",
                                     "acr_demo_hindcast_obs.csv",
                                     package = "agriClimateRisk"))
  skill <- climaterisk_forecast(
    fc, obs,
    group_by = c("hazard_id", "stage_id", "sowing_key", "lead"))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_s3_class(plot(skill, type = "reliability"), "data.frame")
  expect_s3_class(plot(skill, type = "roc"), "data.frame")
})

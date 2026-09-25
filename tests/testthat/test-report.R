test_that("Markdown report works without an external renderer", {
  ev <- fixture_event_object("heat35", "2020-01-02", "2020-01-02", 2020L)
  f <- tempfile(fileext = ".md")
  out <- climaterisk_report(ev, format = "md", template = "technical", output_file = f)
  expect_s3_class(out, "acr_report")
  expect_true(file.exists(f))
  expect_true(any(grepl("threshold=35", readLines(f), fixed = TRUE)))
  expect_identical(out$render_metadata$renderer, "native_markdown")
})

test_that("report language labels and source-only route are explicit", {
  ev <- fixture_event_object("heat35", "2020-01-02", "2020-01-02", 2020L)
  out <- climaterisk_report(ev, format = "html", language = "pt-BR", render = FALSE)
  expect_false(!is.null(out$file))
  expect_true(any(grepl("Métodos e definições", out$source, fixed = TRUE)))
  expect_false(out$render_metadata$recomputed_scientific_results)
})

test_that("reporting does not mutate or recompute the source result", {
  ev <- fixture_event_object("heat35", "2020-01-02", "2020-01-02", 2020L)
  before <- serialize(ev, NULL)
  out <- climaterisk_report(ev, format = "md", render = FALSE)
  after <- serialize(ev, NULL)
  expect_identical(before, after)
  expect_false(out$render_metadata$recomputed_scientific_results)
})

test_that("ZARC report contains comparison disclaimer", {
  z <- climaterisk_zarc(source = "bundled")
  out <- climaterisk_report(z, format = "md", template = "zarc_compare", language = "en", render = FALSE)
  expect_true(any(grepl("not an official reproduction of ZARC methodology", out$source, fixed = TRUE)))
})

test_that("scenario template requires an acr_scenario", {
  ev <- fixture_event_object("heat35", "2020-01-02", "2020-01-02", 2020L)
  expect_error(climaterisk_report(ev, template = "scenario", render = FALSE), "acr_scenario")
})

test_that("missing requested renderer gives actionable error", {
  ev <- fixture_event_object("heat35", "2020-01-02", "2020-01-02", 2020L)
  old <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = old), add = TRUE)
  Sys.setenv(PATH = "")
  expect_error(
    climaterisk_report(ev, format = "html", renderer = "quarto", output_file = tempfile(fileext = ".html")),
    "Quarto executable"
  )
})

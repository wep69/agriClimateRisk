test_that("bundled ZARC fixture is offline and schema complete", {
  z <- climaterisk_zarc(
    source="bundled",crop="MILHO_DEMO",uf="PB",
    municipality="MUNICIPIO_DEMO",soil_class="AD4",
    cycle_group="Grupo I",season="2026/2027"
  )
  expect_s3_class(z,"acr_zarc")
  expect_false(isTRUE(z$source_metadata$official))
  expect_identical(z$source_metadata$interpretation,"synthetic_schema_fixture_not_official_zarc_recommendation")
  expect_equal(nrow(z$zarc),1)
  expect_equal(nrow(z$long),36)
  expect_true(all(paste0("dec",1:36) %in% names(z$zarc)))
})

test_that("ZARC decendio mapping is calendar deterministic", {
  expect_equal(.acr_decendio_from_key(c("01-01","01-10","01-11","01-20","01-21","12-31")),
               c(1,1,2,2,3,36))
})

test_that("local-file and bundled parsers agree on the same fixture", {
  fp <- system.file("extdata","acr_demo_zarc.csv",package="agriClimateRisk")
  a <- climaterisk_zarc(source="bundled",crop="SOJA_DEMO",uf="GO",season="2026/2027")
  b <- climaterisk_zarc(source="file",path=fp,crop="SOJA_DEMO",uf="GO",season="2026/2027")
  expect_equal(a$zarc,b$zarc)
  expect_equal(a$long$risk_class_raw,b$long$risk_class_raw)
})

test_that("sowing comparison reports inclusion agreement without equivalence claim", {
  cand <- tibble::tibble(
    .site_id="A",
    sowing_key=c("10-05","05-05"),
    evaluable=TRUE,
    is_feasible=c(TRUE,FALSE)
  )
  sw <- structure(list(
    candidates=cand,
    crop_id="maize_demo",
    cultivar="demo",
    provenance=list(input_hash="fixture")
  ),class=c("acr_sowing","agriClimateRisk_result"))
  z <- climaterisk_zarc(
    source="bundled",crop="MILHO_DEMO",uf="PB",
    municipality="MUNICIPIO_DEMO",soil_class="AD4",
    cycle_group="Grupo I",season="2026/2027",compare=sw
  )
  expect_equal(z$comparison$decendio,c(28,13))
  expect_equal(z$comparison$zarc_listed,c(TRUE,FALSE))
  expect_true(all(z$comparison$window_inclusion_agreement))
  expect_match(z$agreement$interpretation,"not methodological equivalence")
  expect_false(z$official_reproduction)
})

test_that("comparison requires one fully filtered ZARC row", {
  cand <- tibble::tibble(.site_id="A",sowing_key="10-05",evaluable=TRUE,is_feasible=TRUE)
  sw <- structure(list(candidates=cand,provenance=list(input_hash="fixture")),
                  class=c("acr_sowing","agriClimateRisk_result"))
  expect_error(climaterisk_zarc(source="bundled",compare=sw),"exactly one")
})


test_that("ZARC file reader detects semicolon-delimited official-style files", {
  fp <- system.file("extdata","acr_demo_zarc.csv",package="agriClimateRisk")
  d <- utils::read.csv(fp,check.names=FALSE,stringsAsFactors=FALSE)
  tf <- tempfile(fileext=".csv")
  on.exit(unlink(tf),add=TRUE)
  utils::write.table(d,tf,sep=";",row.names=FALSE,col.names=TRUE,quote=TRUE,fileEncoding="UTF-8")
  z <- climaterisk_zarc(source="file",path=tf,crop="MILHO_DEMO",uf="PB",season="2026/2027")
  expect_equal(nrow(z$zarc),1)
  expect_equal(nrow(z$long),36)
})

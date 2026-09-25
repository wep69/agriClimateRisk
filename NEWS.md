# agriClimateRisk 1.0.0

## Consolidated scientific release

- Froze the public API at 4 S7 specification classes and 23 exported functions.
- Consolidated all scientific layers introduced from 0.1.0 through 0.9.0 without adding a new analysis family.
- Added API, S3-method, dataset, scenario, and release-lineage manifests for auditable release governance.
- Added final API-freeze tests and a release-validation vignette.
- Added portable local release-validation scripts for Linux/macOS and Windows.
- Added `inst/CITATION` and a consolidated vignette-organization guide.
- Strengthened static cross-checks among `DESCRIPTION`, `NAMESPACE`, R sources, Rd topics, examples, vignettes, datasets, scenarios, and release metadata.
- The source tree is a 1.0.0 release candidate until the final local runtime sequence completes successfully on the exact tarball produced by `R CMD build`.

## Scientific scope frozen at 1.0.0

The stable release preserves the distinction among climate indicators, hazard occurrence/severity, crop-stage vulnerability, empirical or ensemble probability, uncertainty, and agronomic decision outputs. External crop models, Python bias-adjustment tools, spatial engines, and document renderers remain optional integrations rather than mandatory runtime dependencies.

# agriClimateRisk 0.9.0

## Workflow orchestration

- Added `climaterisk_workflow()` and S3 `acr_workflow`.
- Executes selected public package layers while preserving intermediate objects.
- Added explicit dependency gates, warning capture, step timing, returned-object size, and runtime fingerprints.
- Added opt-in RDS caching keyed by plan hash, scientific settings, package version, and seed.
- Added optional sequential hazard batching with `chunk_size`.

## Reporting

- Added `climaterisk_report()` and S3 `acr_report`.
- Added renderer-free Markdown reporting.
- Added optional Quarto and R Markdown routes for HTML, PDF, and DOCX.
- Reporting never recomputes scientific analyses.
- Added explicit ZARC comparison disclaimer and scenario/forecast interpretation safeguards.
- Added English and Brazilian Portuguese report labels.

## Performance and spatial scaling

- Added optional chunked key matching for large `sf` joins.
- Chunking preserves exact matching semantics and does not interpolate or aggregate risk.

## Tests and documentation

- Added three agronomic examples for each new export.
- Added workflow/cache/report/chunking frozen validation scenarios.
- Added three long-form vignettes.
- Runtime R validation remains deferred to the final local validation cycle.


# agriClimateRisk 0.8.0

## Seasonal forecast and hindcast verification

- Added `climaterisk_forecast()` and S3 class `acr_forecast`.
- Added member-to-probability aggregation for binary crop- and stage-aware
  agroclimatic events.
- Added Brier Score, leave-one-out climatological Brier Skill Score, and the
  finite-ensemble fair Brier correction.
- Added exact discrete Brier reliability-resolution-uncertainty decomposition.
- Added reliability tables with fixed probability bins, sharpness, and Wilson
  intervals for observed event frequencies.
- Added ROC tables and AUC discrimination.
- Added diagnostic logistic calibration intercept and slope without automatic
  probability recalibration.
- Added decision-threshold diagnostics and optional relative economic value
  only when explicit cost and loss are supplied.
- Added deterministic offline fixtures `acr_demo_hindcast.csv` and
  `acr_demo_hindcast_obs.csv`.
- Added eight frozen known-truth scenarios and two verification vignettes.
- Extended `climaterisk_capabilities()` and `climaterisk_doctor()` with
  seasonal-hindcast verification capabilities and optional R/Python golden-test
  backends.
- Corrected an inherited development-data regeneration artifact in
  `data-raw/generate_demo_data.R` where literal newline escape sequences had
  been written into the 0.7.0 crop-model fixture block.
- Runtime R validation remains intentionally deferred to the final local
  validation cycle.

# agriClimateRisk 0.7.0

## Crop-model interoperability

- Activated `climaterisk_stage(method="external")` as Tier C crop-model phenology.
- Added auditable output adapters for Rwofost, APSIM, DSSAT, PCSE and AquaCrop, plus a canonical-table adapter.
- External adapters import already-generated outputs and never run, calibrate, or reimplement a crop model.
- Continuous development indices require explicit stage-interval maps.
- Categorical external stages require explicit mapping unless labels normalize directly to the `AcrCrop` stage vocabulary.
- Preserves external model, source, mapping, model version when detectable, input hash and selected daily states.
- Added optional APSIM `.db/.out` reading through `apsimx`, DSSAT native-output reading through `DSSAT`, and Python-object conversion through `reticulate`.
- Added five deterministic synthetic output-schema fixtures and two interoperability vignettes.
- Runtime R/crop-model validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.6.0

## Climate scenarios

- Added S7 `AcrScenarioSpec` and S3 `acr_scenario`.
- Added `climaterisk_scenario()` for matched reference-versus-future agroclimatic analysis.
- Supports fixed-date stage-aware hazard risk and sowing-window scenario modes.
- Preserves GCM/member/SSP metadata and member-level results.
- Added baseline, future, delta, ratio, ensemble spread and direction-agreement outputs.
- Added sowing-window dates retained, gained and lost, plus Jaccard overlap.
- Enabled `climaterisk_compare(metric="scenario_change")` for compatible scenario objects.

## Bias adjustment and calendars

- Added optional R `qmap` empirical quantile-mapping backend.
- Added optional Python `xsdba` backend through `reticulate`, with Quantile Delta Mapping as the default xsdba method.
- Bias adjustment remains opt-in; `none` is the default.
- Training must end before the future period; leakage is rejected.
- Independent adjusted variables are checked for physical consistency.
- Silent conversion of `360_day` calendars is prohibited.

## Uncertainty

- Activated `climaterisk_uncertainty(method="decompose")` for `acr_scenario`.
- Decomposition is source-wise: total sum-of-squares is partitioned into between-group and within-group components for each requested GCM/member/SSP factor.
- Fractions from different sources are explicitly not treated as additive when the design is correlated or nested.

## Data, tests and documentation

- Added deterministic `acr_demo_cmip.csv`.
- Added scenario, leakage, calendar, sowing-shift, ensemble-agreement and variance-decomposition truth scenarios.
- Added optional qmap and xsdba guarded tests.
- Added `v13-climate-scenarios.Rmd` and `v14-bias-adjustment-ensembles.Rmd`.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.5.0

## Spatial risk

- Added `climaterisk_map()` and S3 `acr_map`.
- Added direct point/vector spatialization through optional `sf`.
- Added regular native-grid construction through optional `terra`.
- Preserves lower and upper uncertainty fields when present.
- Added explicit coverage metadata and CRS provenance.
- Spatial interpolation and row-order assignment to arbitrary rasters are intentionally disabled in 0.5.0.

## ZARC interoperability

- Added `climaterisk_zarc()` and S3 `acr_zarc`.
- Implements the field structure documented by MAPA for Tábua de Risco, including crop, season, cycle, soil, municipality/geocode, management, climate, ordinance and `dec1` through `dec36`.
- Added offline, local-file and optional official-resource routes.
- Added filters for crop, UF, municipality, soil class, cycle group and season.
- Added `acr_sowing` comparison by calendar decendio.
- Agreement is defined only as planting-window inclusion agreement and is not treated as methodological equivalence.
- The bundled ZARC fixture is synthetic and explicitly non-official.

## Data, tests and documentation

- Added `acr_demo_spatial_risk.csv`.
- Added `acr_demo_zarc.csv`.
- Added `v11-spatial-risk.Rmd`.
- Added `v12-zarc-interoperability.Rmd`.
- Added spatial and ZARC known-truth scenarios and unit-test contracts.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.4.0

- Added native `climaterisk_compound()` for concurrent, sequential and conditional empirical compound hazards.
- Added `climaterisk_uncertainty()` with whole-exposure bootstrap, explicit Monte Carlo recomputation, and compatible ensemble spread.
- Added multivariate `disease_favorable` and `lodging_proxy` hazard families with explicit clauses and interpretation safeguards.
- Added canonical `leaf_wetness` and `wind_gust` weather variables.
- Added `acr_demo_disease_lodging.csv` with deterministic known-truth episodes.
- Added compound, multivariate-hazard and uncertainty validation scenarios.
- Copula fitting, variance decomposition and parallel uncertainty are intentionally not activated before dedicated local validation / later scenario metadata.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.3.0

## Crop-cycle completion

- Added `climaterisk_completion()` and S3 `acr_completion`.
- Separates thermal completion, maturity after an agronomic deadline, terminal-hazard failure, and right-censoring caused by the end of weather observations.
- Estimates completion probability using only valid historical exposures and Wilson or beta intervals.

## Sowing-window decision layer

- Added `climaterisk_sowing()` and S3 `acr_sowing`.
- Evaluates multiple candidate sowing dates against completion probability and individual stage-aware hazards.
- Added explicit hard constraints.
- Added separate evaluability and feasibility accounting, followed by Pareto dominance among feasible candidates.
- Added optional weighted utility only when the analyst supplies all weights explicitly; scaling is performed among already feasible candidates.
- Preserves stage-level hazard probability objects as supporting evidence.

## Cultivar and result comparison

- Added `climaterisk_compare()` and S3 `acr_comparison`.
- Supports descriptive comparison of completion probability, hazard risk, and sowing-window results.
- Audits hazard definitions before comparing risks that share the same hazard identifier.
- Window/Pareto comparisons additionally require the same sowing-date grid, hazard definitions, objective directions, and hard constraints.
- Does not fabricate paired inferential intervals when the required paired design information is unavailable.

## Data, documentation, and tests

- Added `acr_demo_cultivars.csv` with six deterministic synthetic cultivar profiles.
- Added `v07-sowing-windows-cycle-completion.Rmd`.
- Added three agronomic examples for each new export.
- Added known-truth tests for completion, censoring, Pareto recovery, constraints, explicit weighting, and cultivar comparison.
- Expanded the frozen validation scenario registry for the 0.3.0 decision layer.

## Validation policy

Runtime R validation remains deferred to the final local validation cycle. Static checks must not be interpreted as `R CMD check` success.

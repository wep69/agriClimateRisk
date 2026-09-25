# agriClimateRisk 1.0.0

`agriClimateRisk` is an R-first framework for **crop-stage-aware agroclimatic risk analysis**. The 1.0.0 source consolidates the complete 0.1.0-0.9.0 development line into one stable public API.

The package does not treat a climate index as crop risk. Its analysis chain is explicit:

```text
weather / climate
  -> quality control and indices
  -> crop/cultivar phenology
  -> hazard occurrence and severity
  -> stage vulnerability
  -> probability and uncertainty
  -> sowing/cultivar/spatial/scenario decision
```

## Stable public surface

Four S7 scientific specification classes are public:

```text
AcrCrop
AcrHazard
AcrPlan
AcrScenarioSpec
```

The 23 public functions are:

```r
climaterisk_weather()
climaterisk_qc()
climaterisk_crop()
climaterisk_hazard()
climaterisk_plan()
climaterisk_indices()
climaterisk_stage()
climaterisk_balance()
climaterisk_extremes()
climaterisk_probability()
climaterisk_completion()
climaterisk_sowing()
climaterisk_compare()
climaterisk_compound()
climaterisk_uncertainty()
climaterisk_map()
climaterisk_zarc()
climaterisk_scenario()
climaterisk_forecast()
climaterisk_workflow()
climaterisk_report()
climaterisk_capabilities()
climaterisk_doctor()
```

The API is frozen in `API_FREEZE_1.0.0.md` and machine-readable manifests under `inst/metadata/`.

## Scientific layers

Version 1.0.0 consolidates weather/QC; thermal and basic climate indices; internal and external crop phenology; FAO-56-style root-zone water balance; heat, frost, dry-spell, deficit, excess and harvest-rain hazards; multivariate disease-favorable and lodging-proxy rules; stage-aware historical probabilities; crop-cycle completion; sowing windows with hard constraints and Pareto dominance; cultivar/result comparison; concurrent/sequential compound events; bootstrap, Monte Carlo, ensemble and scenario uncertainty; `sf`/`terra` spatialization; ZARC import/comparison; climate-scenario ensembles with optional `qmap`/`xsdba`; crop-model output adapters; seasonal-hindcast verification; auditable workflows; validated cache keys; profiling; and reproducible reporting.

## Scientific safeguards

- Meteorological drought is not automatically root-zone crop stress.
- Disease-favorable weather is not disease incidence.
- Weather-based lodging is a proxy unless plant/soil mechanical information is available.
- ZARC comparison is not an official reproduction of ZARC methodology.
- Weighted sowing scores are not created unless the analyst supplies weights.
- Missing exposures are not silently coded as event-free.
- `360_day` calendars are not silently converted to Gregorian dates.
- Bias adjustment is opt-in and training/future leakage is rejected.
- Hindcast discrimination, reliability, probabilistic accuracy, and decision value remain separate outputs.

## Optional backends

The core remains R-only. Optional integrations include `chillR`, `SPEI`, `extRemes`, `sf`, `terra`, `qmap`, `apsimx`, `DSSAT`, `Rwofost`, `reticulate`, `verification`, Quarto/R Markdown, and Python tools such as `xsdba` or crop-model objects when explicitly used.

Use `climaterisk_capabilities()` and `climaterisk_doctor()` to inspect the local environment.

## Documentation

The package contains 23 long-form vignettes from foundations to release validation. Their intended sequence is documented in `VIGNETTE_ORGANIZATION.md`. Every exported function has three distinct agronomic example scripts under `inst/examples/`.

## 1.0.0 release status

This source tree is a **1.0.0 release candidate snapshot**. Static source validation is performed here, but runtime R validation is intentionally performed locally. The canonical distribution tarball must be created by:

```bash
R CMD build agriClimateRisk
```

and the exact resulting file must then pass:

```bash
R CMD check --as-cran agriClimateRisk_1.0.0.tar.gz
```

Do not validate one mutable directory and distribute another artifact. `LOCAL_VALIDATION.md` and the scripts in `tools/` describe the final release sequence and optional-backend matrix.

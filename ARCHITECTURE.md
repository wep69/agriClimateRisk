> **Historical document (banner added 2026-12-23, Fase 4).** This file
> records the 1.0.0 source snapshot, whose runtime validation had not
> run at the time ("NOT RUN" below) and which was never tagged or
> submitted to CRAN (the public repository still carries that
> snapshot; version 1.2.0 publication is pending its own gate).
> Statements below about a frozen/stable
> 1.0.0, static-audit PASS, example/vignette counts and hash seals
> describe that snapshot only and are superseded by
> `RELEASE_STATUS.md` (version 1.2.0, final version closed
> 2026-12-23, publication pending its own gate; Fases 1-4
> validated by execution) and by `NEWS.md` /
> `inst/REFERENCE_NOTES.md` in the installed package. Kept in the
> repository as history; excluded from the built tarball.

# agriClimateRisk 1.0.0 architecture

## Stable object-system boundary

S7 is used only for small scientific specifications:

```text
AcrCrop
AcrHazard
AcrPlan
AcrScenarioSpec
```

Data and analysis results remain S3 for interoperability with `data.frame`, `tibble`, `sf`, `terra`, climate ensembles, model outputs, and reporting systems.

## Consolidated scientific flow

```text
acr_weather
   |
   +-> acr_qc / acr_index
   |
   +-> AcrCrop -> acr_stage
   |                +-> thermal-time phenology
   |                +-> external crop-model phenology/states
   |
   +-> AcrHazard -> acr_event
   |                  +-> threshold/run hazards
   |                  +-> multivariate favorable/proxy hazards
   |                  +-> root-zone water-balance hazards
   |
   +-> acr_risk / acr_completion
   |
   +-> acr_sowing / acr_comparison
   |
   +-> acr_compound / acr_uncertainty
   |
   +-> acr_map / acr_zarc
   |
   +-> AcrScenarioSpec -> acr_scenario
   |
   +-> acr_forecast
   |
   +-> AcrPlan -> acr_workflow -> acr_report
```

## Scientific invariants

1. Indicators, hazards, vulnerability, probability, uncertainty, and decisions remain separately inspectable.
2. Crop phenology is dynamic by year/member and can come from internal thermal time or audited external-model states.
3. Root-zone water stress is computed from a crop/soil water balance rather than rainfall alone.
4. Sowing decisions apply hard constraints before Pareto analysis; weights are optional and explicit.
5. Compound-event analysis preserves component hazards and common valid exposure.
6. Scenario calculations preserve member/GCM/SSP metadata and bias-adjustment provenance.
7. Workflow caching is keyed to complete scientific semantics, not filenames.
8. Reporting consumes stored results and never recomputes the scientific analysis.

## API freeze

The 1.0.0 public API contains 4 S7 classes, 23 functions, and the S3 registrations listed in `inst/metadata/S3_METHOD_MANIFEST_1.0.0.csv`. Any post-1.0 breaking API change requires an explicit deprecation/migration policy and a versioned NEWS entry.

## Release boundary

The source snapshot can be statically audited without R. Canonical runtime validation occurs only after `R CMD build`, and `R CMD check --as-cran` must target that same immutable 1.0.0 tarball.

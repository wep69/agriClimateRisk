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

> The reference/backend audit with dated sources is now
> `inst/REFERENCE_NOTES.md` (inside the tarball).

# Reference and backend audit: agriClimateRisk 1.0.0

This release preserves the reviewed scientific/back-end boundaries from the pre-1.0 development line. Core installation requires only R plus `S7`, `cli`, `tibble`, and `vctrs`. All specialized climate, spatial, crop-model, forecast-verification, Python, and rendering engines remain optional.

## Core scientific references/backends represented in code

- FAO-56-style crop/root-zone water-balance calculations are implemented natively and must be runtime-checked against analytical fixtures.
- Chilling, drought-index and extreme-value backends remain optional (`chillR`, `SPEI`, `extRemes`).
- Spatial interoperability remains optional (`sf`, `terra`).
- Bias adjustment remains opt-in (`qmap` or Python `xsdba` through `reticulate`).
- Crop-model interoperability imports outputs from WOFOST/APSIM/DSSAT/PCSE/AquaCrop adapters without reimplementing those models.
- Forecast-verification golden comparisons may use `verification` and Python/xarray tools when available.

## Release policy

No external backend is promoted from optional to mandatory in 1.0.0. Runtime versions, availability and numerical agreement are recorded only during local validation; this source audit does not claim that any optional engine was executed here.

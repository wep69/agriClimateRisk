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

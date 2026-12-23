# Offline teaching data

All files in this directory are deterministic teaching/validation fixtures created for `agriClimateRisk`. They are not observational datasets and must not be used directly as agronomic recommendations.

- `acr_demo_tropical.csv`: three years of daily tropical weather with deterministic seasonality and rainfall.
- `acr_demo_frost.csv`: two years of daily subtropical weather with deliberately inserted cold/frost windows.
- `acr_demo_chill.csv`: 90 days of hourly synthetic winter air temperature and RH, reserved for later chilling validation.
- `acr_demo_grid.csv`: 4-site by 180-day spatial teaching grid for later spatial modules.
- `acr_demo_semiarid.csv`: four years of synthetic semi-arid weather with known heat and dry-spell features for 0.2.0 hazard examples.
- `acr_demo_cultivars.csv`: six synthetic contrasting annual-crop cultivar parameter sets for 0.3.0 cycle-completion, sowing-window, and comparison examples.

Generation algorithms are recorded in `data-raw/generate_demo_data.R` in the source repository.

- `acr_demo_disease_lodging.csv`: synthetic daily weather with temperature, relative humidity, leaf-wetness duration, wind, gust and precipitation. It contains frozen multivariate favorable/proxy episodes for 0.4.0 tests. It does not contain observed disease incidence or observed lodging.

- `acr_demo_spatial_risk.csv`: nine-cell regular-grid risk fixture with explicit lower and upper uncertainty bounds for spatial mapping tests.
- `acr_demo_zarc.csv`: schema-compatible synthetic fixture following the published MAPA ZARC Tábua de Risco field structure. It is not an official ZARC recommendation and uses demo crop, municipality, geocode, and ordinance identifiers.

## Climate-scenario fixture (introduced in the 0.6.0 line)

`acr_demo_cmip.csv` is a deterministic, synthetic scenario fixture. It contains
one reference series for 1991-1995 and four synthetic climate-model members,
each with a model-historical segment for 1991-1995 and a future segment for
2041-2045. The GCM/member/SSP labels are teaching identifiers, not real CMIP6
outputs. It is designed for scenario API, leakage, ensemble, and optional
bias-adjustment tests without network access.


## Crop-model schema fixtures (introduced in the 0.7.0 line)

The five `acr_demo_*_output.csv` files are deterministic, synthetic output-like
fixtures used only to test adapter schemas. They are not model simulations and
must not be interpreted as WOFOST/APSIM/DSSAT/PCSE/AquaCrop scientific outputs.
The adapters import already-generated output and never execute a crop model.

## Seasonal-hindcast fixtures (introduced in the 0.8.0 line)

- `acr_demo_hindcast.csv`: deterministic member-level binary hindcasts for three synthetic crop-stage hazards.
- `acr_demo_hindcast_obs.csv`: corresponding deterministic observed event outcomes.

They are validation fixtures only and do not represent an operational seasonal forecast system.

## Data policy

This directory ships **17 offline deterministic datasets/fixtures**
(counted 2026-12-23). Their historical row counts and SHA-256
hashes are recorded in `inst/metadata/DATA_MANIFEST.csv` in the
source repository (excluded from the built tarball as process
residue; the historical seal was computed over CRLF files, see
`RELEASE_STATUS.md`). No dataset in this directory is presented as
an agronomic recommendation, an observation, real CMIP6 output or
a crop-model simulation.

# agriClimateRisk 1.0.0 API freeze

The public API is frozen for the 1.0.0 release line. Breaking changes after 1.0.0 require an explicit deprecation or migration path.

`API_MANIFEST_1.0.0.csv` SHA-256: `842161a6d4a3faad87c6f084eefdb70835b930129dd72886ab21ec8836832eec`

## Public S7 classes

- `AcrCrop` (introduced 0.1.0)
- `AcrHazard` (introduced 0.2.0)
- `AcrPlan` (introduced 0.1.0)
- `AcrScenarioSpec` (introduced 0.6.0)

## Public functions

- `climaterisk_weather()` (introduced 0.1.0)
- `climaterisk_qc()` (introduced 0.1.0)
- `climaterisk_crop()` (introduced 0.1.0)
- `climaterisk_hazard()` (introduced 0.2.0)
- `climaterisk_plan()` (introduced 0.1.0)
- `climaterisk_indices()` (introduced 0.1.0)
- `climaterisk_stage()` (introduced 0.1.0)
- `climaterisk_balance()` (introduced 0.2.0)
- `climaterisk_extremes()` (introduced 0.2.0)
- `climaterisk_probability()` (introduced 0.2.0)
- `climaterisk_completion()` (introduced 0.3.0)
- `climaterisk_sowing()` (introduced 0.3.0)
- `climaterisk_compare()` (introduced 0.3.0)
- `climaterisk_capabilities()` (introduced 0.1.0)
- `climaterisk_doctor()` (introduced 0.1.0)
- `climaterisk_compound()` (introduced 0.4.0)
- `climaterisk_uncertainty()` (introduced 0.4.0)
- `climaterisk_map()` (introduced 0.5.0)
- `climaterisk_zarc()` (introduced 0.5.0)
- `climaterisk_scenario()` (introduced 0.6.0)
- `climaterisk_forecast()` (introduced 0.8.0)
- `climaterisk_workflow()` (introduced 0.9.0)
- `climaterisk_report()` (introduced 0.9.0)

## Compatibility policy

- Do not silently change scientific defaults or threshold semantics.
- Preserve documented minimum output schemas or version migrations.
- Keep optional backends optional unless a future major version explicitly changes policy.
- Record all deprecations and migrations in `NEWS.md`.
- Recompute and review the API manifest before every 1.x release.

# Vignette organization for agriClimateRisk 1.0.0

Recommended reading order follows the scientific workflow from data foundations to complete release validation.

1. `v00-overview.Rmd` - agriClimateRisk foundations and scientific separation
2. `v01-weather-qc-units.Rmd` - Weather, units, provenance, and non-destructive quality control
3. `v02-crop-profiles-phenology.Rmd` - Validated crop profiles and thermal-time phenology
4. `v03-thermal-basic-indices.Rmd` - Growing degree days and basic weather indices
5. `v04-water-balance-dry-spells.Rmd` - Root-zone water balance and dry spells
6. `v05-heat-cold-extremes.Rmd` - Heat, frost and threshold events
7. `v06-stage-specific-risk.Rmd` - Stage-specific historical agroclimatic risk
8. `v07-sowing-windows-cycle-completion.Rmd` - Sowing windows, cycle completion, and cultivar decisions
9. `v08-compound-events.Rmd` - Compound and Sequential Agroclimatic Hazards
10. `v09-disease-lodging.Rmd` - Disease-Favorable Weather and Lodging Proxies
11. `v10-uncertainty.Rmd` - Uncertainty Propagation
12. `v11-spatial-risk.Rmd` - Spatial agroclimatic risk
13. `v12-zarc-interoperability.Rmd` - ZARC interoperability and planting-window comparison
14. `v13-climate-scenarios.Rmd` - Climate scenarios and stage-aware agroclimatic risk
15. `v14-bias-adjustment-ensembles.Rmd` - Bias adjustment, ensembles, and uncertainty in climate-risk scenarios
16. `v15-crop-model-interoperability.Rmd` - Crop-model interoperability
17. `v16-external-phenology-adapters.Rmd` - External phenology adapters: WOFOST, APSIM, DSSAT, PCSE and AquaCrop
18. `v17-seasonal-hindcasts.Rmd` - Seasonal hindcasts for stage-aware agroclimatic risk
19. `v18-probabilistic-verification.Rmd` - Probabilistic verification, reliability, discrimination, and decision value
20. `v19-auditable-workflows.Rmd` - Auditable workflows and validated caching
21. `v20-reproducible-reporting.Rmd` - Reproducible technical reporting
22. `v21-performance-provenance.Rmd` - Performance, provenance, and scaling

The final release vignette `v22-release-validation.Rmd` documents API freeze, manifests, and the local runtime release gate.

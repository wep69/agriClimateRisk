# agriClimateRisk 1.0.0: consolidated scientific position

`agriClimateRisk` is positioned as an **integration and decision layer** rather than as a general catalogue of climate indices or a replacement for crop-simulation models. Its contribution is the consistent translation of weather/climate information into crop-, cultivar-, stage-, sowing-, spatial-, scenario-, and forecast-aware risk objects with explicit provenance and uncertainty.

The 1.0.0 release consolidates the complete pre-1.0 line:

- weather standardization, units, QC and basic indices;
- crop/cultivar specifications and dynamic phenology;
- root-zone water balance and stage-aware hazards;
- historical probabilities, completion and sowing windows;
- compound/sequential events and uncertainty;
- spatial risk and ZARC interoperability;
- climate scenarios and optional bias adjustment;
- crop-model output adapters;
- seasonal-hindcast verification;
- auditable workflows, caching, profiling and reporting.

The package retains important boundaries: favorable disease weather is not disease incidence; weather-based lodging is not automatically mechanical lodging probability; ZARC agreement is not official ZARC reproduction; and forecast skill is not automatically agronomic decision value.

The remaining release gate is runtime validation of the exact 1.0.0 tarball in the user's local R environments. No new scientific module is required for 1.0.0.

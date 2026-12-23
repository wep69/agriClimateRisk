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

> Positioning against comparable packages, with dated sources, is now
> in `inst/REFERENCE_NOTES.md` (inside the tarball); this file named
> no comparable package and should not be cited for positioning.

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

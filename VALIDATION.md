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

# Validation status: agriClimateRisk 1.0.0

## Static release-candidate state

Static source audit: **PASS** on 2026-08-31.

The 1.0.0 static gate cross-checked package version, frozen API, S3 registrations, source definitions, Rd topics, three-example coverage, vignette inventory, dataset hashes, the 70-scenario validation registry, citation, build metadata, local-release scripts, delimiter/string balance, and absence of temporary markers.

Static validation does not substitute for execution in R.

## Runtime state

- R parsing: **NOT RUN in this environment**
- testthat: **NOT RUN**
- known-truth numerical execution: **NOT RUN**
- optional backend tests: **NOT RUN**
- vignette rendering: **NOT RUN**
- R CMD build: **NOT RUN**
- R CMD check --as-cran: **NOT RUN**

These runtime gates are intentionally deferred to the final local release sequence in `LOCAL_VALIDATION.md`. The production-final artifact must be the same immutable tarball produced by `R CMD build` and then checked with `R CMD check --as-cran`.

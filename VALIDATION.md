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

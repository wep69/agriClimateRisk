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

# Static audit: agriClimateRisk 1.0.0

**Date:** 2026-08-31  
**Scope:** source release candidate only  
**Result:** **PASS**

## Gates checked

- Package identity and version: `agriClimateRisk` 1.0.0.
- Frozen public API: 4 S7 classes and 23 public functions.
- API manifest: 27 rows, exactly matching `NAMESPACE` exports.
- API manifest SHA-256: `842161a6d4a3faad87c6f084eefdb70835b930129dd72886ab21ec8836832eec`.
- S3 registry: 53 registered methods matched to implementations.
- Public function source signatures matched the frozen manifest.
- Rd aliases and source-file mappings checked for all public API symbols.
- Example coverage: 23 scripts with exactly three agronomic examples each, 69 examples total.
- R source files: 28.
- Test/helper R files: 29.
- Rd topics: 28.
- Vignettes: 23, all represented in `VIGNETTE_ORGANIZATION.md`.
- Datasets/fixtures: 17, with row counts and SHA-256 checked against `DATA_MANIFEST.csv`.
- Validation scenarios: 70, including the ten 1.0.0 release gates.
- Release lineage: 0.1.0 through 1.0.0 in order.
- `inst/CITATION`, release scripts and canonical-tarball policy checked.
- Parent 0.9.0 ZIP SHA-256 reverified as `bb474c72420ba28a23e9ad2989a497b878a5f1ea4f038d8db6e03c248d037cac`.
- Lightweight R delimiter/string scan passed.
- Rd literal-newline artifact scan passed.
- Temporary markers in source/manual/vignettes absent.

## Runtime validation status

The following were **not run** because R/Rscript are unavailable in this environment:

- R parse/load;
- `testthat`;
- numerical known-truth/golden tests;
- optional backend tests;
- vignette rendering;
- `R CMD build`;
- `R CMD check --as-cran`.

The release candidate must not be described as production-final until the local workflow in `LOCAL_VALIDATION.md` completes successfully on the canonical tarball.

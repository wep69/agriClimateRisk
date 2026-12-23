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

# agriClimateRisk 1.0.0 release checklist

## Completed in the source release candidate

- [x] DESCRIPTION version set to 1.0.0
- [x] Public API frozen
- [x] API and S3 manifests generated
- [x] 17 dataset hashes retained and checked statically
- [x] 70-scenario cumulative validation registry generated
- [x] Three agronomic examples retained for all 23 functions
- [x] 23-vignette inventory consolidated
- [x] Final release-validation vignette added
- [x] Citation artifact added
- [x] Local release-validation scripts added
- [x] Static source audit executed with PASS
- [x] Parent 0.9.0 SHA-256 reverified
- [x] Release-candidate source prepared for cryptographic sealing

## Mandatory local gates before declaring the tarball production-final

- [ ] Parse all R source files in R
- [ ] Run all testthat tests
- [ ] Execute known-truth/golden tests
- [ ] Render all vignettes
- [ ] Validate intended optional-backend matrix
- [ ] Run `R CMD build`
- [ ] Run `R CMD check --as-cran` on the exact resulting tarball
- [ ] Resolve all ERROR/WARNING and review NOTES
- [ ] Archive check logs, session information and SHA-256

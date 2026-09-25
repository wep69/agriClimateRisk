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

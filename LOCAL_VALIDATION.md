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

# Final local validation for agriClimateRisk 1.0.0

The source tree is complete, but the canonical 1.0.0 release is accepted only after runtime validation on the exact tarball created by `R CMD build`.

## Prerequisites

Required core packages: `S7`, `cli`, `tibble`, `vctrs`, `testthat`, `knitr`, `rmarkdown`. On R 4.3/4.4, install `digest` so the helper can record SHA-256; R 4.5+ provides `tools::sha256sum()`. Install optional backends only when you intend to validate them.

## Recommended one-command core gate

From the extracted source directory:

```bash
Rscript tools/final_release_validate.R .
```

Windows PowerShell:

```powershell
.\tools\final_release_validate.ps1 -Root .
```

Linux/macOS:

```bash
./tools/final_release_validate.sh .
```

The script parses every file under `R/`, runs all `testthat` tests, builds `agriClimateRisk_1.0.0.tar.gz`, runs `R CMD check --as-cran` on that exact tarball, calculates its SHA-256, and writes a local validation record.

## Mandatory manual review after the core gate

1. Read the complete `00check.log`; accept **0 ERROR, 0 WARNING**. Review every NOTE rather than ignoring it automatically.
2. Render the complete vignette set in the intended release environment.
3. Verify `utils::citation("agriClimateRisk")`.
4. Run `climaterisk_doctor()` in the core environment.
5. Confirm the API against `inst/metadata/API_MANIFEST_1.0.0.csv`.
6. Archive the exact tarball SHA-256 and the complete check directory.

## Optional-backend matrix

Validate separately when available: `chillR`; `SPEI`; `extRemes`; `sf`; `terra`; `qmap`; `reticulate` + `xsdba`; `Rwofost`; `apsimx`; `DSSAT`; Python PCSE/AquaCrop objects; `verification`; Quarto; R Markdown; and PDF rendering.

Optional backend failure must never be hidden by the core tests. Record package/tool versions and skip reasons.

## Canonical artifact rule

Do not run `R CMD check` on a source directory and then distribute a separately built tarball. The checked and archived file must be the same immutable `agriClimateRisk_1.0.0.tar.gz` produced by the successful build.

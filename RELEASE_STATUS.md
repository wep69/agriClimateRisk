# agriClimateRisk release status

Status date: 2026-12-23. Current version: **1.2.0 (final version
closed 2026-12-23; ready, awaiting the publication gate)**.

Version 1.2.0 consolidates Fases 1-4 and the post-verification
adjustments (development line 1.0.0.9001-1.2.0.9005, retained in
NEWS as history). The README approved by Walter on 2026-12-23 is
the package `README.md`, regenerated against this exact version
(figures in `man/figures/`). Version 1.2.0 has not been published,
pushed, tagged or released (the public repository still carries
the earlier 1.0.0 snapshot, verified by public read on
2026-12-23: 1 commit, no tags, no releases); no infographics, no CRAN submission, CI
untouched. Each of those remains a separate approval gate.

This file is the single current-status document for the source
tree. The older process documents in this directory
(`IMPLEMENTATION_SPEC.md`, `IMPLEMENTATION_STATUS_1.0.0.md`,
`STATIC_AUDIT_1.0.0.md`, `VALIDATION.md`, `LOCAL_VALIDATION.md`,
`RELEASE_CHECKLIST_1.0.0.md`, `API_FREEZE_1.0.0.md`,
`REFERENCE_AUDIT_1.0.0.md`, `STATE_OF_THE_ART.md`,
`ARCHITECTURE.md`, `VIGNETTE_ORGANIZATION.md`,
`SNAPSHOT_MANIFEST.sha256`, `inst/metadata/`, `inst/validation/`)
are historical records of the 1.0.0 source snapshot. Each of the 11
historical `.md` documents carries a dated banner pointing here;
`SNAPSHOT_MANIFEST.sha256` (a hash manifest) and the
`inst/metadata/` / `inst/validation/` registries are retained
as-is without a banner, since prepending one would alter the
historical records themselves. They are kept in the repository and
excluded from the built tarball by `.Rbuildignore`; the installed
user receives `NEWS.md` and `inst/REFERENCE_NOTES.md` instead.

## What is true now

- The 1.0.0 snapshot was a **release candidate whose runtime
  validation had not run** ("NOT RUN" in its own documents), with a
  static audit as its only gate and a hash seal that did not verify
  on an LF copy (17/182 hashes differed by CRLF->LF alone). It was
  never tagged or submitted to CRAN (the public repository still
  carries that snapshot), and the "stable
  1.0.0" wording in that snapshot's README is superseded by this
  file. The README approved on 2026-12-23 replaced the snapshot README
  in version 1.2.0 (regenerated against the final version).
- An independent evaluation (2026-12-23, effort-maximum multi-agent
  review plus deep research) found the deterministic core sound but
  the uncertainty layer silently broken in eight places, with no
  interpretation figures and non-executable documentation. The
  verdict was: not fit as 1.0.0, do not discard, fix uncertainty
  first, no cosmetic 1.0.1.
- **Fase 1 (1.0.0.9001/9002)** corrected the eight blockers with
  known-truth regression tests and before/after simulations
  (ensemble member summary, per-stage bootstrap estimand with
  year-cluster pairing, Wilson intervals with measured exact
  coverage, honest exposure denominator, corrected variance
  decomposition, compound dependence inference, native per-site
  GEV return levels with profile intervals, MC-SE everywhere).
- **Fase 2 (1.1.0.9001/9002)** added the interpretation layer:
  `climaterisk_table()`, base-graphics `plot()` methods that always
  draw stored uncertainty labelled by kind, and a report that never
  truncates tables silently.
- **Fase 3 (1.2.0.9001/9002)** added the Bayesian/new-techniques
  layer: beta-binomial partial pooling, optional `brms`
  hierarchical logistic models, non-stationary GEV, POT/GPD,
  copula dependence, conformal calibration, Hawkins-Sutton
  partition and storylines, guard-railed bias adjustment, each
  with measured calibration and declared undercoverage where
  simulation shows it.
- **Fase 4 (1.2.0.9003; post-verification adjustments
  1.2.0.9004/9005)** reconciles documentation
  and release process with that validated reality: this status
  file and historical banners, process residue excluded from the
  tarball, every help page with executable examples, see-also and
  references (audited against the code by script, zero
  divergences), executable orphan examples for all 33 exported
  functions, dynamic `inst/CITATION` (in the tarball) plus `CITATION.cff`
  (repository root, excluded from the tarball) declaring
  the version/date and publication-pending status, positioning against comparable
  packages with dated sources in `inst/REFERENCE_NOTES.md`
  (inside the tarball), a `_pkgdown.yml` reference index covering
  all 37 exports (no site is claimed to be live), vignettes with
  executed examples with no `eval = FALSE`/`\dontrun` remaining
  (optional-backend chunks guarded with declared skips), and a
  consolidated NEWS with breaking changes
  first.
- **Post-verification adjustment (1.2.0.9004).** The independent
  blind verification of 1.2.0.9003 approved it with no material
  contestations and four minor ones, fixed here without API or
  runtime change: a cli-width-sensitive test expectation now
  matches across whitespace (the suite passes outside `R CMD
  check` at the default width 80 as well as inside it); the
  empirical-Bayes HDI coverage under strong heterogeneity is
  stated exactly as 0.9175 (1101/1200 stratum intervals, Fase 3
  calibration) in both `inst/REFERENCE_NOTES.md` and the proposed
  README, resolving a 0.917/0.918 rounding tie; and the banner
  statement above now distinguishes the 11 bannered `.md`
  documents from the unbannered hash manifest and registries.
  The calibration numbers were reconciled against the Fase 1/3
  calibration CSVs, not re-simulated. This adjustment itself has
  not had a separate blind verification.
- **Final version 1.2.0 (2026-12-23).** Closed from the validated
  1.2.0.9005 tree with the approved README applied and regenerated
  against 1.2.0 (examples re-executed, each proven standalone in a
  clean R session), NEWS consolidated with breaking changes first,
  CITATION.cff / inst/CITATION final without DOI/URL claims, and
  the exact tarball validated (build, SHA-256, full test suite and
  `R CMD check --as-cran --no-manual` on VM and, with Suggests, on
  Walter's PC; numbers in the 1.2.0 release report). Ready and
  awaiting the publication gate; not published yet.
- Exports: 37 (4 S7 specification classes + 33 functions). The
  Fase 1-3 API is preserved in Fase 4; Fase 4 changes are
  documentation, metadata and error-message wording (stale
  "version 0.x.0" phrasing removed), plus the declared
  `stats`/`tools`/`utils` Imports that the code already used.

## What is not claimed

- Version 1.2.0 not published/pushed to GitHub (public repo still
  carries the 1.0.0 snapshot), not tagged, no release, no
  infographics,
  no CRAN submission, no CI. Each is a separate approval gate.
- No DOI and no canonical repository URL are claimed in
  `DESCRIPTION`, `inst/CITATION` or `CITATION.cff` until the
  publication gate creates them; adding a URL that does not resolve
  would be a false statement.
- No pkgdown site is live. `_pkgdown.yml` is configuration only,
  validated programmatically (index coverage), until a site gate
  is approved.
- The bundled ZARC fixture and all `inst/extdata` files are
  synthetic teaching fixtures, not official recommendations or
  observations.
- Optional backends are exercised only where the validation report
  says so; `climaterisk_capabilities()` distinguishes implemented,
  optional and pending-local-validation features. Registry-only
  Suggests entries are not called at runtime.
- Measured calibration is reported where it falls short of nominal
  (GEV profile intervals, POT intervals, empirical-Bayes HDI under
  strong heterogeneity, conformal under drift, CDF-t signal
  preservation). See NEWS and `inst/REFERENCE_NOTES.md`.

## Remaining gates (in order, each separate)

1. Independent blind verification of Fase 4: done for 1.2.0.9003
   (approved, four minor contestations fixed in 1.2.0.9004; the
   brms fix in 1.2.0.9005 and this 1.2.0 closure were validated by
   execution on VM and PC, not by a second blind verification).
2. **Publication gate (next, pending Walter's approval):** push
   the 1.2.0 source snapshot to the existing public GitHub
   repository (still on the 1.0.0 snapshot)
   (see the publication plan in the 1.2.0 release folder); only
   then do `URL`/`BugReports`, the README installation commands
   and any pkgdown site become true statements. Until then the
   README declares that installation will deliver 1.2.0 only after
   this gate pushes it (until then it would install the old
   1.0.0 snapshot).
3. Tag and release (v1.2.0) with the exact validated tarball
   attached -- separate gate after publication.
4. Infographics/cheatsheet, if wanted -- separate gate.
5. CRAN submission, if ever wanted (Suggests count and example
   runtime would need a dedicated pass) -- separate gate.
6. CI, only by explicit decision for this package -- separate
   gate; untouched so far.

## Historical seal note

`SNAPSHOT_MANIFEST.sha256` and the hashes quoted in the 1.0.0
documents were computed over CRLF files; on an LF checkout they do
not verify (content identical, seal fragile). `.gitattributes`
now pins `eol=lf` for text files so future seals are stable. The
manifest is retained as a historical record, not as a current
integrity claim; current tarballs carry their own SHA-256 in the
phase reports.

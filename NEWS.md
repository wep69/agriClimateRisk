# agriClimateRisk 1.2.0 (2026-12-23)

Final version closed on 2026-12-23, consolidating Fases 1-4 and
the post-verification adjustments (development entries 1.0.0.9001
to 1.2.0.9005 below are retained as history). Publication is
pending its own approval gate: not published, not tagged, no
release, no infographics, no CRAN submission and no CI change as
of this version. The README approved on 2026-12-23 is now the
package `README.md`, regenerated against this exact version with
figures in `man/figures/`; its installation commands will
install 1.2.0 only after the publication gate pushes this
version (the public repository still carries the earlier 1.0.0
snapshot).

## Breaking / declared changes (vs the 1.0.0 snapshot)

- **Uncertainty layer corrected (Fase 1).** Ensemble member
  summary, per-stage bootstrap estimand with year-cluster pairing,
  Wilson intervals with measured exact coverage, honest exposure
  denominator (`n_invalid` never counted as event-free), corrected
  variance decomposition, compound dependence inference, native
  per-site GEV return levels with profile intervals, and MC-SE
  reported everywhere. Results computed with the 1.0.0 snapshot's
  uncertainty outputs are not comparable.
- **Interpretation layer (Fase 2).** `climaterisk_table()` and
  base-graphics `plot()` methods that always draw the stored
  uncertainty labelled by kind; reports never truncate tables
  silently.
- **Bayesian / new-techniques layer (Fase 3).** Beta-binomial
  partial pooling (`climaterisk_bayes_risk()`), optional `brms`
  hierarchical logistic models, non-stationary GEV, POT/GPD,
  copula dependence, conformal calibration, Hawkins-Sutton
  partition and storylines, and guard-railed bias adjustment,
  each with measured calibration and declared undercoverage where
  simulation shows it (see `inst/REFERENCE_NOTES.md`).
- **Documentation and release process (Fase 4).** Process residue
  excluded from the tarball (kept in the source repository with
  historical banners); every help page has executable examples,
  see-also and references; one executable example script per
  exported function in `inst/examples/`; dynamic `inst/CITATION`
  and `CITATION.cff` without DOI/URL claims; vignettes execute
  all their chunks (no `eval = FALSE` remains; optional-backend
  chunks are guarded with declared skip messages, and the
  recursive build/check gate is printed, never invoked, inside
  the vignette).
  Code that read `inst/metadata/` or `inst/validation/` from an
  installed package will no longer find them.
- **Error-message wording and declared Imports.** Stale
  "in version 0.x.0" phrasing was removed (code matching those
  exact strings must update); `stats`, `tools` and `utils` are
  declared in Imports (no new external dependency).
- **No non-executed examples remain.** The three vignette
  chunks previously declared `eval = FALSE` (Python xsdba
  route, spatial chunked join, recursive build/check gate) and
  the `\dontrun` brms help example were converted to executed,
  guarded code: optional backends print a declared skip message
  when absent, the spatial join runs on synthetic teaching
  geometry and asserts chunked/unchunked identity, the
  build/check commands are printed as text (running them inside
  the vignette build would be recursive), and the brms fit runs
  only on explicit opt-in (`ACR_RUN_BRMS_EXAMPLE=true`) because
  it compiles Stan models and takes minutes. No API or
  numerical change.
- **brms family fix.** `climaterisk_bayes_brms()` now uses
  `stats::binomial()` (brms does not export `binomial()`), with a
  static regression test that fails even without brms installed.

Exports: 37 (4 S7 specification classes + 33 functions). The
1.0.0 snapshot is what the public repository still carries;
entries below calling it a
release candidate describe that historical snapshot and are
superseded by this entry and `inst/REFERENCE_NOTES.md`.

# agriClimateRisk 1.2.0.9005 (development, brms bug fix; 2026-12-23)

Bug fix found by PC validation of 1.2.0.9004 with all Suggests
present. Still a development version: not published, not tagged,
no release, no infographics, no CRAN submission, no CI change, and
the package README is intentionally untouched pending its own
approval gate. No new exports and no changed signatures.

- **`climaterisk_bayes_brms()` family fixed.** It called
  `brms::binomial()`, which brms does not export, so the function
  errored before sampling whenever brms was installed; where brms
  was absent only the instructive error was exercised, which is
  why the VM suite passed. The family is now `stats::binomial()`
  (brms accepts a stats family object). A static regression test
  on the deparsed function body fails even without brms installed,
  and the existing end-to-end test covers the brms-present path.

# agriClimateRisk 1.2.0.9004 (development, Fase 4 post-verification; 2026-12-23)

Fixes from the independent blind verification of 1.2.0.9003
(approved, no material contestations; four minor ones). Still a
development version: not published, not tagged, no release, no
infographics, no CRAN submission, no CI change, and the package
README is intentionally untouched pending its own approval gate.
No new exports, no changed signatures and no runtime change.

- **Width-robust test expectation.** The Fase 1 regression test
  for the `backend = "extRemes"` error matched the literal string
  `"native per-site GEV"`, which `cli` wraps between "native" and
  "per-site" at console width 80, so the suite failed one
  expectation when run outside `R CMD check` at the default width
  (it passed inside the check). The pattern now matches across
  any whitespace (`"native[[:space:]]+per-site[[:space:]]+GEV"`),
  and the suite passes outside the check as well.
- **HDI coverage stated exactly.** Empirical-Bayes HDI coverage
  under strong stratum heterogeneity is 0.9175 in the Fase 3
  calibration (1101 of 1200 stratum intervals), a rounding tie at
  three decimals that appeared as 0.917 in the proposed README
  (generated) and 0.918 in `inst/REFERENCE_NOTES.md`. Both now
  state the exact 0.9175. The other calibration numbers were
  reconciled against the Fase 1/3 calibration CSVs; the
  simulations were not re-run for this adjustment.
- **Banner statement corrected.** `RELEASE_STATUS.md` said every
  historical document carries a dated banner; in fact the 11
  historical `.md` documents do, while `SNAPSHOT_MANIFEST.sha256`
  and the `inst/metadata/` / `inst/validation/` registries are
  retained as-is without one (prepending a banner would alter
  the historical records). The statement now says so. The 9003
  entry below keeps its original wording as history.
- Version bumped to 1.2.0.9004 in `DESCRIPTION`, `CITATION.cff`,
  `inst/REFERENCE_NOTES.md`, the historical banners and the
  API-freeze test; the proposed README (outside the package) was
  regenerated against this version.

# agriClimateRisk 1.2.0.9003 (development, Fase 4: documentation and release process; 2026-12-23)

Documentation/release reconciliation with the validated Fase 1-3
reality. Still a development version: not published, not tagged, no
release, no infographics, no CRAN submission, no CI change, and the
package README is intentionally untouched pending its own approval
gate (a proposed replacement is prepared outside the package). The
Fase 1-3 API is preserved (37 exports: 4 S7 classes + 33
functions); there are no new exports and no changed signatures.

## Breaking / declared changes first

- **Process residue leaves the tarball.** The historical 1.0.0
  process documents, `inst/metadata/` manifests, `inst/validation/`
  registries and `tools/` release scripts are kept in the source
  repository (each root document now carries a dated historical
  banner) and excluded from the built tarball by `.Rbuildignore`.
  Installed users receive `NEWS.md` and the new
  `inst/REFERENCE_NOTES.md` instead. Code that read
  `inst/metadata/` or `inst/validation/` from an installed package
  will no longer find them; nothing in the package runtime did.
  The one test golden file that lived in `inst/validation/` moved
  to `tests/testthat/` unchanged.
- **Error-message wording.** Stale "in version 0.x.0" phrasing was
  removed from error messages and help pages; messages now describe
  current behaviour. Code matching those exact strings must update.
- **`stats`, `tools` and `utils` are now declared in Imports.**
  They are base/recommended packages the code already used; no new
  external dependency is introduced.
- **Historical statements superseded.** Entries below that call
  1.0.0 a release candidate with runtime validation deferred, count
  "69 examples" (9 of which were comment-only), or call vignettes
  "long-form" describe the historical snapshot. They are retained
  as history and superseded by this entry, `RELEASE_STATUS.md` in
  the source repository and `inst/REFERENCE_NOTES.md` in the
  tarball. The 1.0.0 snapshot was never published.

## Documentation

- Every one of the 39 help pages now has executable `\examples`,
  `\seealso` and `\references`; the S7 class pages gained
  `\usage`/`\arguments` for their properties; line width is
  audited. A script audits Rd against the code (usage and
  documented arguments vs real formals, alias coverage of all 37
  exports, example/seealso/references coverage, orphan examples):
  zero divergences. The same tags are mirrored in the roxygen
  source so regenerating Rd does not lose them.
- One executable example script per exported function is installed
  under `inst/examples/` (33 scripts, each starting with
  `library(agriClimateRisk)` and executed standalone in Fase 4).
  The formerly comment-only compound, uncertainty and scenario
  scripts now run; nine Fase 3 scripts were added; optional-backend
  scripts guard and declare their skip.
- Vignettes v00-v23 execute their examples at build time (88
  chunks). Exactly three chunks remain `eval = FALSE`, each
  declared in the surrounding prose with its reason: the Python
  xsdba route (v14), a spatial join needing the analyst's own
  geometry plus `sf` (v21), and the recursive build/check gate
  (v22). Historical "Version 0.x.0 ..." framing was replaced by
  current-behaviour prose, and v22 now states the release status
  honestly instead of consolidating a frozen 1.0.0.
- `inst/CITATION` is dynamic: it reads the installed version/date
  and declares the development status, with ORCIDs; `CITATION.cff`
  (repository root, excluded from the tarball like `_pkgdown.yml`)
  carries the same version/date. No DOI or canonical URL is
  claimed until the publication gate creates them, so
  `DESCRIPTION` still has no `URL`/`BugReports`.
- `_pkgdown.yml` (repository only, excluded from the tarball)
  indexes all 37 exports exactly once plus the package and plot
  pages, and all 24 vignettes as articles; validated
  programmatically. No pkgdown site is live and none is claimed.
- `inst/REFERENCE_NOTES.md` (inside the tarball) positions the
  package against comparable R packages checked 2026-12-23
  (climdex.pcic, extRemes, SPEI, ClimClass, chillR, agroclim,
  climatrends, CSIndicators, apsimx/DSSAT, verification family,
  VineCopula, qmap, sf/terra, brms), states the ZARC/Embrapa
  boundary without a primacy claim, lists dated method sources,
  summarizes measured calibration including undercoverage, and
  distinguishes exercised optional backends from registry-only
  Suggests entries.
- `.gitattributes` pins `eol=lf` so future hash seals do not break
  on CRLF->LF conversion, as the historical 1.0.0 seal did.

## Consolidated Fase 1-4 summary

- Fase 1 (1.0.0.9001/9002): eight uncertainty blockers corrected
  with known-truth tests and measured coverage; breaking changes
  declared in those entries below.
- Fase 2 (1.1.0.9001/9002): interpretation tables and plots that
  always draw stored uncertainty labelled by kind; report without
  silent truncation.
- Fase 3 (1.2.0.9001/9002): Bayesian/new-techniques layer with
  measured calibration and declared limits.
- Fase 4 (this entry): documentation and release process
  reconciled with that reality; remaining gates (independent
  verification, README/publication, tag/release, infographics,
  CRAN, CI) are separate decisions, none asserted here.

# agriClimateRisk 1.2.0.9002 (development, Fase 3 post-verification)

Fixes from the independent blind verification of 1.2.0.9001 (approved, no
material contestations; five minor ones). Still a development version: not
published, not tagged, README untouched, no CRAN/CI changes, no new
dependency, Fase 1-3 API preserved (additive qualified labels only, plus the
storyline column removal declared below).

- **Table reading coherent with the ROPE.** `climaterisk_table()` for an
  `acr_bayes` object now uses the object's three-way Bayes-vs-ROPE reading
  (`above_rope` / `below_rope` / `inconclusive_vs_rope`) as `reading_rule`,
  read against the ROPE around the reference threshold. It no longer says
  "interval entirely above/below the reference" against the point threshold
  when the Bayes reading is inconclusive (verifier example: 460/2000,
  threshold 0.20, ROPE +/-0.02, HDI above 0.20 but overlapping the ROPE).
  A supplied `threshold` recentres the ROPE (same stored `rope_delta`) for
  the reading; stored `P(p > threshold)` / `P(ROPE)` / `pd` in `n_detail`
  are labelled as stored quantities. `@param x` now lists `acr_bayes`.
- **Partition with non-positive component sum declares undefined fractions.**
  When the Hawkins-Sutton components sum to <= 0 (degenerate design, e.g. a
  pure interaction checkerboard), fractions are `NA` with
  `status = "fraction_undefined_nonpositive_component_sum"` (appended to any
  component status) and a warning, instead of `NA` fractions under `"ok"`.
- **Storylines: no probability column at all (declared decision).** The
  all-`NA` `probability_attributed` marker column was removed from
  `climaterisk_storylines()` output (and from the plot's invisible data), so
  the output is literally without a probability column as scoped;
  `mode = "storyline_conditional_no_probability"` on every row carries the
  declaration, and probability/weight input is still refused.
- **CDF-t label qualified as partial preservation.** CDF-t does not preserve
  the signal totally: in the verified location-scale case (mean signal +3)
  its adjusted mean signal is about 2.56 (~85%, the theoretical value of the
  CDF-t definition there; estimator unchanged). New qualified
  `settings$trend_preservation` / `diagnostics$trend_preservation`
  (`"cdft_partial_signal_preservation_measured_in_signal"`, QDM/QM labels
  likewise) plus a measured preservation note; the legacy logical
  `trend_preserving` is kept for compatibility and must be read with the
  qualified label and the measured `$signal` preservation ratio/distortion.
- **Sensitivity draws declared as common random numbers.** Prior-sensitivity
  draws in `climaterisk_bayes_risk()` reuse the same seed per prior; now
  declared in the documentation.

# agriClimateRisk 1.2.0.9001 (development, Fase 3: Bayesian layer + new techniques)

Built on the Fase 2 base (1.1.0.9002). Still a development version: not
published, not tagged, README untouched, no CRAN/CI changes. No new Imports
(base R `stats` only, declared via `importFrom`); `brms` joins Suggests.
Nine new exports (37 total); the Fase 1-2 API is unchanged.

- **Bayesian stage risk, dependency-free (`climaterisk_bayes_risk`).**
  Beta-binomial partial pooling across strata from `events`/`n` counts or an
  `acr_risk` object. Empirical-Bayes hyperparameters by penalised marginal
  maximum likelihood with declared hyperprior `log(kappa) ~ Normal(log(5), 1)`
  (the unpenalised MLE sends kappa to infinity under homogeneous strata and
  collapses every HDI: measured coverage 0.30 at nominal 95%; penalised,
  0.92-0.96 across the calibration grid; hyperparameter uncertainty is still
  not propagated), or a declared
  fixed prior, or Jeffreys/uniform without pooling; a single stratum falls
  back to Jeffreys with a warning instead of fabricating pooling. Posterior
  mean/median/sd, highest-density interval labelled
  `interval_type="posterior_hdi"` (own implementation, tested against known
  Beta cases; never a frequentist CI), `P(p > threshold)` with MC-SE floored
  at `1/draws` and flagged, `P(ROPE)`, bilateral `pd` (not a p-value),
  shrinkage weight, three-way reading against the ROPE, and mandatory prior
  sensitivity (`kappa/2`, `2*kappa`, Jeffreys, uniform) in `$sensitivity`.
  `climaterisk_table()` and `plot()` (posterior forest with shaded ROPE)
  keep the HDI label distinct from confidence intervals. NA counts, `n < 1`
  and `events > n` are errors.
- **Full-Bayes layer via brms (`climaterisk_bayes_brms`, Suggests).**
  Hierarchical logistic `events | trials(n) ~ 1 + (1|group...)` at two
  declared intercept prior scales, probability-scale HDI/ROPE/pd per group
  level, mandatory R-hat/ESS/divergence diagnostics with flags, instructive
  error when brms is absent. Not exercised in the VM (brms not installed);
  declared pending local validation, like the other optional backends.
- **Non-stationary GEV (`climaterisk_extremes_trend`).** Linear covariate
  trend in location (optional `log sigma`), native MLE, likelihood-ratio
  test and AIC against the stationary model, return levels at a declared
  evaluation covariate with parametric-bootstrap intervals and MC-SEs,
  cumulative exceedance risk and expected exceedances over a declared
  horizon trajectory, and a PER-type level defined explicitly as
  `prod_t G_t(z) = (1-1/T)^H` — a plug-in analogue of Barbaux et al.'s
  predictive equivalent reliability level, not the Bayesian PER itself.
  Error below 20 blocks (configurable, floor 10), warning below 30.
- **POT/GPD (`climaterisk_pot`).** Declared threshold/quantile, runs
  declustering, native GPD MLE, cluster-rate return levels with bootstrap
  intervals (including Poisson rate uncertainty), and a threshold-stability
  table (`xi`, modified scale `sigma*`, reference level over a quantile
  grid) so threshold sensitivity is output, not hidden. Warning below 20
  clusters, error below 5.
- **Compound dependence (`climaterisk_dependence`).** Gaussian/Frank/
  Clayton/Gumbel copulas by native MLE on pseudo-observations, AIC selection
  declared as selection (weights reported, not truth), implied Kendall tau
  and `lambda_L`/`lambda_U` per family, joint exceedance at declared
  quantiles with paired-bootstrap interval (family re-selected per
  replicate), empirical joint frequency, independence reference, increment
  and conditional probability. Explicit warning when the selected family has
  zero upper tail dependence.
- **Conformal by stage (`climaterisk_conformal`).** Split conformal and
  declared-decay recency-weighted conformal for continuous or probability
  outcomes, per-group quantiles with declared pooled fallback, empirical
  coverage overall and per group. The marginal-under-exchangeability
  guarantee and its climate non-stationarity caveat are stored and printed.
- **Ensemble partition and storylines (`climaterisk_partition`,
  `climaterisk_storylines`).** Hawkins-Sutton scenario/model/interaction/
  internal variance components per period by balanced method of moments;
  negative components reported negative with status, never truncated;
  unbalanced designs error. Storylines are conditional summaries with
  `probability_attributed = NA` on every row and refuse probability/weight
  input, so they cannot be silently mixed with the probabilistic view.
- **Bias correction with guardrails (`climaterisk_bias_adjust`).** Native
  QDM (default, additive/multiplicative) and CDF-t; naive QM only explicit,
  labelled `trend_preserving=FALSE` with a warning. Signal before/after
  (mean and extreme quantiles), spell/autocorrelation diagnostics, explicit
  univariate limitation (compound dependence is destroyed by separate
  adjustment), optional temporal split validation.

Limitations declared: empirical-Bayes pooling understates hyperparameter
uncertainty and can undercover under strong stratum heterogeneity (measured
in the Fase 3 calibration); the PER-type level is plug-in, not Bayesian
predictive; copula choice among four one-parameter families is selection
under uncertainty; conformal coverage is marginal under exchangeability and
degrades under trend (measured); bias adjustment is univariate. Measured
calibration (HDI coverage, LR size/power, POT bias, copula joint coverage,
conformal coverage under trend, QDM vs QM signal recovery) is in the Fase 3
phase report; nominal performance is not claimed where simulation shows
otherwise.

# agriClimateRisk 1.1.0.9002 (development, Fase 2 post-verification)

Fixes from the independent blind verification of 1.1.0.9001. Still a
development version: not published, not tagged, README untouched, no
CRAN/CI changes, no new dependency.

- **Stage x year heatmap (the missing Fase 2 figure).**
  `plot(acr_risk, type="heatmap")` and `plot(acr_event, type="heatmap")`
  draw event occurrence by phenological stage and year in base graphics:
  cell = share of valid exposures with at least one event (0/1 for a
  single valid exposure), grey `NA` cell = no valid exposure (never
  zero), colour scale fixed to [0, 1] and declared (never rescaled to
  the data), per-cell `n_valid`/`n_event_exposures`/`n_invalid`/`status`
  returned invisibly. Pooling several valid exposures into one cell
  warns. Objects without stage-aligned exposures error instead of
  fabricating cells.
- **Report never claims a CSV that was not written.** With
  `write_table_csv=FALSE` or `render=FALSE`, a truncated table now says
  the complete table is NOT in a CSV and points to `report$tables`;
  previously the archived Markdown claimed a CSV beside the report even
  when none existed.
- **Declared threshold reaches the report and the forecast table.**
  `climaterisk_report()` gains `threshold`, passed to
  `climaterisk_table()` (validation errors propagate; a class without an
  interpretation table declares the omission in the report and warns
  that the threshold was not applied). `climaterisk_table(forecast,
  threshold=)` now uses the declared threshold as the reference instead
  of silently keeping the calibration reference (which moves to
  `n_detail`).
- **Decompose keeps its stratum and its status.** The interpretation
  table stratum now includes `sowing_key` (and site/stage/hazard when
  present), so distinct sowing dates no longer collide; the plot labels
  rows by sowing date, returns the full stratum, and never truncates
  `status` (long statuses become codes spelled out in full in the
  footnote). The plot scale is fixed to [-1, 1] with clipped
  bars/estimates arrowed and declared, so one huge jackknife SE no
  longer dictates the axis.
- **Scenario members matched by the full stratum key.** The ensemble
  strip now matches members to agreement rows by site/sowing/stage/
  `hazard_id`/metric (previously a short label without `hazard_id`, so
  homonymous metrics of different hazards merged); member deltas are
  returned in `attr(, "members")`. The fan subsets the baseline to the
  plotted stratum and warns about extra baseline rows instead of
  drawing another metric's baseline silently.
- **Threshold validation and labelling.** `climaterisk_table()` and
  `plot()` for uncertainty results error on a threshold outside [0, 1]
  when the estimate is on a probability scale (previously accepted or
  silently dropped); the ensemble/Monte Carlo strip labels its
  threshold line; a threshold supplied for a plot type that draws none
  errors. Uncertainty rows on a probability scale now carry
  `unit="probability"` (so `difference_pp` is computed).
- **Small MC-SE stays visible.** Report formatting no longer rounds a
  small non-zero `mc_se`/`se` (e.g. 0.0004) to `0.000`; values below
  0.001 use significant digits/scientific notation.
- **Figure legibility.** Compound legend removed from inside the panel
  (it covered conditional bars; symbols are named in the subtitle);
  balance/reliability legends moved above their panels; reliability
  sharpness axis label no longer clipped and NA bins drawn explicitly;
  footnotes of the sowing curve and scenario ensemble no longer cut at
  the device edge; threshold labels sit inside the panel, clear of the
  subtitle.

# agriClimateRisk 1.1.0.9001 (development, Fase 2: interpretation tables/figures)

Built on the corrected Fase 1 base (1.0.0.9002). Still a development
version: not published, not tagged, README untouched, no CRAN/CI changes.
`graphics`/`grDevices` (base R) join Imports; no new external dependency.

- **Plot layer (`plot.*`, base graphics).** New methods for `acr_risk`
  (forest by phenological stage with interval, events/n, sensitivity bounds
  over invalid exposures), `acr_sowing` (`type="curve"`: risk by sowing
  date x stage, small multiples by hazard, Wilson band, stored-constraint
  threshold; `type="window"`: completion interval with
  feasibility/Pareto symbols), `acr_scenario` (`type="ensemble"`: member
  strip of deltas with dispersion bar, baseline and direction agreement;
  `type="fan"`: member trajectories over ordered sowing dates with
  IQR/10-90% dispersion bands, never fabricated from two periods),
  `acr_uncertainty` (bootstrap forest with Wilson interval; ensemble/Monte
  Carlo strip of members/draws; decompose fractions with jackknife-SE
  scale), `acr_event` (EVA return levels with profile interval, hazard
  threshold and n_blocks; event trajectory), `acr_compound` (joint vs
  expected-under-independence diamond, conditional with denominator),
  `acr_forecast` (reliability with Wilson bars, n and sharpness; ROC with
  AUC), `acr_balance` (depletion/Ks trajectory, NA breaks the line),
  `acr_completion` (forest). Rules enforced: Okabe-Ito colourblind-safe
  palette always redundant with symbol/line type; probability axes fixed
  [0,1] unless the user zooms (annotated); delta axes symmetric around
  zero; NA drawn explicitly (grey x, "NA (not zero)"); uncertainty always
  drawn and labelled by kind (confidence interval vs between-member
  dispersion vs sensitivity dispersion/bounds); declared thresholds drawn;
  `par()` restored; plotted data returned invisibly.
- **Interpretation table (`climaterisk_table()`, new export).** One row per
  stratum/quantity: estimate, interval with `interval_type`/`interval_method`/
  `conf`, declared threshold or delta reference (zero change for scenarios,
  stored constraints for sowing, mean forecast probability for reliability
  bins), difference in percentage points, `se`, `mc_se`, denominator `n`
  with detail, `status`, and a rule-based reading
  (`interval_entirely_below/above_reference`, `interval_crosses_reference`,
  `not_estimable_na`, `no_declared_reference`, ...) with non-causal text
  (en/pt-BR). No recommendation is made without a declared threshold;
  dispersion is never upgraded to a confidence interval.
- **Report without silent truncation.** `climaterisk_report()` gains
  `table_max_rows` (default 50, `Inf` for all) and `write_table_csv`
  (default TRUE): display truncation is always declared with the total
  row count and every table is written complete as CSV beside the report
  (paths in `table_csv`, tables in `tables`); disabling CSV while
  truncating warns. Tables get captions/notes and type-aware formatting
  (probabilities 3 decimals, counts integer, NA explicit). Results now
  include the interpretation table plus class tables that were previously
  omitted (forecast reliability/ROC/calibration/decisions, scenario
  per-member change, compound dependence, EVA return levels, sowing risk
  matrix). Hazards are listed for all classes (including `acr_risk`) with
  unit, vulnerable stages, multivariate clauses and the stored
  interpretation safeguard. Provenance truncation is declared.
- **P0 reading fixes.** `summary.acr_event` with zero events returns
  `mean_duration`/`mean_severity = NA` with status
  `no_events_observed_mean_undefined` (was 0). `print.acr_forecast`
  reports the case-weighted mean Brier skill with the number of strata
  omitted as NA (was an unweighted mean silently dropping NA strata).
- Capabilities registry gains `plot_base_graphics` and
  `interpretation_table`.

# agriClimateRisk 1.0.0.9002 (development, Fase 1 post-verification)

Fixes from the independent blind verification of 1.0.0.9001. Still a
development version: not published, not tagged, no README/release changes.

- **Decomposition jackknife SE corrected.** The 1.0.0.9001
  `between_fraction_jackknife_se` was unusable (median 2.28 under a 10 GCM x
  2 member pure-noise null whose empirical sd is 0.31): its variance carried
  a spurious extra `(n-1)` factor and it deleted single members, breaking
  the group structure. It is now the standard delete-one-group jackknife
  over whole groups, with median at the empirical sd in simulation under
  the null and under signal. Where no valid jackknife exists (fewer than 3
  groups -- e.g. a 2-SSP source -- zero variance, no within-group df,
  degenerate delete-group replicate, crossed SSP groups sharing GCMs) the
  SE is `NA` and `status` declares why. Do not use 1.0.0.9001 jackknife SEs.
  Caller promises are also forced before reseeding, so a lazy argument
  (e.g. values drawn inside the call) uses the caller's RNG stream, not the
  package seed. The SE is a scale, not a Wald calibration: at 10 groups,
  `fraction +/- 1.96*SE` covers at roughly 0.87-0.90 in simulation, not
  0.95.
- **GCM/SSP nesting is now flagged as promised.** When each GCM is run under
  a single SSP (or vice versa), both rows carry
  `ssp_nested_within_gcm_not_separable` (resp.
  `gcm_nested_within_ssp_not_separable`) in `status`, mirrored in
  `diagnostics$design_flags`; identical partitions remain
  `confounded_with_<other>`. Previously such designs returned `status="ok"`.
- **Degenerate decomposition/dependence statuses.** Zero total variance
  returns `status="zero_variance"` (zero within-group variance and no
  within-group df likewise have their own statuses, composite with design
  flags). Compound phi at the boundary (|phi|=1) returns an `NA` Fisher
  interval with `dependence_status` flag
  `phi_boundary_interval_unavailable` instead of a silent degenerate
  `[1,1]` interval.

# agriClimateRisk 1.0.0.9001 (development, Fase 1)

Fase 1 blocking corrections to the uncertainty/risk layer, following the
1.0.0 evaluation. This is a development version: not published, not tagged,
no README/release changes. Several changes are **breaking** and declared
below; numbers from 1.0.0 uncertainty outputs should not be compared
silently with 1.0.0.9001 outputs.

## Breaking changes

- **Ensemble uncertainty now pools members.** `climaterisk_uncertainty(method="ensemble")`
  previously returned one degenerate row per member (`n_draws=1`, `sd=NA`).
  It now returns one row per stratum with `n_draws = n_members`, between-member
  `sd`, `mc_se`, and member-dispersion quantiles labelled
  `member_dispersion_quantiles_not_confidence_interval` (small ensembles warn).
  Non-common strata are counted and warned; identical members warn.
- **Bootstrap estimand and resampling unit changed.** Bootstrap is now
  stratum-specific (site x sowing x stage x hazard), matching
  `climaterisk_probability()`, instead of P(event in some stage). Resampling
  is by year cluster jointly across strata, preserving pairing;
  `block_length` implements a circular moving-block bootstrap over years
  (previously it warned and resampled iid). Reported intervals are Wilson
  intervals on the original counts; percentile limits remain only as
  diagnostics. `R < 200`, free-text `sources`, and fractional `seed` now
  error; `sources=NULL` selects the method's validated sources (so
  `method="decompose"` works with defaults). The caller's RNG stream is
  preserved.
- **Probability default interval is Wilson** (`method` order changed;
  `empirical` warns and returns no interval). Probability tables gain
  `estimate`, `se`, `mc_se`, `n_invalid`, `probability_min/max` bounds over
  invalid exposures, `interval_method` and `status`; all-invalid groups are
  returned with `n=0` instead of being dropped, and pooling stages/sowings
  in `group_by` warns. Completion/sowing/forecast/scenario-agreement
  probabilities gain `se`/`mc_se`/`status` columns.
- **Denominator honesty.** Without stages, an annual exposure requires the
  full calendar year (`exposure_window="calendar_year"`, default); partial
  years are invalid with `exposure_status="partial_calendar_year"`.
  `exposure_window="observed"` explicitly declares a short-window estimand.
  Exposures with missing hazard-variable days are invalid under every
  `na_policy` (previously `break_run`/`omit` counted them as non-events);
  `n_valid` now counts valid days honestly.
- **Compound joint summary is stratified** by site/sowing/stage (no silent
  pooling), cases require a common stage when stage-aligned, and dependence
  inference is reported: expected joint under independence, both-occurred
  probability, conditional probability with Wilson interval (all relations),
  phi (case co-occurrence, labelled as such) and odds ratio with intervals.
  New `conf` argument. Matching prunes combinations and errors beyond a
  2,000,000-combination cap instead of materialising all pairs.
- **EVA is a native per-site GEV** with return levels and profile-likelihood
  intervals (measured coverage 0.89-0.92 at nominal 95% for n=20-50 blocks) (`return_levels`), complete-year blocks only
  (`min_completeness=0.95`), minimum 20 blocks (warning below 30), validated
  `eva` settings, and no pooling across sites. The former pooled `extRemes`
  adapter (raw `fevd`, no return levels, `n>=5`) was removed:
  `backend="extRemes"` and `eva$type != "GEV"` error explicitly.
- **Scenario decomposition is degrees-of-freedom corrected.**
  `between_fraction_corrected` (method-of-moments variance components) is
  centred near 0 under a pure-noise null; the raw SS fraction is retained
  with its null expectation `(g-1)/(N-1)` per row, plus a jackknife SE.
  Member is nested within GCM, GCM/SSP confounding is flagged, single-group
  sources return NA rows with status, and `sensitivity` is now `NULL` for
  decomposition (it was the decomposition renamed, not a sensitivity
  analysis).
- Monte Carlo distribution parameters must be scalar finite (vector/NA
  parameters error with a package message instead of a cryptic R error).

## Validation

- Regression tests per blocker with known truth
  (`tests/testthat/test-fase1-regression.R`).
- Before/after simulation with known truth (interval coverage, pairing,
  decompose null, EVA return levels) in the Fase 1 report accompanying this
  development tarball; Wilson exact coverage at nominal 95% is 0.914-0.979
  on the validated grid, versus 0.23-0.65 for the former percentile bootstrap
  in the small-p/small-n regime.

## Known limitations (unchanged, later phases)

- No Bayesian layer, trend/non-stationarity model, spatial dependence,
  copula/tail-dependence model, POT/GPD, or sensitivity analysis
  (Sobol/Morris); Monte Carlo parameter draws remain independent.
- No figures/tables interpretation layer and no README/documentation
  overhaul in this phase.

# agriClimateRisk 1.0.0

## Consolidated scientific release

- Froze the public API at 4 S7 specification classes and 23 exported functions.
- Consolidated all scientific layers introduced from 0.1.0 through 0.9.0 without adding a new analysis family.
- Added API, S3-method, dataset, scenario, and release-lineage manifests for auditable release governance.
- Added final API-freeze tests and a release-validation vignette.
- Added portable local release-validation scripts for Linux/macOS and Windows.
- Added `inst/CITATION` and a consolidated vignette-organization guide.
- Strengthened static cross-checks among `DESCRIPTION`, `NAMESPACE`, R sources, Rd topics, examples, vignettes, datasets, scenarios, and release metadata.
- The source tree is a 1.0.0 release candidate until the final local runtime sequence completes successfully on the exact tarball produced by `R CMD build`.

## Scientific scope frozen at 1.0.0

The stable release preserves the distinction among climate indicators, hazard occurrence/severity, crop-stage vulnerability, empirical or ensemble probability, uncertainty, and agronomic decision outputs. External crop models, Python bias-adjustment tools, spatial engines, and document renderers remain optional integrations rather than mandatory runtime dependencies.

# agriClimateRisk 0.9.0

## Workflow orchestration

- Added `climaterisk_workflow()` and S3 `acr_workflow`.
- Executes selected public package layers while preserving intermediate objects.
- Added explicit dependency gates, warning capture, step timing, returned-object size, and runtime fingerprints.
- Added opt-in RDS caching keyed by plan hash, scientific settings, package version, and seed.
- Added optional sequential hazard batching with `chunk_size`.

## Reporting

- Added `climaterisk_report()` and S3 `acr_report`.
- Added renderer-free Markdown reporting.
- Added optional Quarto and R Markdown routes for HTML, PDF, and DOCX.
- Reporting never recomputes scientific analyses.
- Added explicit ZARC comparison disclaimer and scenario/forecast interpretation safeguards.
- Added English and Brazilian Portuguese report labels.

## Performance and spatial scaling

- Added optional chunked key matching for large `sf` joins.
- Chunking preserves exact matching semantics and does not interpolate or aggregate risk.

## Tests and documentation

- Added three agronomic examples for each new export.
- Added workflow/cache/report/chunking frozen validation scenarios.
- Added three long-form vignettes.
- Runtime R validation remains deferred to the final local validation cycle.


# agriClimateRisk 0.8.0

## Seasonal forecast and hindcast verification

- Added `climaterisk_forecast()` and S3 class `acr_forecast`.
- Added member-to-probability aggregation for binary crop- and stage-aware
  agroclimatic events.
- Added Brier Score, leave-one-out climatological Brier Skill Score, and the
  finite-ensemble fair Brier correction.
- Added exact discrete Brier reliability-resolution-uncertainty decomposition.
- Added reliability tables with fixed probability bins, sharpness, and Wilson
  intervals for observed event frequencies.
- Added ROC tables and AUC discrimination.
- Added diagnostic logistic calibration intercept and slope without automatic
  probability recalibration.
- Added decision-threshold diagnostics and optional relative economic value
  only when explicit cost and loss are supplied.
- Added deterministic offline fixtures `acr_demo_hindcast.csv` and
  `acr_demo_hindcast_obs.csv`.
- Added eight frozen known-truth scenarios and two verification vignettes.
- Extended `climaterisk_capabilities()` and `climaterisk_doctor()` with
  seasonal-hindcast verification capabilities and optional R/Python golden-test
  backends.
- Corrected an inherited development-data regeneration artifact in
  `data-raw/generate_demo_data.R` where literal newline escape sequences had
  been written into the 0.7.0 crop-model fixture block.
- Runtime R validation remains intentionally deferred to the final local
  validation cycle.

# agriClimateRisk 0.7.0

## Crop-model interoperability

- Activated `climaterisk_stage(method="external")` as Tier C crop-model phenology.
- Added auditable output adapters for Rwofost, APSIM, DSSAT, PCSE and AquaCrop, plus a canonical-table adapter.
- External adapters import already-generated outputs and never run, calibrate, or reimplement a crop model.
- Continuous development indices require explicit stage-interval maps.
- Categorical external stages require explicit mapping unless labels normalize directly to the `AcrCrop` stage vocabulary.
- Preserves external model, source, mapping, model version when detectable, input hash and selected daily states.
- Added optional APSIM `.db/.out` reading through `apsimx`, DSSAT native-output reading through `DSSAT`, and Python-object conversion through `reticulate`.
- Added five deterministic synthetic output-schema fixtures and two interoperability vignettes.
- Runtime R/crop-model validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.6.0

## Climate scenarios

- Added S7 `AcrScenarioSpec` and S3 `acr_scenario`.
- Added `climaterisk_scenario()` for matched reference-versus-future agroclimatic analysis.
- Supports fixed-date stage-aware hazard risk and sowing-window scenario modes.
- Preserves GCM/member/SSP metadata and member-level results.
- Added baseline, future, delta, ratio, ensemble spread and direction-agreement outputs.
- Added sowing-window dates retained, gained and lost, plus Jaccard overlap.
- Enabled `climaterisk_compare(metric="scenario_change")` for compatible scenario objects.

## Bias adjustment and calendars

- Added optional R `qmap` empirical quantile-mapping backend.
- Added optional Python `xsdba` backend through `reticulate`, with Quantile Delta Mapping as the default xsdba method.
- Bias adjustment remains opt-in; `none` is the default.
- Training must end before the future period; leakage is rejected.
- Independent adjusted variables are checked for physical consistency.
- Silent conversion of `360_day` calendars is prohibited.

## Uncertainty

- Activated `climaterisk_uncertainty(method="decompose")` for `acr_scenario`.
- Decomposition is source-wise: total sum-of-squares is partitioned into between-group and within-group components for each requested GCM/member/SSP factor.
- Fractions from different sources are explicitly not treated as additive when the design is correlated or nested.

## Data, tests and documentation

- Added deterministic `acr_demo_cmip.csv`.
- Added scenario, leakage, calendar, sowing-shift, ensemble-agreement and variance-decomposition truth scenarios.
- Added optional qmap and xsdba guarded tests.
- Added `v13-climate-scenarios.Rmd` and `v14-bias-adjustment-ensembles.Rmd`.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.5.0

## Spatial risk

- Added `climaterisk_map()` and S3 `acr_map`.
- Added direct point/vector spatialization through optional `sf`.
- Added regular native-grid construction through optional `terra`.
- Preserves lower and upper uncertainty fields when present.
- Added explicit coverage metadata and CRS provenance.
- Spatial interpolation and row-order assignment to arbitrary rasters are intentionally disabled in 0.5.0.

## ZARC interoperability

- Added `climaterisk_zarc()` and S3 `acr_zarc`.
- Implements the field structure documented by MAPA for Tábua de Risco, including crop, season, cycle, soil, municipality/geocode, management, climate, ordinance and `dec1` through `dec36`.
- Added offline, local-file and optional official-resource routes.
- Added filters for crop, UF, municipality, soil class, cycle group and season.
- Added `acr_sowing` comparison by calendar decendio.
- Agreement is defined only as planting-window inclusion agreement and is not treated as methodological equivalence.
- The bundled ZARC fixture is synthetic and explicitly non-official.

## Data, tests and documentation

- Added `acr_demo_spatial_risk.csv`.
- Added `acr_demo_zarc.csv`.
- Added `v11-spatial-risk.Rmd`.
- Added `v12-zarc-interoperability.Rmd`.
- Added spatial and ZARC known-truth scenarios and unit-test contracts.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.4.0

- Added native `climaterisk_compound()` for concurrent, sequential and conditional empirical compound hazards.
- Added `climaterisk_uncertainty()` with whole-exposure bootstrap, explicit Monte Carlo recomputation, and compatible ensemble spread.
- Added multivariate `disease_favorable` and `lodging_proxy` hazard families with explicit clauses and interpretation safeguards.
- Added canonical `leaf_wetness` and `wind_gust` weather variables.
- Added `acr_demo_disease_lodging.csv` with deterministic known-truth episodes.
- Added compound, multivariate-hazard and uncertainty validation scenarios.
- Copula fitting, variance decomposition and parallel uncertainty are intentionally not activated before dedicated local validation / later scenario metadata.
- Runtime R validation remains deferred to the final local validation cycle.

# agriClimateRisk 0.3.0

## Crop-cycle completion

- Added `climaterisk_completion()` and S3 `acr_completion`.
- Separates thermal completion, maturity after an agronomic deadline, terminal-hazard failure, and right-censoring caused by the end of weather observations.
- Estimates completion probability using only valid historical exposures and Wilson or beta intervals.

## Sowing-window decision layer

- Added `climaterisk_sowing()` and S3 `acr_sowing`.
- Evaluates multiple candidate sowing dates against completion probability and individual stage-aware hazards.
- Added explicit hard constraints.
- Added separate evaluability and feasibility accounting, followed by Pareto dominance among feasible candidates.
- Added optional weighted utility only when the analyst supplies all weights explicitly; scaling is performed among already feasible candidates.
- Preserves stage-level hazard probability objects as supporting evidence.

## Cultivar and result comparison

- Added `climaterisk_compare()` and S3 `acr_comparison`.
- Supports descriptive comparison of completion probability, hazard risk, and sowing-window results.
- Audits hazard definitions before comparing risks that share the same hazard identifier.
- Window/Pareto comparisons additionally require the same sowing-date grid, hazard definitions, objective directions, and hard constraints.
- Does not fabricate paired inferential intervals when the required paired design information is unavailable.

## Data, documentation, and tests

- Added `acr_demo_cultivars.csv` with six deterministic synthetic cultivar profiles.
- Added `v07-sowing-windows-cycle-completion.Rmd`.
- Added three agronomic examples for each new export.
- Added known-truth tests for completion, censoring, Pareto recovery, constraints, explicit weighting, and cultivar comparison.
- Expanded the frozen validation scenario registry for the 0.3.0 decision layer.

## Validation policy

Runtime R validation remains deferred to the final local validation cycle. Static checks must not be interpreted as `R CMD check` success.

# agriClimateRisk 0.2.0 (historical scope, reconstructed 2026-12-23)

Scope reconstructed from the historical release-lineage manifest
(`inst/metadata/RELEASE_LINEAGE.csv` in the source repository);
no date is claimed for this entry, which was missing from NEWS.

- Hazards, root-zone water balance, extremes, historical
  probability.

# agriClimateRisk 0.1.0 (historical scope, reconstructed 2026-12-23)

Scope reconstructed from the historical release-lineage manifest;
no date is claimed for this entry, which was missing from NEWS.

- Weather, QC, S7 crop/plan specifications, GDD/basic indices,
  thermal phenology, capabilities/doctor.

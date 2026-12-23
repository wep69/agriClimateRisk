# Reference notes: positioning, sources and status

Version 1.2.0, 2026-12-23 (final version closed on this date;
publication pending its own approval gate). This file ships inside
the package tarball so an installed user can see what the package
is, what it is not, which comparable packages were checked, and
which claims are *not* made. It is not a release announcement:
version 1.2.0 is not published, tagged, submitted to CRAN or
covered by CI as of this version (the public repository still
carries the earlier 1.0.0 snapshot). Those are separate decisions, each with its
own gate.

## What agriClimateRisk is

An integration and decision layer for **stage-aware agroclimatic
risk**: weather standardization and non-destructive QC, validated
crop/cultivar, hazard, scenario and analysis-plan specifications,
thermal-time or externally supplied phenology, root-zone water
balance, single and compound hazard detection conditioned on
phenological stage, historical event probabilities with calibrated
intervals and honest denominators, crop-cycle completion,
sowing-window evaluation with explicit constraints and Pareto
dominance, uncertainty propagation (year-cluster bootstrap,
ensemble dispersion, Monte Carlo, variance decomposition),
interpretation tables and plots that always draw the stored
uncertainty labelled by kind, spatial risk layers, import and
comparison of Brazilian ZARC planting-risk tables, reference vs
future climate-ensemble comparison with guard-railed bias
adjustment, crop-model output import, probabilistic seasonal
hindcast verification, auditable workflows and reporting, and a
Bayesian / new-techniques layer (beta-binomial partial pooling,
optional hierarchical logistic models via `brms`, non-stationary
GEV, peaks over threshold, copula dependence, conformal
calibration, Hawkins-Sutton partition and storylines).

The separation is deliberate and is preserved in the outputs:
climate indicator != hazard != vulnerability != agronomic risk.
A disease-favorable weather rule is not disease incidence; a
lodging weather proxy is not a mechanistic lodging probability;
ZARC agreement is not official ZARC reproduction; storyline
summaries carry no attributed probability; a posterior HDI is
never relabelled a frequentist confidence interval; between-member
dispersion is never promoted to a confidence interval.

## Positioning against comparable R packages

Checked 2026-12-23 in the project deep research (34 sources;
versions below are as verified on that date on CRAN/package pages,
not a live guarantee). The claim is narrow: among the packages
checked, none delivers the full chain "phenological window +
P(exceedance, including compound) with interval + non-stationary
return level with interval + hindcast calibration + ZARC-style
decision" as one auditable object. Each comparable covers one
link well; agriClimateRisk does not replace them.

| Package | Verified state (2026-12-23) | What it does | Boundary vs agriClimateRisk |
|---|---|---|---|
| climdex.pcic | 1.1-11 (2020-01-22); not on CRAN, install from PCIC tarball | 27 ETCCDI/Climdex indices | Calendar-window indices; no crop/stage, probability, uncertainty or decision layer. Not a dependency. |
| extRemes | 2.2-1 (2025-05-16), CRAN, GPL | GEV/GP and related EVA, covariates in parameters, MLE/L-moments/GMLE/Bayes, profile/bootstrap intervals | Generic EVA, maintained and broader than the native GEV/POT here. agriClimateRisk implements its own native estimators (so the MIT core does not import GPL code) and translates levels to stage/horizon risk; `backend = "extRemes"` errors and directs to the native route. Listed in Suggests for local cross-validation, not called at runtime. |
| SPEI | 1.9.0 (2026-11-23) on the checked mirror; older mirrors show 1.8.1 (2023) | PET, SPI/SPEI and drought indices | Meteorological drought only, typically monthly; no stage, compound, verification or decision. Suggests registry entry; not called at runtime. Note the checked 1.9.0 corrects bugs that change results vs 1.8.1. |
| ClimClass | 2.1.1 (2025-04-09), CRAN, GPL; maintainer e-mail undeliverable on the checked page | Koeppen-Geiger, aridity, continentality, Thornthwaite balance, viticultural indices | Climate classification, not probabilistic crop risk. Not a dependency. |
| chillR | 0.77 (2025-12-11), CRAN, GPL-3 | Chilling Hours/Utah/Chill Portions, Growing Degree Hours for temperate fruit | Temperate-fruit phenology/chill; no annual-crop stage risk, compound events or verification. Suggests registry entry; not called at runtime. |
| agroclim | 0.3.0 (2022-10-14); removed from CRAN 2023-04-24 | Agroclimatic indices for zoning (GDD, frost, temperature probability) | Closest historical precedent for the niche, and archived. Not a dependency. |
| climatrends | 1.3.0 (2026-12-01), CRAN, MIT | Temperature/precipitation/crop-stress indices, site heterogeneity, series | Descriptive indices; no GEV/copula/verification/decision chain (not verified function by function). Not a dependency. |
| CSIndicators | 1.2.0 (2026-03-11), CRAN, GPL-3 | Sectoral sub-seasonal-to-decadal forecast indicators, threshold-to-probability conversion | European climate-service forecast focus; no generic phenological-stage risk object or agricultural outcome verification (not verified function by function). Not a dependency. |
| apsimx / DSSAT (R) / Rwofost | apsimx 2.8.271 (2026-07-13); DSSAT 0.0.9 (2024-02-19), CRAN | Interfaces to APSIM / DSSAT-CSM / WOFOST | Crop-model engines/interfaces requiring external models. agriClimateRisk imports their phenology/state outputs through adapters and never executes or reimplements them. Optional Suggests. |
| verification / SpecsVerification / scoringRules | verification 1.45 (2025-08-21); SpecsVerification 0.5-4 (2026-10-06); scoringRules 1.1.3 (2024-09-18), CRAN | Forecast verification scores (Brier, CRPS, ROC, reliability, comparative ensemble verification) | Generic meteorological verification. agriClimateRisk couples verification to the stage/hazard event object (verify P(frost at flowering), not only the raw variable). `verification` is a Suggests registry entry for golden comparison; not called at runtime. |
| VineCopula | 2.6.1 (2025-03-24), CRAN; README states no longer actively developed, maintenance only | Vine/bivariate copulas, selection, simulation, tail dependence | Generic and broader. agriClimateRisk fits four one-parameter families natively with declared selection uncertainty and implied tail dependence. Not a dependency. |
| qmap | Suggests; version not re-verified in the deep research | Empirical quantile mapping | Optional scenario bias-adjustment backend, labelled not trend-preserving. The native guard-railed route is `climaterisk_bias_adjust()` (QDM default, CDF-t qualified as partial signal preservation, naive QM explicit only with a warning). |
| sf / terra | Suggests | Vector/raster spatial data | Optional spatial backends for `climaterisk_map()`; mapping preserves observed support and never interpolates implicitly. |
| brms | Suggests | Bayesian regression via Stan | Optional full-Bayes hierarchical logistic layer (`climaterisk_bayes_brms()`); the dependency-free beta-binomial layer is `climaterisk_bayes_risk()`. |

## ZARC / Embrapa context (Brazil)

ZARC (Zoneamento Agricola de Risco Climatico, MAPA) classifies
municipality x decendio (10-day period) x soil x cultivar by
probability of loss at the 20/30/40% levels, from daily water
balance and phase-specific water-satisfaction thresholds. That
decision format is the anchor use case for the sowing-window and
`climaterisk_zarc()` comparison outputs. Two honesty limits apply:
(1) the deep research confirmed the format from a secondary source,
not from the primary MAPA ordinance, and did not exhaustively
search for an existing open R implementation of the ZARC logic, so
**no primacy claim is made**; (2) the bundled ZARC file is a
synthetic, schema-compatible teaching fixture with demo crop,
municipality, geocode and ordinance identifiers. It is not an
official ZARC recommendation, and package-derived feasibility is
never labelled official ZARC. Embrapa is the research institution
behind the ZARC methodology with MAPA; this package is not an
Embrapa/MAPA product and does not reproduce their official
computation.

## Method sources used in the design (dated)

- IPCC AR6 WGI, Annex VI (2021): climatic impact-driver indices as
  intensity or probability of threshold exceedance; ETCCDI indices
  are calendar-window moderate extremes, which is why the
  phenological window is a first-class argument here.
- Barbaux et al. (2025), Weather and Climate Extremes,
  doi:10.1016/j.wace.2025.100807: predictive equivalent reliability
  (PER) level. The package's PER-type level is a declared plug-in
  analogue, not their Bayesian predictive PER.
- Patel & Schneider (2026), Environmental Research: Climate
  5:035008, doi:10.1088/2752-5295/ae71fb: records shorter than
  about 30 years bias the GEV shape and return levels low; hence
  the short-series warnings/errors and reported block counts.
- Heino et al. (2023), Scientific Reports 13:3583,
  doi:10.1038/s41598-023-29378-2: hot-and-dry compound extremes in
  the growing season; compound occurrence is a first-class output,
  with independence reference and dependence intervals.
- Cannon, Sobie & Murdock (2015), Journal of Climate 28:6938-6959,
  and the 2025 quantile-mapping assessments checked in the deep
  research: naive QM does not preserve the climate-change signal;
  hence QDM by default, CDF-t qualified, QM explicit and warned.
- Hawkins & Sutton (2009), Bulletin of the American Meteorological
  Society 90:1095-1107: internal/model/scenario variance partition;
  storylines are conditional and carry no attributed probability.
- Allen et al. (1998), FAO Irrigation and Drainage Paper 56:
  crop evapotranspiration and root-zone depletion logic.
- Wilson (1927), Journal of the American Statistical Association
  22:209-212: score interval used for event probabilities, with
  measured exact coverage on the validated small-n/small-p grid
  (see NEWS), including declared under/over-coverage cells.
- Brier (1950), Monthly Weather Review 78:1-3, and Hanley & McNeil
  (1982), Radiology 143:29-36: hindcast skill, fair finite-ensemble
  correction, reliability vs discrimination.
- Coles (2001), An Introduction to Statistical Modeling of Extreme
  Values, Springer: GEV/GPD estimation and return levels.
- Efron & Tibshirani (1993), An Introduction to the Bootstrap:
  year-cluster resampling that preserves pairing across strata.

## Measured calibration (summary; details in NEWS)

Numbers below are from the Fase 1-3 known-truth simulations, not
nominal claims. Wilson 95% exact coverage on the validated grid:
0.904-0.984 (discretization declared). GEV profile return-level
intervals: about 0.90-0.91 at nominal 95% for n = 20-50 blocks.
Beta-binomial empirical-Bayes HDI 95%: 0.92-0.96 across the grid,
0.9175 under strong stratum heterogeneity (1101 of 1200
stratum intervals in the Fase 3 calibration; hyperparameter
uncertainty is not propagated). Non-stationary GEV bootstrap
return-level interval: 0.933; POT/GPD: 0.86 at about 5
clusters/year. Copula joint-exceedance interval: 0.90 (Clayton
scenario) to 0.96 (Gaussian scenario), with family selection
itself uncertain. Conformal 90%: 0.901 under exchangeability,
degrading to 0.675/0.420 under drift for split conformal;
recency weighting helps only when the declared decay matches the
drift. QDM signal error near zero in the calibrated scenario;
CDF-t biased the signal (+0.357 mean) and naive QM more (-0.510).
Where simulation shows undercoverage, the output and NEWS say so;
no nominal number is asserted over a measured one.

## Optional backends: exercised vs registry-only

Core Imports are only S7, cli, graphics, grDevices, stats, tibble,
tools, utils and vctrs. Everything else is Suggests and optional.
`climaterisk_capabilities()` reports, per feature, whether it is
implemented natively, optional, or pending local validation; read
that registry rather than assuming a backend was exercised.
Registry-only Suggests entries (chillR, SPEI, extRemes,
verification, Rwofost labels) document the intended boundary and
are not called at runtime in this version. Python routes (xsdba,
PCSE, AquaCrop via reticulate) and report renderers (Quarto,
rmarkdown) are optional and declared in the output metadata when
used.

## Data

Bundled `inst/extdata` files are deterministic synthetic teaching
fixtures. They are not observations, not CMIP6 output, not crop
model simulations and not agronomic recommendations, whatever
their file names suggest; `inst/extdata/README.md` states the
provenance of each file.

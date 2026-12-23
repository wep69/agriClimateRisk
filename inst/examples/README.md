# Executable examples

One script per exported function (33 functions; the 4 exported S7
classes are constructed through `climaterisk_crop()`,
`climaterisk_hazard()`, `climaterisk_plan()` and
`climaterisk_scenario()`, and their help pages carry their own
examples). Every script starts with `library(agriClimateRisk)` and
runs standalone against the installed package and its bundled
synthetic teaching data; optional-backend scripts (`sf`/`terra` in
`climaterisk_map.R`, `brms` in `climaterisk_bayes_brms.R`) guard the
optional call and declare the skip when the backend is absent.

Each help page links its script from `\seealso` and carries a
shorter executable example of its own, so `example()` and
`R CMD check` exercise the same code paths. These scripts were all
executed standalone during the Fase 4 documentation pass
(2026-12-23); counts in older release documents that describe
"69 examples for 23 functions" refer to the historical 1.0.0
snapshot, in which the compound, uncertainty and scenario scripts
were comment-only. That is no longer the case.

The examples preserve the scientific safeguards of the package:
compound occurrence remains separate from marginal occurrence;
disease-favorable weather is not disease incidence; lodging
weather proxies are not mechanistic lodging probabilities; spatial
mapping does not interpolate implicitly; ZARC comparison is not
official ZARC reproduction; scenario bias adjustment is optional
and leakage-safe; external crop-model adapters import rather than
execute models; hindcast skill and agronomic decision value remain
separate; storylines carry no attributed probability; reports do
not recompute scientific results. Bundled data are deterministic
synthetic teaching fixtures, never agronomic recommendations.

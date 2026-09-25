# Agronomic examples

Each of the **23 exported functions in agriClimateRisk 1.0.0** has three distinct agronomic examples in this directory, for a total of 69 examples. S7 classes are normally constructed through their public constructors. The scripts complement manual pages, vignettes, and unit tests.

The examples preserve the scientific safeguards accumulated across the release line: compound occurrence remains separate from marginal occurrence; disease-favorable weather is not disease incidence; lodging weather proxies are not mechanistic lodging probabilities; spatial mapping does not interpolate implicitly; ZARC comparison is not official ZARC reproduction; scenario bias adjustment is optional and leakage-safe; external crop-model adapters import rather than execute models; hindcast skill and agronomic decision value remain separate; and reports do not recompute scientific results.

The 1.0.0 release adds no new scientific export. Its gate verifies that all 23 scripts still contain exactly three agronomically distinct examples.

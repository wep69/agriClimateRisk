library(agriClimateRisk)
# Example 1: non-stationary GEV for annual maxima with a trend.
set.seed(1)
years <- 1985:2024
maxima <- 34 + 0.05 * (years - 1985) +
  rnorm(length(years), 0, 1.8)
fit <- climaterisk_extremes_trend(maxima, covariate = years,
                                  return_periods = c(10, 20),
                                  horizon = 20, bootstrap = 99,
                                  seed = 1)
print(fit$lr_test)
print(fit$return_levels)

# Example 2: horizon risk / PER-type plug-in level (declared as
# an analogue, not the Bayesian predictive PER).
print(fit$horizon)

# Example 3: plot with bootstrap interval band.
plot(fit)

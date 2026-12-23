library(agriClimateRisk)
# Example 1: peaks over threshold with runs declustering.
set.seed(2)
daily <- rgamma(365 * 30, shape = 2, scale = 4)
fit <- climaterisk_pot(daily, threshold_quantile = 0.98,
                       return_periods = c(10, 20),
                       bootstrap = 99, seed = 2)
print(fit$return_levels)

# Example 2: threshold-stability table (sensitivity is output).
print(fit$stability)

# Example 3: stability plot.
plot(fit, type = "stability")

library(agriClimateRisk)
# Example 1: QDM (default) preserves the declared signal.
set.seed(7)
obs <- rnorm(2000, 30, 2)
mod_h <- rnorm(2000, 28, 2.4)
mod_f <- rnorm(2000, 31, 2.8)
fit <- climaterisk_bias_adjust(obs, mod_h, mod_f, method = "qdm")
print(fit$signal)

# Example 2: CDF-t, labelled as partial signal preservation.
fit2 <- climaterisk_bias_adjust(obs, mod_h, mod_f,
                               method = "cdft")
print(fit2$signal)
print(fit2$diagnostics$trend_preservation)

# Example 3: signal plot, before vs after.
plot(fit)

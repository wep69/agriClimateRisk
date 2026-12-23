library(agriClimateRisk)
# Example 1: Hawkins-Sutton partition of ensemble risk.
set.seed(5)
ens <- expand.grid(scenario = c("ssp245", "ssp585"),
                   model = paste0("GCM", 1:4),
                   member = 1:3, period = c("2050", "2080"))
ens$risk <- 0.25 + 0.05 * (ens$scenario == "ssp585") +
  rep(rnorm(4, 0, 0.03), each = 6, length.out = nrow(ens)) +
  rnorm(nrow(ens), 0, 0.02)
part <- climaterisk_partition(ens, value = "risk")
print(part$components)

# Example 2: fractions plot (negative components stay negative).
plot(part)

# Example 3: component table with declared status per period.
print(part$components)

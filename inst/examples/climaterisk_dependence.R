library(agriClimateRisk)
# Example 1: copula dependence between heat and dryness indices.
set.seed(3)
z1 <- rnorm(300)
heat_index <- z1 + rnorm(300, 0, 0.6)
dry_index <- 0.7 * z1 + rnorm(300, 0, 0.7)
dep <- climaterisk_dependence(heat_index, dry_index,
                              quantile = 0.90,
                              bootstrap = 99, seed = 3)
print(dep$joint)

# Example 2: implied tail dependence by family.
print(dep$families)

# Example 3: pseudo-observation plot.
plot(dep, type = "pseudo")

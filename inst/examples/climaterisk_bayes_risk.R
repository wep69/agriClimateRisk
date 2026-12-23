library(agriClimateRisk)
# Example 1: beta-binomial partial pooling across stages.
counts <- data.frame(
  stage_id = c("emergence", "vegetative", "flowering",
               "grain_fill"),
  events = c(1, 3, 6, 4), n = c(20, 20, 20, 20))
b1 <- climaterisk_bayes_risk(counts, threshold = 0.20,
                             group_cols = "stage_id")
print(b1$summary)
print(b1$sensitivity)

# Example 2: Jeffreys prior, no pooling (declared alternative).
b2 <- climaterisk_bayes_risk(counts, threshold = 0.20,
                             prior = "jeffreys",
                             group_cols = "stage_id")
print(b2$summary)

# Example 3: interpretation table keeps the HDI label distinct
# from any frequentist confidence interval.
print(climaterisk_table(b1))

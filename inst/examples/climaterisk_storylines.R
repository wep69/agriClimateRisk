library(agriClimateRisk)
# Storylines are conditional summaries: no probability is
# attributed to a storyline, and probability input is refused.
set.seed(6)
ens <- data.frame(
  storyline = rep(c("hot_dry", "warm_wet"), each = 12),
  period = "2050s",
  value = c(rnorm(12, 0.45, 0.05), rnorm(12, 0.25, 0.04)))
st <- climaterisk_storylines(ens)
print(st$summary)
plot(st)

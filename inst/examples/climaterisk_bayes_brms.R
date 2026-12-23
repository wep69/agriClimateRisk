library(agriClimateRisk)
# brms is an optional Suggests backend. Without it the function
# errors instructively; the guarded call below is declared.
counts <- data.frame(
  stage_id = rep(c("flowering", "grain_fill"), each = 6),
  events = c(2, 3, 1, 4, 2, 3, 1, 1, 2, 0, 1, 2),
  n = rep(10, 12))
if (requireNamespace("brms", quietly = TRUE)) {
  fit <- climaterisk_bayes_brms(counts, group = "stage_id",
                                threshold = 0.20, seed = 1)
  print(fit$summary)
  print(fit$diagnostics)
} else {
  message("brms not installed; full-Bayes example skipped ",
          "(declared). Use climaterisk_bayes_risk() for the ",
          "dependency-free beta-binomial layer.")
}

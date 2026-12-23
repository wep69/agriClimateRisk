library(agriClimateRisk)
# Example 1: split conformal intervals by phenological stage.
set.seed(4)
mk <- function(n, stage, split) data.frame(
  prediction = rnorm(n, 30, 2), group = stage, split = split)
cal <- mk(120, "flowering", "calibration")
cal$outcome <- cal$prediction + rnorm(nrow(cal), 0, 1.5)
tst <- mk(60, "flowering", "test")
tst$outcome <- tst$prediction + rnorm(nrow(tst), 0, 1.5)
cf <- climaterisk_conformal(rbind(cal, tst), alpha = 0.10)
print(cf$coverage)
print(head(cf$intervals))

# Example 2: recency-weighted conformal (declared decay; the
# exchangeability guarantee does not survive a trend).
d2 <- rbind(cal, tst)
d2$time <- seq_len(nrow(d2))
cf2 <- climaterisk_conformal(d2, alpha = 0.10,
                             method = "weighted", decay = 0.99)
print(cf2$coverage)

# Example 3: coverage plot by group.
plot(cf)

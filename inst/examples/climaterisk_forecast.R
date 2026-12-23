library(agriClimateRisk)
# Three agronomic examples for climaterisk_forecast().
# The bundled hindcasts are deterministic synthetic event forecasts.

fc <- utils::read.csv(system.file("extdata", "acr_demo_hindcast.csv", package = "agriClimateRisk"))
obs <- utils::read.csv(system.file("extdata", "acr_demo_hindcast_obs.csv", package = "agriClimateRisk"))

# Example 1: maize flowering heat-risk hindcasts
maize_fc <- fc[fc$hazard_id == "heat35", ]
maize_obs <- obs[obs$hazard_id == "heat35", ]
maize_skill <- climaterisk_forecast(
  maize_fc, maize_obs,
  group_by = c("hazard_id", "stage_id", "sowing_key", "lead")
)
summary(maize_skill)

# Example 2: common-bean emergence frost-risk reliability and ROC
bean_skill <- climaterisk_forecast(
  fc[fc$hazard_id == "frost2", ],
  obs[obs$hazard_id == "frost2", ],
  group_by = c("hazard_id", "stage_id", "lead"),
  reliability_bins = 4L
)
bean_skill$reliability
bean_skill$roc

# Example 3: soybean dry-spell decisions with an explicit cost-loss model
soy_skill <- climaterisk_forecast(
  fc[fc$hazard_id == "dry7", ],
  obs[obs$hazard_id == "dry7", ],
  group_by = c("hazard_id", "stage_id", "sowing_key", "lead"),
  decision_thresholds = seq(0.2, 0.8, by = 0.1),
  cost_loss = list(cost = 0.20, loss = 1.00)
)
soy_skill$decisions

# Example 1: fixed-date maize flowering heat risk under a synthetic future ensemble
# d <- utils::read.csv(system.file("extdata", "acr_demo_cmip.csv", package="agriClimateRisk"))
# Build one reference acr_weather and a named list of model-member acr_weather objects,
# then call climaterisk_scenario(..., sowing_date="02-01", bias_adjustment="none").

# Example 2: soybean sowing-window shift across GCM/member realizations
# scen <- climaterisk_scenario(reference, future_members, soybean, hazards,
#   baseline_period=c("1991-01-01","1995-12-31"),
#   future_period=c("2041-01-01","2045-12-31"),
#   scenario_metadata=list(members=member_metadata),
#   sowing_dates=c("09-15","10-01","10-15","11-01"), completion_min=0.8)

# Example 3: optional quantile-mapping workflow with leakage-safe training
# if (requireNamespace("qmap", quietly=TRUE)) {
#   scen_qm <- climaterisk_scenario(reference, future_members, maize, hazards,
#     baseline_period=c("1991-01-01","1995-12-31"),
#     future_period=c("2041-01-01","2045-12-31"),
#     bias_adjustment="qmap", training_period=c("1991-01-01","1995-12-31"),
#     scenario_metadata=list(members=member_metadata, qstep=0.05), sowing_date="02-01")
# }

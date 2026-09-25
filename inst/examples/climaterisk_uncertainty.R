# Example 1: bootstrap historical maize heat-risk probability
# u_heat <- climaterisk_uncertainty(heat_risk, method="bootstrap", R=1000, seed=20260831)

# Example 2: Monte Carlo propagation of explicit cultivar/threshold assumptions
# recalc <- function(parameters, object) c(risk = rerun_with_parameters(parameters, object))
# u_mc <- climaterisk_uncertainty(result, method="monte_carlo", distributions=parameter_distributions, recompute=recalc)

# Example 3: ensemble spread across compatible soybean risk results
# u_ens <- climaterisk_uncertainty(list(gcm1=risk1,gcm2=risk2,gcm3=risk3), method="ensemble", sources="members")

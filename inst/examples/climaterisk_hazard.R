library(agriClimateRisk)
# Example 1: maize flowering heat
h1 <- climaterisk_hazard("maize flowering heat","heat",threshold=35,duration=2,reference="teaching rule")
# Example 2: disease-favorable weather rule with explicit clauses
h2 <- climaterisk_hazard("foliar disease favorable weather","disease_favorable",duration=2,parameters=list(clauses=list(list(variable="tmean",direction="between",lower=18,upper=28),list(variable="rh",direction="at_or_above",threshold=90),list(variable="leaf_wetness",direction="at_or_above",threshold=8))),reference="illustrative user rule")
# Example 3: cereal lodging weather proxy, not mechanistic lodging probability
h3 <- climaterisk_hazard("rain plus gust lodging proxy","lodging_proxy",parameters=list(clauses=list(list(variable="precip",direction="at_or_above",threshold=20),list(variable="wind_gust",direction="at_or_above",threshold=15))),reference="illustrative user proxy")

# Example 1: concurrent maize heat and root-zone water deficit
# After detecting both hazards over the same stage-aware exposures:
# compound_hd <- climaterisk_compound(list(heat_events, deficit_events), relation="concurrent")

# Example 2: dry spell followed by intense rain within 10 days
# seq_dr <- climaterisk_compound(list(dry_events, rain_events), relation="sequential", window=10, order=c("dry_spell","heavy_rain"))

# Example 3: rain and wind hazards considered jointly as a lodging-weather sequence
# lodge_seq <- climaterisk_compound(list(rain_events, wind_events), relation="sequential", window=2, order=c("heavy_rain","high_wind"))

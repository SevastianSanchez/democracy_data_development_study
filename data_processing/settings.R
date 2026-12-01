# Choices made before seeing results. Change them here only.
# Every data-processing and analysis file loads this file.

# Rise and fall split of the 3-year democracy change (t-3 to t).
# A change counts as a rise if it is at least +threshold, and as a fall if it is
# at most -threshold; anything in between counts as no change (0).
# Default 0 = split at zero, so no change is thrown away and no cutoff is invented.
rise_fall_threshold_eiu       <- 0      # EIU points (0-10 scale)
rise_fall_threshold_polyarchy <- 0      # V-Dem Polyarchy, in tenths (0-10 scale, see below)

# V-Dem Polyarchy is rescaled from 0-1 to 0-10 so one unit = 0.1 Polyarchy,
# which makes its coefficients comparable in size to EIU points.
polyarchy_rescale <- 10

# Years with SPI pillar data
first_spi_year <- 2016
last_spi_year  <- 2023

# Local projections: horizons, in years after the change
lp_horizons <- 0:3

# Callaway & Sant'Anna window: years before and after erosion onset
cs_min_event_time <- -3
cs_max_event_time <-  3

# Countries already eroding in the first SPI year (episode started 2016 or earlier
# and still running in 2016): their onset is not observed and they are not clean
# controls, so by default they are left out of estimations 7-9.
# Set to TRUE to keep them as controls instead.
keep_already_eroding_as_controls <- FALSE

# Bootstrap for the tests of coefficient equality
bootstrap_draws <- 1000
random_seed     <- 20261127

# SPI pillars studied
pillars <- c(dissemination  = "p2_services",
             production     = "p4_sources",
             infrastructure = "p5_infra")

# Time-varying controls, measured BEFORE the democratic change so democracy cannot have moved them.
# Local projections: values at t-3, the start of the 3-year change window.
# Callaway & Sant'Anna: the did package takes covariates from the year before onset (base period).
# Aid per capita is not included: the World Bank and OECD data sites are blocked from the build machine.
lp_controls <- c("log_gdppc_t3", "log_pop_t3", "armed_conflict_t3")
cs_controls <- ~ log_gdppc + log_pop + armed_conflict

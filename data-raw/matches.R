## Generate the example matches data set ##

# load throne package
library(throne)

# generate OTM splines from the example OTM data
otms_splines <- gen_otm_splines(otm_data = otms_data, knot_p = 0.02)

# correct the example flights using the time correction and direct calibration
flights_data_corr <- correct_flights_data(flights_data = flights_data,
                                          otm_splines = otms_splines,
                                          time_correction = TRUE,
                                          time_correction_metric = "mean",
                                          flight_specific_correction = FALSE,
                                          calibration = "direct")

# match tiles to OTMs
matches <- match_data(flights_data = flights_data_corr,
                      otm_splines = otms_splines,
                      coverage_per = 0.9,
                      error_max = 100)

# keep a plain data.frame and save
matches <- as.data.frame(matches)
save(matches, file = "data/matches.rda", compress = "bzip2")

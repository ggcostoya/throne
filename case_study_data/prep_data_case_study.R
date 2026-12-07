## Prepare data for case study ##

# load throne package
library(throne)

# set local path to the flights and OTMs folders
raw_path <- "/media/ggc/Ancalagon/research/sceloporus_cols"
flights_path <- file.path(raw_path, "flight_tiffs/HE_S3_2023")
otms_path <- file.path(raw_path, "otms/H_2023")

## Flights metadata ----

# keep the flights of transect 3 at the high elevation site in 2023
flights_metadata <- read.csv(file.path(raw_path, "flight_tiffs/flights_metadata.csv"),
                             fileEncoding = "UTF-8-BOM")
flights_metadata <- unique(flights_metadata)
c_flights_metadata <- flights_metadata[flights_metadata$site == "H" &
                                         flights_metadata$transect == 3 &
                                         flights_metadata$year == 2023,
                                       c("flight_id", "date", "time_start",
                                         "time_end")]
rownames(c_flights_metadata) <- NULL

save(c_flights_metadata, file = "case_study_data/c_flights_metadata.RData")

## Flights data ----

# read and process flights data at 1.5 m^2 resolution
c_flights_data <- rnp_flights_data(path = flights_path,
                                   metadata = c_flights_metadata,
                                   resolution = 1.5)

save(c_flights_data, file = "case_study_data/c_flights_data.RData")

## OTMs metadata ----

# read the OTM metadata of the high elevation site in 2023
otms_metadata <- read.csv(file.path(raw_path, "otms/otm_metadata_H_2023.csv"))

# keep OTMs with recorded data, leaving out those placed in crevices
otm_files <- list.files(otms_path, pattern = "\\.csv$")
otm_ids <- unique(sub("_[AB]\\.csv$", "", otm_files))
otms_metadata <- otms_metadata[otms_metadata$otm_id %in% otm_ids &
                                 otms_metadata$microhabitat != "crevice", ]

## Merge the two deployments of each OTM ----

# each OTM has up to two iButton files, one per deployment (A and B), with a
# 14 line header. Measurements are kept from the day after deployment to the
# day before recovery, and deployments without a recovery date are left out
# because the iButtons kept recording after being retrieved
read_deployment <- function(file, deployed, recovered){
  if(!file.exists(file) || is.na(deployed) || is.na(recovered) ||
     deployed == "" || recovered == ""){return(NULL)}
  raw <- read.csv(file, skip = 14)
  moment <- as.POSIXct(raw$Date.Time, format = "%m/%d/%y %I:%M:%S %p",
                       tz = "UTC")
  day <- as.Date(moment)
  keep <- day > as.Date(deployed, "%m/%d/%Y") &
    day < as.Date(recovered, "%m/%d/%Y")
  data.frame(date_time = format(moment[keep], "%m/%d/%Y %H:%M"),
             temp = raw$Value[keep])
}

# write one merged .csv file per OTM in a temporary folder
merged_path <- file.path(tempdir(), "c_otms")
dir.create(merged_path, showWarnings = FALSE)
for(i in seq_len(nrow(otms_metadata))){
  id <- otms_metadata$otm_id[i]
  otm <- rbind(
    read_deployment(file.path(otms_path, paste0(id, "_A.csv")),
                    otms_metadata$dep1[i], otms_metadata$rec1[i]),
    read_deployment(file.path(otms_path, paste0(id, "_B.csv")),
                    otms_metadata$dep2[i], otms_metadata$rec2[i]))
  if(is.null(otm) || nrow(otm) == 0){next}
  write.csv(otm, file.path(merged_path, paste0(id, ".csv")), row.names = FALSE)
}

# keep metadata of OTMs with data left after merging
merged_ids <- sub("\\.csv$", "", list.files(merged_path, pattern = "\\.csv$"))
c_otms_metadata <- otms_metadata[otms_metadata$otm_id %in% merged_ids,
                                 c("otm_id", "sector", "microhabitat",
                                   "latitude", "longitude", "elevation")]
rownames(c_otms_metadata) <- NULL

save(c_otms_metadata, file = "case_study_data/c_otms_metadata.RData")

# example of a merged OTM file
c_example_otm <- read.csv(file.path(merged_path, "H12.csv"))

save(c_example_otm, file = "case_study_data/c_example_otm.rda")

## OTMs data and splines ----

# read and process OTMs data
c_otms_data <- rnp_otms_data(path = merged_path,
                             metadata = c_otms_metadata,
                             rows_skip = 0,
                             date_col = 1,
                             op_temp_col = 2)

save(c_otms_data, file = "case_study_data/c_otms_data.RData")

# generate OTM splines
c_otms_splines <- gen_otm_splines(otm_data = c_otms_data, knot_p = 1)

# keep OTMs with a spline on every day with a flight, so that all OTMs are
# compared with each tile across the same flights
flight_doys <- unique(c_flights_data$doy)
complete <- tapply(seq_len(nrow(c_otms_splines)), c_otms_splines$otm_id,
                   function(rows){
                     all(flight_doys %in%
                           c_otms_splines$doy[rows][!is.na(c_otms_splines$spline[rows])])
                   })
c_otms_splines <- c_otms_splines[c_otms_splines$otm_id %in%
                                   names(complete)[complete], ]

save(c_otms_splines, file = "case_study_data/c_otms_splines.RData")

## Correct flights data and get matches ----

# correct flights data with the time correction and no flight-specific correction
c_flights_data_corr <- correct_flights_data(flights_data = c_flights_data,
                                            otm_splines = c_otms_splines,
                                            time_correction = TRUE,
                                            time_correction_metric = "mean",
                                            flight_specific_correction = FALSE)

# match tiles to OTMs
c_matches <- match_data(flights_data = c_flights_data_corr,
                        otm_splines = c_otms_splines,
                        coverage_per = 0.9,
                        error_max = 5)

save(c_matches, file = "case_study_data/c_matches.RData")

## Lizard mark-recapture data ----

# re-project lizard mr data
load("case_study_data/lizard_mr.rda")

# re-project coordinates of metadata file into UTM
latlon <- data.frame(lon = lizard_mr$longitude, lat = lizard_mr$latitude)
utm_zone <- mean(floor((latlon$lon + 180) / 6) + 1)
new_crs <- paste("+proj=utm +zone=",as.character(utm_zone),
                 " +datum=WGS84 +units=m", sep = "")
xy <- terra::vect(latlon, geom=c("lon","lat"), crs="+proj=longlat")
xy <- terra::project(xy, new_crs)
xy <- terra::geom(xy)
lizard_mr$x <- xy[,3]
lizard_mr$y <- xy[,4]

save(lizard_mr, file = "case_study_data/lizard_mr.RData")

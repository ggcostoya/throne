## Generate the example flights data set ##

# load throne package
library(throne)

# set local path to the raw validation rasters and their metadata
raw_path <- "/media/ggc/Ancalagon/research/throne_raw_data"
rasters_path <- file.path(raw_path,
                          "raster_files-20261206T173858Z-1-001/raster_files")
raw_metadata <- read.csv(file.path(raw_path,
                                   "validation_flight_metadata.xlsx - 2023.csv"),
                         colClasses = "character")

# flights of the second validation campaign kept in the example data set
flight_numbers <- c(1, 6, 7, 8, 11, 12, 13, 25, 27, 30)

# build the flights metadata from the raw metadata
raw_metadata <- raw_metadata[raw_metadata$transect == "validation2", ]
raw_metadata$number <- as.numeric(sub("validation_2-", "",
                                      raw_metadata$project_folder_name))
raw_metadata <- raw_metadata[raw_metadata$number %in% flight_numbers, ]
start <- strptime(paste(raw_metadata$date, raw_metadata$start_time),
                  "%m%d%Y %H:%M", tz = "UTC")
end <- start + as.numeric(raw_metadata$duration_min) * 60
flights_metadata <- data.frame(
  flight_id = sprintf("VAL2_%02d", raw_metadata$number),
  date = format(start, "%m/%d/%Y"),
  time_start = format(start, "%H:%M"),
  time_end = format(end, "%H:%M"))
flights_metadata$date <- sub("^0", "", gsub("/0", "/", flights_metadata$date))
flights_metadata$time_start <- sub("^0", "", flights_metadata$time_start)
flights_metadata$time_end <- sub("^0", "", flights_metadata$time_end)
rownames(flights_metadata) <- NULL

# link each raster under its flight_id in a temporary folder
flights_path <- file.path(tempdir(), "example_flights")
dir.create(flights_path, showWarnings = FALSE)
for(i in seq_len(nrow(raw_metadata))){
  file.symlink(file.path(rasters_path,
                         paste0("validation_2-", raw_metadata$number[i],
                                "_gcp_transparent_mosaic_grayscale.tif")),
               file.path(flights_path,
                         paste0(flights_metadata$flight_id[i], ".tif")))
}

# read and process flights data at 1 m^2 resolution
flights_data <- rnp_flights_data(path = flights_path,
                                 metadata = flights_metadata,
                                 resolution = 1)

# save
save(flights_metadata, file = "data/flights_metadata.rda", compress = "bzip2")
save(flights_data, file = "data/flights_data.rda", compress = "bzip2")

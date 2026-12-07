## Generate the resolution comparison image of the rnp_flights_data vignette ##

# load packages
library(throne)
library(ggplot2)

# use the same plot look as the vignettes
source("vignettes/plot_theme.R")

# set local path to the raw validation rasters
rasters_path <- paste0("/media/ggc/Ancalagon/research/throne_raw_data/",
                       "raster_files-20261206T173858Z-1-001/raster_files")

# flight drawn at random among the example flights: VAL2_11
flight_metadata <- flights_metadata[flights_metadata$flight_id == "VAL2_11", ]

# link its raster under its flight_id in a temporary folder
flight_path <- file.path(tempdir(), "resolution_flight")
dir.create(flight_path, showWarnings = FALSE)
file.symlink(file.path(rasters_path,
                       "validation_2-11_gcp_transparent_mosaic_grayscale.tif"),
             file.path(flight_path, "VAL2_11.tif"))

# process the flight at three spatial resolutions, keeping the tile side
# length of each so every tile is drawn at its own size
resolutions <- c(0.5, 1, 5)
flight_res <- do.call(rbind, lapply(resolutions, function(r){
  flight <- rnp_flights_data(path = flight_path, metadata = flight_metadata,
                             resolution = r, verbose = FALSE)
  flight$resolution <- paste0(r, "~m^2")
  flight$size <- round(sqrt(r), 1)
  flight
}))
flight_res$resolution <- factor(flight_res$resolution,
                                levels = paste0(resolutions, "~m^2"))

# plot
resolution_plot <- ggplot(flight_res, aes(x = x, y = y, fill = surf_temp)) +
  geom_tile(aes(width = size, height = size)) +
  facet_wrap(~ resolution, labeller = label_parsed) +
  coord_equal() +
  scale_fill_viridis_c(option = "magma") +
  labs(fill = "Surface temperature (°C)") +
  theme_void(base_size = 14) +
  theme(legend.position = "bottom",
        legend.title = element_text(vjust = 0.8),
        strip.text = element_text(hjust = 0, size = 16),
        plot.background = element_rect(fill = "white", colour = NA))

# save
ggsave("vignettes/images/rnp_flights_data_resolution_comparison.png",
       resolution_plot, width = 9, height = 4.2, dpi = 133)

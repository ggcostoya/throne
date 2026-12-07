# Reads and processes data from multiple flights in `.tif` format and adds metadata

Each flight orthomosaic is resampled onto one grid of square tiles that
is shared by all flights, so that the same tile has exactly the same `x`
and `y` coordinates in every flight. Tile centres fall on whole
multiples of the tile side length. The temperature of a tile is the
area-weighted mean of the native pixels that overlap it. Pixels with a
value of exactly 0 are treated as missing data (the value photogrammetry
software such as Pix4D writes outside the mapped area) and are excluded
from the mean.

## Usage

``` r
rnp_flights_data(path, metadata, resolution, verbose = TRUE)
```

## Arguments

- path:

  A character string indicating the directory where all `.tif` files for
  flights are stored. The name of each flight `.tif` file (without
  extension) must match one `flight_id` in `metadata`. Other files in
  the directory (e.g., `.aux.xml` or `.tfw`) are ignored.

- metadata:

  A metadata `tibble` for the flights with information on the
  `flight_id` (character), `date` (MM/DD/YYYY, DD/MM/YYYY or
  YYYY/MM/DD), `time_start` (HH:MM, 24-hour) and `time_end` (HH:MM,
  24-hour) of each flight.

- resolution:

  A numeric \>= 0.5 indicating the area of each tile of the final
  processed output in squared meters. Tiles are square, and their side
  length is `sqrt(resolution)` rounded to one decimal (e.g., a
  `resolution` of 1.44 gives 1.2 m tiles). The side length used is
  reported in a message.

- verbose:

  If `TRUE` (default), progress messages and a progress bar are shown.

## Value

A `data.frame` where each row represents a unique tile (a unique
combination of `x` and `y` UTM coordinates), with an associated surface
temperature measurement (`surf_temp`) for a unique flight. It also
provides columns with the `year`, day of the year `doy`, and the minute
of the day when the flight started (`mod_start`) and ended (`mod_end`).

## Examples

``` r
# write two of the example flights as orthomosaics (.tif) in UTM zone 11N
path <- file.path(tempdir(), "flights")
dir.create(path, showWarnings = FALSE)
for(id in c("VAL2_01", "VAL2_11")){
  mod <- c(VAL2_01 = 515, VAL2_11 = 741)[[id]]
  flight <- flights_data[flights_data$mod_start == mod, c("x", "y", "surf_temp")]
  flight_raster <- terra::rast(flight, type = "xyz", crs = "EPSG:32611")
  terra::writeRaster(flight_raster, file.path(path, paste0(id, ".tif")),
                     overwrite = TRUE)
}

# read them back at a resolution of 4 m^2 (2 m tiles)
flights <- rnp_flights_data(path, flights_metadata, resolution = 4)
#> Using square tiles of 2 m side length
#> Reading and processing flights data...
#> Flight data reading and processing complete!
head(flights)
#>        x       y surf_temp year doy mod_start mod_end
#> 1 275328 4416550  27.91810 2023 236       515     519
#> 2 275330 4416550  28.24393 2023 236       515     519
#> 3 275332 4416550  26.47609 2023 236       515     519
#> 4 275334 4416550  26.30183 2023 236       515     519
#> 5 275336 4416550  26.55175 2023 236       515     519
#> 6 275338 4416550  25.79366 2023 236       515     519

# map the surface temperature of each flight
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(flights, ggplot2::aes(x = x, y = y, fill = surf_temp)) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_viridis_c(option = "magma") +
    ggplot2::facet_wrap(~ mod_start) +
    ggplot2::coord_equal()
}

```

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

# Match flights to OTM data

Matches thermal dynamics of specific tiles (i.e., specific latitude and
longitudes) collected across multiple flights to the thermal dynamics of
an operative temperature model (OTM).

## Usage

``` r
match_data(
  flights_data,
  otm_splines,
  coverage_per = 0.9,
  error_max = 100,
  verbose = TRUE
)
```

## Arguments

- flights_data:

  A data frame of flights data obtained through `rnp_flights_data` and
  corrected using `correct_flights_data`. The temperature column should
  be `op_temp` but the function will also work if `surf_temp` is
  provided.

- otm_splines:

  A nested `tibble` obtained using `gen_otm_splines`

- coverage_per:

  A numeric between 0 - 1 indicating the minimum coverage that a tile
  should have across all flights provided in order to be included in the
  matching. Coverage is calculated as the number of times temperature
  was measured in a given tile divided by the total number of flights.
  Values \>= 0.9 are recommended. The function warns if fewer than 50%
  of tiles meet this coverage. Defaults to 0.9.

- error_max:

  The maximum average absolute error between temperature measurements of
  a tile and an OTM that makes a match between a tile and OTM valid.
  Error is calculated as the average absolute value between the OTM
  prediction and the temperature measurements of the tile. Defaults to
  100, a sufficiently large number so all tiles are assigned regardless
  of error. The function warns if more than 10% of tiles cannot be
  assigned.

- verbose:

  If `TRUE` (default), progress messages are shown.

## Value

A matches data frame with columns for `x`, `y` (UTM coordinates), the
`coverage` of each tile, the `otm_id` that best describes the thermal
dynamics of that tile and the average absolute `error` between tile
measurements and OTM predictions. Rows where `is.na(otm_id)` indicate
tiles where `error` was not `<= error_max` for any of the OTMs provided.

## Details

Each tile is identified by its coordinates and is matched using only its
own temperature measurements. For every tile and OTM, the error is the
mean absolute difference between the tile's temperature in each flight
and the OTM's mean predicted temperature during that flight. The tile is
assigned the OTM with the lowest error. If several OTMs tie, the first
in alphabetical order of `otm_id` is assigned.

## Examples

``` r
otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)
flights_data_corr <- correct_flights_data(flights_data, otm_splines,
                                          time_correction = TRUE,
                                          time_correction_metric = "mean",
                                          flight_specific_correction = FALSE)

# match every tile to the OTM that best describes it
matches <- match_data(flights_data_corr, otm_splines, coverage_per = 0.9)
#> Coverage was >= 90% in 69.56% of tiles
#> Matching tiles to OTMs...
#> 0% of tiles could not be assigned to any OTM
#> Done!
head(matches)
#>        x       y coverage    error otm_id
#> 1 275256 4416489      0.9 1.475874  OTM37
#> 2 275256 4416490      0.9 1.990919  OTM02
#> 3 275256 4416495      0.9 1.937987  OTM02
#> 4 275257 4416487      0.9 1.414743  OTM02
#> 5 275257 4416488      0.9 1.651599  OTM02
#> 6 275257 4416489      0.9 1.214081  OTM37

# map the matching error
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(matches, ggplot2::aes(x = x, y = y, fill = error)) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_viridis_c(option = "magma") +
    ggplot2::coord_equal() +
    ggplot2::labs(fill = "Error (\u00b0C)")
}

```

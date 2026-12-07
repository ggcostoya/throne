# Predict thermal landscape

Predicts a thermal landscape by integrating information from an OTM-tile
match object and an `otm_splines` object for a specified range of days
of the year (`doy`) and minutes of the day (`mod`).

## Usage

``` r
predict_thermal_landscape(matches, otm_splines, doy, mod, year = NULL)
```

## Arguments

- matches:

  A matches data frame obtained using the `match_data` function.

- otm_splines:

  A nested `tibble` obtained using the `gen_otm_splines` function.

- doy:

  An integer or vector of integers indicating the day(s) of the year
  (`doy`) for which the thermal landscape should be predicted. All
  elements within `doy` must be within the range between when the OTMs
  started and finished recording operative temperatures.

- mod:

  A numeric vector of length \>=1 indicating the minute(s) of the day
  (`mod`) for which the thermal landscape should be predicted. All
  elements within `mod` must fall within the 0 to 1440 range. If `mod`
  includes values when the OTMs were not recording the function will
  remove them and provide a diagnostics message indicating the
  percentage of predictions removed. An OTM counts as recording at a
  given minute when it took a measurement within one sampling interval
  of it, so splines are never extrapolated before an OTM started
  recording, after it stopped or across gaps.

- year:

  The year for which the thermal landscape should be predicted. Only
  needed when `otm_splines` contains more than one year.

## Value

A data frame with a predicted thermal landscape with `x`, `y`, (UTM
coordinates), `doy`,`mod` and predicted operative temperature columns
(`pred_op_temp`).

## Examples

``` r
otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)

# predict the example site every three hours on day 237 (24 August 2023)
prediction <- predict_thermal_landscape(matches, otm_splines, doy = 237,
                                        mod = seq(6 * 60, 18 * 60, by = 180))
head(prediction)
#>   otm_id      x       y coverage doy  mod pred_op_temp
#> 1  OTM01 275350 4416529      0.9 237  360     16.60455
#> 2  OTM01 275350 4416529      0.9 237  540     37.98403
#> 3  OTM01 275350 4416529      0.9 237  720     34.61403
#> 4  OTM01 275350 4416529      0.9 237  900     36.07171
#> 5  OTM01 275350 4416529      0.9 237 1080     32.14861
#> 6  OTM01 275320 4416535      1.0 237  360     16.60455

# map the predicted operative temperature at each time
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(prediction, ggplot2::aes(x = x, y = y, fill = pred_op_temp)) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_viridis_c(option = "magma") +
    ggplot2::facet_wrap(~ mod / 60) +
    ggplot2::coord_equal() +
    ggplot2::labs(fill = "Predicted operative\ntemperature (\u00b0C)")
}

```

# Correct flights data

Corrects flights data to transform IR-measured temperatures into
operative temperatures

## Usage

``` r
correct_flights_data(
  flights_data,
  otm_splines,
  time_correction,
  time_correction_metric,
  flight_specific_correction,
  calibration = "direct"
)
```

## Arguments

- flights_data:

  A data frame of flights data obtained through the `rnp_flights_data`
  function.

- otm_splines:

  A nested `tibble` obtained using the `gen_otm_splines` function.

- time_correction:

  A logical value (`TRUE` or `FALSE`) indicating whether first
  correction step should be applied. If set to `TRUE`, the function will
  add the mean, median or mode (based on `time_correction_metric`, see
  below) bias between all surface and operative temperatures in tiles
  where OTMs were present to all surface temperature measurements within
  a flight. The goal of applying a time correction is to account for day
  and time-specific systematic biases between operative and surface
  temperatures which may be a by product of the inherent nature of
  thermal imaging (e.g., measurements being influenced by light
  conditions, sensor calibration. etc.). `time_correction = TRUE` if
  `flight_specific_correction = FALSE` is recommended.

- time_correction_metric:

  A character string indicating the metric to be used to perform the
  time correction. The metric can be either `"mean"`, `"median"` or
  `"mode"`.For most cases, `"mean"` is recommended but `"median"` could
  be used if outliers are detected. To evaluate the best method, use the
  function `eval_flights_correction` also included in `throne`. Ignored
  when `time_correction = FALSE`.

- flight_specific_correction:

  A logical value (`TRUE` or `FALSE`) indicating whether the second
  correction step should be applied to all flights or each flight
  specifically. If set to `TRUE` the second correction step will also
  incorporate the effects of day of the year and minute of day into the
  linear model from which the correction will be performed.

- calibration:

  How the second correction step converts surface into operative
  temperatures. With `"direct"` (default), operative temperature is
  modelled as a function of surface temperature and predicted from it.
  With `"inverse"` (the method of Alujević et al. 2025), surface
  temperature is modelled as a function of operative temperature and the
  model is inverted. The direct calibration minimizes the error of each
  corrected temperature, but it pulls extreme temperatures towards the
  mean when the relationship is weak; the inverse calibration preserves
  the range of temperatures, but amplifies noise when the relationship
  is weak.

## Value

A processed `flights_data` `tibble` where IR-measured surface
temperatures (`surf_temp`) has been corrected to operative temperatures
(`op_temp`). The linear model used for the correction is kept in its
`"correction_model"` attribute. If the time correction is applied,
flights without tiles where OTMs were recording cannot be corrected and
get `NA`, with a warning.

## Examples

``` r
otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)

# correct the example flights by time (mean bias) and temperature
flights_data_corr <- correct_flights_data(flights_data, otm_splines,
                                          time_correction = TRUE,
                                          time_correction_metric = "mean",
                                          flight_specific_correction = FALSE)
head(flights_data_corr)
#>        x       y year doy mod_start mod_end  op_temp
#> 1 275329 4416550 2023 236       515     519 34.45631
#> 2 275330 4416550 2023 236       515     519 33.07328
#> 3 275331 4416550 2023 236       515     519 29.87069
#> 4 275332 4416550 2023 236       515     519 30.15528
#> 5 275333 4416550 2023 236       515     519 31.19182
#> 6 275334 4416550 2023 236       515     519 31.21740

# model used for the correction
summary(attr(flights_data_corr, "correction_model"))$r.squared
#> [1] 0.6144984

# map one flight before and after the correction
if(requireNamespace("ggplot2", quietly = TRUE)){
  before <- flights_data[flights_data$mod_start == 741, ]
  after <- flights_data_corr[flights_data_corr$mod_start == 741, ]
  both <- rbind(data.frame(before[, c("x", "y")], temp = before$surf_temp,
                           stage = "Surface temperature"),
                data.frame(after[, c("x", "y")], temp = after$op_temp,
                           stage = "Operative temperature"))
  both$stage <- factor(both$stage, levels = c("Surface temperature",
                                              "Operative temperature"))
  ggplot2::ggplot(both, ggplot2::aes(x = x, y = y, fill = temp)) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_viridis_c(option = "magma") +
    ggplot2::facet_wrap(~ stage) +
    ggplot2::coord_equal()
}

```

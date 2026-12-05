# Generate OTM splines

Generate a unique spline model for each OTM on each date (Julian) while
the OTM was measuring

## Usage

``` r
gen_otm_splines(otm_data, knot_p, verbose = TRUE)
```

## Arguments

- otm_data:

  An OTM data `tibble` obtained via the function `rnp_otms_data`.

- knot_p:

  The number of knots the spline model should have to describe the
  temperature dynamics of the OTM for a given day taken as a proportion
  (between 0 and 1) of the total number of operative measurements in a
  given day. It is capped at one knot per distinct minute measured. The
  smoothness of each spline is then chosen by generalized
  cross-validation (GCV) in
  [`stats::smooth.spline`](https://rdrr.io/r/stats/smooth.spline.html),
  so `knot_p` sets how flexible the spline can be at most rather than
  exactly how wiggly it is.

- verbose:

  If `TRUE` (default), progress messages and a progress bar are shown.

## Value

A nested data frame (`tibble`) with columns for `otm_id`, `year`, `doy`
and `spline`. The spline column is nested and contains a OTM, year and
DOY `smooth.spline` model with the specified number of knots. Days with
too few measurements to fit a spline (4 knots or fewer) have `NA` in the
spline column; downstream functions treat these OTM-days as missing.

## Examples

``` r
# fit a spline to each OTM and day of the example data
otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1)
#> Generating OTM & doy-specific spline models...
#> Spline generation complete
otm_splines
#> # A tibble: 132 × 11
#>    otm_id  year   doy microhabitat orientation latitude longitude elevation
#>    <chr>  <dbl> <dbl> <chr>        <chr>          <dbl>     <dbl>     <dbl>
#>  1 OTM01   2023   236 outcrop      N               39.9     -120.     1312.
#>  2 OTM01   2023   237 outcrop      N               39.9     -120.     1312.
#>  3 OTM01   2023   238 outcrop      N               39.9     -120.     1312.
#>  4 OTM01   2023   239 outcrop      N               39.9     -120.     1312.
#>  5 OTM02   2023   236 outcrop      W               39.9     -120.     1313.
#>  6 OTM02   2023   237 outcrop      W               39.9     -120.     1313.
#>  7 OTM02   2023   238 outcrop      W               39.9     -120.     1313.
#>  8 OTM02   2023   239 outcrop      W               39.9     -120.     1313.
#>  9 OTM03   2023   236 rock         W               39.9     -120.     1317.
#> 10 OTM03   2023   237 rock         W               39.9     -120.     1317.
#> # ℹ 122 more rows
#> # ℹ 3 more variables: x <dbl>, y <dbl>, spline <list>

# compare the measurements of one OTM on one day with its spline
otm <- otms_data[otms_data$otm_id == "OTM01" & otms_data$doy == 237, ]
spline <- otm_splines$spline[[which(otm_splines$otm_id == "OTM01" &
                                      otm_splines$doy == 237)]]
otm$spline <- stats::predict(spline, otm$mod)$y
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(otm, ggplot2::aes(x = mod / 60)) +
    ggplot2::geom_point(ggplot2::aes(y = op_temp), alpha = 0.3) +
    ggplot2::geom_line(ggplot2::aes(y = spline), colour = "#b73779", linewidth = 1) +
    ggplot2::labs(x = "Hour of the day", y = "Operative temperature (\u00b0C)")
}

```

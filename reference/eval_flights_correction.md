# Evaluate flight correction

Allows users to evaluate the flight correction process

## Usage

``` r
eval_flights_correction(flights_data, otm_splines, summary = FALSE)
```

## Arguments

- flights_data:

  A data frame of flights data obtained through the `rnp_flights_data`
  function.

- otm_splines:

  A nested `tibble` obtained using the `gen_otm_splines` function.

- summary:

  If set to `TRUE`, the function returns a summary dataset of the
  correction process. If set to `FALSE` (default), the function returns
  a raw correction dataset

## Value

If `summary = TRUE`, a summary dataset with information on the mean,
median, mode, standard deviation, skewness, minimum and maximum bias
between surface and operative temperatures for every flight considered.
If `summary = FALSE`, the function returns a raw correction dataset with
all observations of surface temperature (`surf_temp`) and operative
temperature (`op_temp`) for all tiles where OTMs were deployed for all
flights considered. OTMs more than one tile away from the flights are
dropped with a warning, and OTMs that were not recording during a flight
are left out of that flight.

## Examples

``` r
otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)

# surface and operative temperature of every OTM tile in every flight
correction_data <- eval_flights_correction(flights_data, otm_splines)
head(correction_data)
#>        x       y year doy mod_start mod_end surf_temp  op_temp
#> 1 275285 4416482 2023 236       515     519  20.36518 19.57310
#> 2 275285 4416485 2023 236       515     519  21.53136 30.49951
#> 3 275285 4416491 2023 236       515     519  17.11944 17.94577
#> 4 275286 4416495 2023 236       515     519  21.85653 23.94903
#> 5 275287 4416498 2023 236       515     519  23.37091 31.22353
#> 6 275288 4416486 2023 236       515     519  25.09869 21.16127

# summary of the bias of each flight
eval_flights_correction(flights_data, otm_splines, summary = TRUE)
#> Summary statistics of bias between op_temp and surf_temp provided
#> # A tibble: 10 × 13
#>     year   doy mod_start mod_end mean_bias median_bias mode_bias sd_bias
#>    <dbl> <dbl>     <dbl>   <dbl>     <dbl>       <dbl>     <dbl>   <dbl>
#>  1  2023   236       515     519     4.35        5.32      4.9      4.42
#>  2  2023   236       638     642     1.46        2.47      5.6      5.09
#>  3  2023   236       657     661     1.09        0.537    -0.7      4.60
#>  4  2023   236       680     684     1.63        2.31      5.2      4.59
#>  5  2023   236       741     745     3.95        3.59      3.7      3.17
#>  6  2023   237       627     631     0.772       0.742     1.11     4.35
#>  7  2023   237       649     653     0.934       1.26      0.933    4.73
#>  8  2023   238       926     930     3.81        5.36      3.32     5.29
#>  9  2023   238       976     980     3.30        3.53      4.8      4.18
#> 10  2023   238      1051    1055     6.42        5.62      5.1      4.49
#> # ℹ 5 more variables: skewness_bias <dbl>, max_bias <dbl>, min_bias <dbl>,
#> #   max_abs_bias <dbl>, min_abs_bias <dbl>

# surface against operative temperature, with the 1:1 line
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(correction_data, ggplot2::aes(x = op_temp, y = surf_temp,
                                                colour = mod_start)) +
    ggplot2::geom_point() +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = 2) +
    ggplot2::labs(x = "Operative temperature (\u00b0C)",
                  y = "Surface temperature (\u00b0C)")
}

```

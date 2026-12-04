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
  temperature dynamics of the OTM for a given day taken as a percentage
  of the total number of operative measurements in a given day.

- verbose:

  If `TRUE` (default), progress messages and a progress bar are shown.

## Value

A nested data frame (`tibble`) with columns for `otm_id`, `year`, `doy`
and `spline`. The spline column is nested and contains a OTM, year and
DOY `smooth.spline` model with the specified number of knots. Days with
too few measurements to fit a spline (4 knots or fewer) have `NA` in the
spline column; downstream functions treat these OTM-days as missing.

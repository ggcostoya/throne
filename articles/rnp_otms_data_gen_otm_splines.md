# Reading and processing OTM data and generating OTM spline models

## Overview

The goal of this vignette is to illustrate how the `rnp_otms_data`
(**r**ead a**n**d **p**rocess OTMs data) and `gen_otm_splines`
(**gen**erate **OTM** **spline** model**s**) functions of `throne` work.
The first function reads one or multiple raw `.csv` files (see the
[Collect OTM data
vignette](https://ggcostoya.github.io/throne/articles/collect_otm_data.html))
with the temperatures recorded by the logger inside each **operative
temperature model** (**OTM**) into a data frame in `R`. The second
function takes these processed OTM data and fits a cubic spline model to
each OTM and day of the year (`doy`), describing the thermal dynamics of
each OTM on each day. These spline models will later be used both to
[correct the flights
data](https://ggcostoya.github.io/throne/articles/correct_flights_data.md)
and, ultimately, to [predict thermal
landscapes](https://ggcostoya.github.io/throne/articles/predict_thermal_landscapes.md).
Below, we highlight the part of the workflow covered in this vignette:

![Flow chart of the throne workflow, highlighting the steps covered in
this
article](rnp_otms_data_gen_otm_splines_files/figure-html/show_part_of_workflow_image-1.png)

The part of the `throne` workflow covered in this article: reading OTM
temperature files and their metadata with
[`rnp_otms_data()`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md),
then fitting a spline to each OTM and day with
[`gen_otm_splines()`](https://ggcostoya.github.io/throne/reference/gen_otm_splines.md).
Highlighted boxes are the steps covered in this article; faded boxes are
covered in other articles.

Next, we discuss each function in detail.

## Reading and processing OTM data

The `rnp_otms_data` function reads a set of `.csv` files, processes them
and combines them into a single `data.frame` in `R`. Below, we detail
the function’s inputs, processes and output.

### Inputs

`rnp_otms_data` takes the following inputs:

1.  **`path`**: the folder where one or multiple `.csv` files are
    stored. Each `.csv` file is assumed to have at least:
    - **A column with the operative temperature measurements.** Since
      different logger software structure their `.csv` files
      differently, `throne` requires users to specify the column of the
      OTM measurements in the `op_temp_col` argument. We used
      [OneWireViewer](https://www.analog.com/en/resources/evaluation-hardware-and-software/1-wire-sdks/viewer.html),
      which returns the operative temperature in the 3rd column.
    - **A column with dates.** As with operative temperatures, users
      must specify the `date_col` of their `.csv` files. OneWireViewer
      returns the date in the first column, in `MM/DD/YY HH:MM:SS AM/PM`
      format. By default, dates and times are extracted from this
      column, but other software return dates and times in separate
      columns. If that is the case, users can specify the `time_col`
      argument.

Users of `throne` should become very familiar with the format of the
`.csv` files containing their OTM data. Some software add several rows
of metadata at the top of the `.csv` file, which can lead to the file
being read incorrectly. While `rnp_otms_data` will warn about this, we
also recommend specifying how many rows should be skipped when reading
each file with the `rows_skip` argument. Setting `rows_skip` correctly
is crucial for the rest of the package’s functions to work properly down
the line. For more information, see the [function’s
documentation](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md).

2.  **`metadata`**: a `data.frame` or `tibble` with information on each
    OTM (identified by a unique `otm_id`). Users can include any
    metadata, but an `otm_id` column is required, and we strongly
    recommend including the `latitude` and `longitude` at which each OTM
    was deployed. The example metadata shipped with `throne` also
    includes the `microhabitat`, `orientation` and `elevation` of each
    OTM.

``` r

head(otms_metadata)
```

    ## # A tibble: 6 × 6
    ##   otm_id microhabitat orientation latitude longitude elevation
    ##   <chr>  <chr>        <chr>          <dbl>     <dbl>     <dbl>
    ## 1 OTM01  outcrop      N               39.9     -120.     1312.
    ## 2 OTM21  outcrop      NW              39.9     -120.     1312.
    ## 3 OTM07  outcrop      E               39.9     -120.     1312.
    ## 4 OTM16  outcrop      SE              39.9     -120.     1313.
    ## 5 OTM17  outcrop      Flat            39.9     -120.     1311.
    ## 6 OTM28  rock         Flat            39.9     -120.     1313.

### Processes

To transform the raw `.csv` data into a `data.frame`, `rnp_otms_data`
goes through the following general steps:

1.  **Read** each `.csv` file, skipping as many rows as specified in
    `rows_skip`.
2.  **Select** the time and operative temperature columns specified by
    the `date_col` (and/or `time_col`) and `op_temp_col` arguments.
3.  **Reproject** the `latitude` and `longitude` coordinates to `x` and
    `y` UTM coordinates, for compatibility with the rest of the package,
    using tools from the [`terra`](https://rspatial.org/pkg/) package.
4.  **Extract** the `year`, day of the year (`doy`) and minute of the
    day (`mod`) of each operative temperature measurement (`op_temp`),
    using tools from the `lubridate` package.

Working with `doy` and `mod` means working with numeric columns. This
simplifies data management, as dates and times have their own formats in
`R` that are often difficult to handle and may lead to unintended
errors. Nonetheless, they can easily be transformed back into more
interpretable scales for visualization: [use the `as.Date` function to
transform `doy` (also known as Julian day) back into a YYYY-MM-DD
date](https://stackoverflow.com/questions/24200014/convert-day-of-year-to-date),
and divide `mod` by 60 to get hours.

5.  **Merge** the processed data of each OTM with its metadata and, if
    more than one file is read, bind all of them together.

### Output

The output is a `data.frame` like this one:

``` r

head(otms_data)
```

    ##   otm_id year doy mod op_temp microhabitat orientation latitude longitude
    ## 1  OTM01 2023 236 367    13.5      outcrop           N 39.86873  -119.627
    ## 2  OTM01 2023 236 369    13.5      outcrop           N 39.86873  -119.627
    ## 3  OTM01 2023 236 371    13.5      outcrop           N 39.86873  -119.627
    ## 4  OTM01 2023 236 373    13.5      outcrop           N 39.86873  -119.627
    ## 5  OTM01 2023 236 375    13.5      outcrop           N 39.86873  -119.627
    ## 6  OTM01 2023 236 377    13.5      outcrop           N 39.86873  -119.627
    ##   elevation        x       y
    ## 1   1311.73 275314.9 4416490
    ## 2   1311.73 275314.9 4416490
    ## 3   1311.73 275314.9 4416490
    ## 4   1311.73 275314.9 4416490
    ## 5   1311.73 275314.9 4416490
    ## 6   1311.73 275314.9 4416490

Each row is an operative temperature (`op_temp`) measurement by a given
`otm_id` in a given `year`, `doy` and `mod`. Our example data set
contains the measurements of 33 OTMs over 4 days, recording 720 times
per day (30 measurements per hour, or one every 2 minutes).

## Generating OTM cubic spline models

The next step of the `throne` workflow is to fit a **cubic smoothing
spline model** to each OTM on each `doy` of its deployment in the field.
Each model captures the thermal dynamics of an OTM on a given `doy`,
turning its discrete measurements into a temporally continuous
prediction of operative temperature. To do this, `throne` includes the
`gen_otm_splines` function, which takes the output of `rnp_otms_data` as
input. It fits a spline to each OTM and `doy` and returns a nested
`tibble` with an OTM identifier column, the associated metadata and a
[nested column](https://tidyr.tidyverse.org/articles/nest.html) with the
model fitted by the base `R` function `smooth.spline`. Below, we show
how to use `gen_otm_splines`:

``` r

otm_splines_ex <- gen_otm_splines(otm_data = otms_data, knot_p = 0.02) %>% 
  dplyr::select(-c("microhabitat", "orientation", "elevation"))
```

``` r

otm_splines_ex
```

    ## # A tibble: 132 × 8
    ##    otm_id  year   doy latitude longitude       x        y spline    
    ##    <chr>  <dbl> <dbl>    <dbl>     <dbl>   <dbl>    <dbl> <list>    
    ##  1 OTM01   2023   236     39.9     -120. 275315. 4416490. <smth.spl>
    ##  2 OTM01   2023   237     39.9     -120. 275315. 4416490. <smth.spl>
    ##  3 OTM01   2023   238     39.9     -120. 275315. 4416490. <smth.spl>
    ##  4 OTM01   2023   239     39.9     -120. 275315. 4416490. <lgl [1]> 
    ##  5 OTM02   2023   236     39.9     -120. 275285. 4416482. <smth.spl>
    ##  6 OTM02   2023   237     39.9     -120. 275285. 4416482. <smth.spl>
    ##  7 OTM02   2023   238     39.9     -120. 275285. 4416482. <smth.spl>
    ##  8 OTM02   2023   239     39.9     -120. 275285. 4416482. <lgl [1]> 
    ##  9 OTM03   2023   236     39.9     -120. 275291. 4416498. <smth.spl>
    ## 10 OTM03   2023   237     39.9     -120. 275291. 4416498. <smth.spl>
    ## # ℹ 122 more rows

**Why splines?** In this case, using a smoothing function, rather than
modelling OTM thermal fluctuations from biophysical principles, offers a
more flexible approach. Smoothing minimizes the noise from short-term,
stochastic shifts in operative temperature, while capturing the
fluctuations caused by conditions unique to each day (e.g., sustained
changes in cloud cover or wind) that may be ecologically relevant. This
approach removes the need to collect additional metadata when deploying
OTMs (e.g., aspect or shade cover), and the assumption that within-day
thermal fluctuations follow a fixed sinusoidal curve. Nonetheless, as
the level of smoothing may be important in some systems and may
influence how well `throne` matches OTMs with orthomosaic tiles,
`gen_otm_splines` includes the `knot_p` argument, which lets users set
the level of smoothness they want.

## Choosing the appropriate `knot_p` value

A critical point for `gen_otm_splines` to work correctly is choosing an
appropriate value for the `knot_p` argument. This argument sets the
proportion of the observations recorded by an OTM on a given day that
are used as knots of the smoothing spline model. The number of knots
($`k`$) in turn determines the degrees of freedom of the model, as
$`df = degree + k`$, with $`degree = 3`$ for cubic splines (see
[here](https://stats.stackexchange.com/questions/517375/splines-relationship-of-knots-degree-and-degrees-of-freedom)
for further details). The degrees of freedom then determine the
“wiggliness” of the model, i.e., how many times the curve can change
direction. Note that `smooth.spline` still chooses how smooth each
spline is by generalized cross-validation, so `knot_p` sets how wiggly a
spline *can* be rather than exactly how wiggly it is. The number of
knots is also capped at one per distinct minute measured. As an example,
below we plot the spline models fitted to the same data with different
`knot_p` values.

![Spline models fitted by gen_otm_splines() to the temperatures recorded
by OTM01 on day 237 (dots), with four knot_p values (lines). Higher
values give the spline more knots, so it follows short fluctuations more
closely; lower values give smoother
curves.](rnp_otms_data_gen_otm_splines_files/figure-html/plot_splines_with_different_knot_p_combinations-1.png)

Spline models fitted by
[`gen_otm_splines()`](https://ggcostoya.github.io/throne/reference/gen_otm_splines.md)
to the temperatures recorded by OTM01 on day 237 (dots), with four
`knot_p` values (lines). Higher values give the spline more knots, so it
follows short fluctuations more closely; lower values give smoother
curves.

The first factor to consider is the **frequency at which the OTM records
temperatures**. The number of knots per day (or per hour) follows from
that frequency and the `knot_p` value:

``` math
 Knots/h = Recordings/h \cdot knot_p
```

For instance, the example OTMs in this package were programmed to record
a temperature every 2 minutes, i.e., 30 recordings per hour. With
`knot_p = 0.1`, the model would therefore have 3 knots per hour. We
recommend a higher `knot_p` when recordings are infrequent, but the
decision is ultimately up to the user. Feel free to reach out to the
package maintainer for recommendations.

The second factor is the **study organism**. OTMs generally equilibrate
with the environmental temperature much faster than the organism they
represent, and this difference grows with the mass of the organism
because of thermal inertia. We recommend understanding the thermal
properties of the organism of interest when choosing `knot_p`, as we did
in our pilot study.

Having shown how to read and process both flight and OTM data, the next
step is to correct the flights data, transforming surface temperatures
into operative temperatures.

- [Previous: Read and process flights
  data](https://ggcostoya.github.io/throne/articles/rnp_flights_data.md)
- [Next: Correct flights
  data](https://ggcostoya.github.io/throne/articles/correct_flights_data.md)

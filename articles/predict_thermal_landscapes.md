# Matching flight to OTM data and predicting thermal landscapes

## Overview

In this vignette, our goal is to illustrate the final step of the
`throne` workflow: the prediction of spatio-temporally complete thermal
landscapes. To do this, `throne` uses two functions, `match_data` and
`predict_thermal_landscape`. The first matches the thermal dynamics of
each tile of the site (i.e., each unique combination of `x` and `y` UTM
coordinates), as measured across multiple flights, with those of an
**operative temperature model** (**OTM**). The second combines these
matches with the cubic spline model of each OTM and day (obtained with
`gen_otm_splines`) to predict the temperature of each tile of the area
of interest at any moment while the OTMs were deployed in the field.
Below, we highlight the part of the workflow covered in this vignette:

![Flow chart of the throne workflow, highlighting the steps covered in
this
article](predict_thermal_landscapes_files/figure-html/show_workflow_part-1.png)

The part of the `throne` workflow covered in this article: matching
tiles to OTMs with
[`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
and predicting thermal landscapes with
[`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md).
Highlighted boxes are the inputs, arguments and outputs of these steps;
faded boxes are covered in other articles.

## The `match_data` function

The `match_data` function matches the thermal dynamics of each tile,
measured across multiple flights, with the thermal dynamics of an
**operative temperature model** (**OTM**). This will typically be **the
longest step of the `throne` workflow** but, if done correctly, it only
needs to be run once. Next, we discuss the function’s inputs, processes
and output.

### Inputs

`match_data` takes the following inputs:

1.  **`flights_data`**: a flight data set obtained with
    `rnp_flights_data`. We **strongly** recommend correcting it first
    with `correct_flights_data`, so that both flight and OTM data are on
    an operative temperature scale. However, the function also accepts
    uncorrected data.
2.  **`otm_splines`**: a nested `tibble` obtained with
    `gen_otm_splines`.
3.  **`coverage_per`**: a number between 0 and 1, the minimum share of
    flights in which a tile must be covered to be included in the
    matching. The need for this input is clear when overlaying the areas
    covered by the example `flights_data` (figure below): because
    conditions differ between flights, the area covered varies,
    especially around the edges. To get around this, we recommend that
    **the area covered by each flight is much larger than the area of
    interest**. **As a general guideline, we recommend
    `coverage_per >= 0.9`**, the default value. The output of the
    function also includes a `coverage` column for each tile, to further
    inform users.

![Coverage of each tile across the example flights, as a share of the
most-covered tiles (tiles covered 10 or more times count as 10). Black
dots mark the OTMs. Coverage drops towards the edges of the surveyed
area, but the area where the OTMs were deployed, our area of interest,
was covered by every
flight.](predict_thermal_landscapes_files/figure-html/plot_coverage_across_flights-1.png)

Coverage of each tile across the example flights, as a share of the
most-covered tiles (tiles covered 10 or more times count as 10). Black
dots mark the OTMs. Coverage drops towards the edges of the surveyed
area, but the area where the OTMs were deployed, our area of interest,
was covered by every flight.

4.  **`error_max`**: the maximum error allowed between the temperatures
    of a tile and those of the OTM that best represents it, which we
    elaborate on below.

### Processes

To match each tile with the OTM that best describes its thermal
dynamics, `match_data` goes through the following general steps:

1.  **Filter by coverage.** It calculates the coverage of every tile
    across all flights, and keeps only the tiles covered at least as
    often as `coverage_per` specifies.
2.  **Compute errors.** For each tile, it calculates the mean absolute
    error between the tile’s temperatures in each flight and the
    temperatures of every OTM at the exact time of each flight.
3.  **Pick the best OTM**, the one that minimizes the error between its
    temperatures and the tile’s. The figure below illustrates the logic
    of this approach.

![How a tile is matched to an OTM. Dots are the temperatures of one tile
in every flight on days of the year 236, 237 and 238 (panels), corrected
with correct_flights_data(); lines are the temperatures predicted by the
splines of two OTMs on the same days. Between these two OTMs,
match_data() would prefer OTM25, whose predictions are on average closer
to the tile's measurements than those of
OTM05.](predict_thermal_landscapes_files/figure-html/plot_match_between_OTM_and_flight_temperature-1.png)

How a tile is matched to an OTM. Dots are the temperatures of one tile
in every flight on days of the year 236, 237 and 238 (panels), corrected
with
[`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md);
lines are the temperatures predicted by the splines of two OTMs on the
same days. Between these two OTMs,
[`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
would prefer OTM25, whose predictions are on average closer to the
tile’s measurements than those of OTM05.

The distance between the tile and the OTM is **NOT** taken into account
in this step. This is because an OTM that is not the closest to a tile
might represent its thermal dynamics much better than one that is
closer. For example, a tile with a tree might be better represented by
an OTM deployed inside another tree 100 m away than by one on a slope
facing a different direction only 2 m away. This applies even to the
tile where an OTM is deployed. Imagine a mostly south-facing tile with a
small bush on it. If an OTM is placed precisely inside that bush, its
thermal dynamics might not represent the average dynamics of the tile,
and an OTM placed elsewhere might represent the tile better. In our
example data, the OTM deployed on a tile was the best match for that
tile in only 3 cases.

4.  **Apply `error_max`.** If the minimum error is above the threshold
    set by `error_max`, no OTM is assigned to the tile (its `otm_id` is
    `NA`). The figure below shows the matching error of every tile in
    the example data.

![Matching error of each tile: the mean absolute difference between the
tile's temperatures and those of the OTM that best describes it. Light
grey tiles were covered by at least one flight but by fewer than 90% of
flights, so they were not matched: a rim around the high-coverage area.
Black dots mark the OTMs; the error is low around them and across most
of the
site.](predict_thermal_landscapes_files/figure-html/plot_matching_error-1.png)

Matching error of each tile: the mean absolute difference between the
tile’s temperatures and those of the OTM that best describes it. Light
grey tiles were covered by at least one flight but by fewer than 90% of
flights, so they were not matched: a rim around the high-coverage area.
Black dots mark the OTMs; the error is low around them and across most
of the site.

The matching error is below 3.6 °C in 99% of tiles, a good indication
that the OTMs are well suited to describe the thermal dynamics of the
area of interest:

![Distribution of the matching error across all tiles of the example
matches
data.](predict_thermal_landscapes_files/figure-html/plot_error_distribution-1.png)

Distribution of the matching error across all tiles of the example
`matches` data.

The resulting `matches` data set has an `otm_id` column with the OTM
that best describes each tile (i.e., each combination of `x` and `y`
coordinates), as well as columns with the matching `error` and the
`coverage` across flights, for users to inspect if desired. In rows
where `error > error_max`, `otm_id` is `NA`. Below, we show how the
function would be run and its output:

``` r

# mock code to show how match_data would need to be ran
matches <- match_data(flights_data = flights_data_corrected,
                      otm_splines = otms_splines,
                      error_max = 10, # allowing a maximum error of 10 C as an example
                      coverage_per = 0.9) # setting coverage across flights to 90%
```

``` r

head(throne::matches)
```

    ##        x       y coverage    error otm_id
    ## 1 275256 4416489      0.9 1.613799  OTM23
    ## 2 275256 4416490      0.9 2.192138  OTM02
    ## 3 275256 4416495      0.9 2.120993  OTM02
    ## 4 275257 4416487      0.9 1.605855  OTM02
    ## 5 275257 4416488      0.9 1.585577  OTM02
    ## 6 275257 4416489      0.9 1.310508  OTM11

The example `matches` data set shown above, which can be accessed by
calling `matches`, was generated with `error_max = 100` and the default
`coverage_per = 0.9`.

These `matches` data reveal some interesting findings:

1.  **Very few OTMs are needed to explain most of the site’s thermal
    dynamics.**

![Share of tiles assigned to each OTM (bars) and cumulative share
(line), with OTMs ordered from most to fewest tiles; the dashed line
marks 95%. Only 5 of the 33 OTMs deployed describe more than half of the
tiles in the
site.](predict_thermal_landscapes_files/figure-html/plot_distribution_of_assignment_by_OTM-1.png)

Share of tiles assigned to each OTM (bars) and cumulative share (line),
with OTMs ordered from most to fewest tiles; the dashed line marks 95%.
Only 5 of the 33 OTMs deployed describe more than half of the tiles in
the site.

2.  **Tiles are automatically matched to OTMs deployed with the same
    orientation.**

![Orientation of the OTM assigned to each tile (north is up). Tiles take
the orientation of the slope they are on without match_data() knowing
it: for example, tiles on the western slope are matched to OTMs facing
west.](predict_thermal_landscapes_files/figure-html/plot_microclimate_spatial_distribution-1.png)

Orientation of the OTM assigned to each tile (north is up). Tiles take
the orientation of the slope they are on without
[`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
knowing it: for example, tiles on the western slope are matched to OTMs
facing west.

## Predicting thermal landscapes

The final step of the `throne` workflow is to predict thermal
landscapes. To do this, the package includes the
`predict_thermal_landscape` function. Next, we discuss its inputs,
processes and output.

### Inputs

1.  **`otm_splines`**: a nested `tibble` obtained with
    `gen_otm_splines`.
2.  **`matches`**: a data set, obtained with `match_data` as discussed
    above, that associates the tiles of a study area with the OTMs that
    best describe their thermal dynamics.
3.  **`doy`**: the day (or days) of the year for which a prediction
    should be generated.
4.  **`mod`**: the minute (or minutes) of the day, in the `doy`
    specified, for which a prediction should be generated.

### Processes

`predict_thermal_landscape` then goes through the following general
steps:

1.  **Select the splines** of the OTMs present in `matches` and, among
    these, only those describing the OTMs on the `doy` specified.
2.  **Predict** the operative temperature of every OTM at the `mod` and
    `doy` specified.
3.  **Merge** the predictions with `matches` to obtain a predicted
    operative temperature for every tile.

### Output

The output of the function is a `data.frame` of predicted operative
temperatures. Since all the necessary calculations have been carried out
beforehand (generating the spline models, matching tiles and OTMs,
etc.), `predict_thermal_landscape` is relatively fast and lets users
**predict the entire thermal landscape of their site at any moment while
the OTMs were deployed**. For example, below is how to obtain a complete
thermal landscape prediction for every hour of `doy = 237` (i.e., 24
August):

``` r

# obtain prediction using system.time to show duration 
system.time(prediction_237 <- predict_thermal_landscape(matches = throne::matches, 
                                                        otm_splines = otms_splines, 
                                                        doy = 237, 
                                                        mod = seq(0,1440, by = 60))) # every hour)
```

    ##    user  system elapsed 
    ##    0.26    0.00    0.26

``` r

head(prediction_237)
```

    ##   otm_id      x       y coverage doy mod pred_op_temp
    ## 1  OTM01 275350 4416529      0.9 237   0     21.50141
    ## 2  OTM01 275350 4416529      0.9 237  60     21.27824
    ## 3  OTM01 275350 4416529      0.9 237 120     20.07036
    ## 4  OTM01 275350 4416529      0.9 237 180     19.05241
    ## 5  OTM01 275350 4416529      0.9 237 240     17.58155
    ## 6  OTM01 275350 4416529      0.9 237 300     17.03824

`predict_thermal_landscape` only predicts the temperature of a tile at
times when its OTM was logging temperatures, i.e., when the OTM took a
measurement within one sampling interval of that time. Splines are
therefore never extrapolated before an OTM started recording, after it
stopped or across gaps in its recordings. When predictions are removed
for this reason, the function reports what percentage of them was
removed.

We can plot this prediction with regular `ggplot2`:

``` r

prediction_237 |> 
  filter(mod %in% seq(6*60,21*60,by = 60)) |>
  filter(!is.na(mod)) |>
  ggplot(aes(x = x, y = y, fill = pred_op_temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma") +
  facet_wrap(~mod/60) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines")) +
  guides(fill = guide_colorbar(title = "Predicted operative temperature (°C)",
                               title.position = "top"))
```

![Thermal landscape predicted by predict_thermal_landscape() for day 237
(24 August), every hour from 06:00 to 21:00 (panel titles are hours of
the
day).](predict_thermal_landscapes_files/figure-html/plot_resoluts_of_predicting_thermal_landscape-1.png)

Thermal landscape predicted by
[`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md)
for day 237 (24 August), every hour from 06:00 to 21:00 (panel titles
are hours of the day).

The `predict_thermal_landscape` function has [unlimited
power](https://www.youtube.com/watch?v=SWwFogRQVnk) to provide complete
thermal landscape predictions at an unprecedented level of detail. To
showcase the entire `throne` workflow in action, next we present a case
study showing how to apply the method.

- [Previous: Correct flights
  data](https://ggcostoya.github.io/throne/articles/correct_flights_data.md)
- [Next: A worked
  example](https://ggcostoya.github.io/throne/articles/example.md)

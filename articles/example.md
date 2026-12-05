# A worked example: thermoregulation in high-elevation lizards

## Overview

In this vignette, we present a case study as a worked example of how to
apply the `throne` method. In this example, we look at the thermal
environment experienced by a population of western fence lizards
(*Sceloporus occidentalis*) living at approximately 2,400 m of elevation
in the Great Basin of northern Nevada, which was being studied through
mark–recapture. Following the `throne` method, we first describe our
field methods (the flights conducted, the deployment of operative
temperature models, etc.), then the analysis run in `R` with the
`throne` package, and finally offer some insights on how the `throne`
method could be used in ecological studies.

## Study area and organism

The population of western fence lizards in this example inhabits a
high-elevation outcrop in the Great Basin of northern Nevada. The site
is a mosaic of sagebrush and pinyon–juniper woodland interrupted by
rocky outcrops of varying sizes. The area of interest also has a marked
topographic heterogeneity, with a ridge along the north–south axis that
divides it into two slopes:

![Location of the study area in the Great Basin of northern Nevada. The
red rectangle marks the area of interest of this case
study.](images/c_study_area.png)

Location of the study area in the Great Basin of northern Nevada. The
red rectangle marks the area of interest of this case study.

![Topography of the study area. A ridge divides it into an east-facing
side with a gentle slope and a west-facing side with a steep slope that
becomes a cliff in places.](images/c_study_area_terrain.png)

Topography of the study area. A ridge divides it into an east-facing
side with a gentle slope and a west-facing side with a steep slope that
becomes a cliff in places.

The study organism is the western fence lizard (*Sceloporus
occidentalis*), a species native to the western US that is locally
abundant in the study area. This lizard is mostly seen on the rocky
outcrops that interrupt the landscape, which it uses to bask during the
day. This example focuses on 10 adult lizards that were followed through
mark–recapture during August 2022.

![A western fence lizard basking on a rock in the study area. The colour
combination painted on its side (blue–silver–pink) identifies the
individual in the field.](images/c_study_organism.png)

A western fence lizard basking on a rock in the study area. The colour
combination painted on its side (blue–silver–pink) identifies the
individual in the field.

## Field workflow

### Collect and process thermal images

We flew 3 flights over an area of ~95,000 m², overlapping with the areas
surveyed as part of the lizard mark–recapture. Two flights took place on
the same day (`08/04/2022`), at `07:55` and `11:21`, and a third one 2
days later, at `16:05`. Below is the metadata of all flights:

``` r

# specify folder where the package data is stored
folder <- "../../" # case_study_data/ sits at the root of the throne repository

# load the metadata file for all flights
load(paste(folder, "case_study_data/c_flights_metadata.RData", sep = ""))

# show metadata
c_flights_metadata
```

    ##    flight_id     date time_start time_end
    ## 1 c_flight_1 8/6/2022      16:05    16:28
    ## 2 c_flight_2 8/4/2022      11:21    11:45
    ## 3 c_flight_3 8/4/2022       7:55     8:19

All flights were processed with `Pix4D`, following the steps presented
in the [Collect and process thermal images
vignette](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.md),
to obtain 3 thermal orthomosaics (`.tif` files).

### Collect and process operative temperature data

We 3D printed 150 operative temperature models in ABS plastic with the
same shape and size as the western fence lizard, and painted them to
match its reflective properties. Inside each model, we placed a
Thermochron iButton logger set to record the temperature every 60
minutes. We deployed these OTMs randomly across the site since, at the
time, we did not have the expertise needed for a more informed
deployment. Fortunately, the sheer number of OTMs allowed us to capture
a wide enough range of microhabitats.

![One of the 150 operative temperature models used in this
study.](images/otm_model.png)

One of the 150 operative temperature models used in this study.

The OTM metadata file we assembled looked like this:

``` r

# load metadata file 
load(paste(folder, "case_study_data/c_otms_metadata.RData", sep = ""))

# show metadata 
c_otms_metadata
```

    ## # A tibble: 150 × 3
    ##    otm_id latitude longitude
    ##    <chr>     <dbl>     <dbl>
    ##  1 H1         39.7     -119.
    ##  2 H2         39.7     -119.
    ##  3 H3         39.7     -119.
    ##  4 H4         39.7     -119.
    ##  5 H5         39.7     -119.
    ##  6 H6         39.7     -119.
    ##  7 H7         39.7     -119.
    ##  8 H8         39.7     -119.
    ##  9 H9         39.7     -119.
    ## 10 H10        39.7     -119.
    ## # ℹ 140 more rows

## R workflow

### Reading and processing flights data

Following the `R` workflow of `throne`, the first step is to read and
process the flights data. An important part of this step is the
`resolution` argument, which sets the spatial resolution of the tiles of
the final thermal landscape prediction. In this example, we set
`resolution = 1.5`, which is representative of the microhabitat a lizard
might experience. We read and process the flights data with the
`rnp_flights_data` function as follows:

``` r

## The code below is an example of how to read and process the flights data, DO NOT RUN ##

# set files path
flight_files_path <- "x" # This would be a folder within the user's computer, not specified here

# read and process flights data (assuming that the metadata file is the one that was prevously loaded)
c_flights_data <- rnp_flights_data(path = flight_files_path,
                                   metadata = c_flights_metadata,
                                   resolution = 1.5)
```

The result is a flights data `tibble` with all the surface temperature
(`surf_temp`) measurements collected across all flights:

``` r

head(c_flights_data)
```

    ##            x       y surf_temp year doy mod_start mod_end
    ## 163 289237.2 4402770  7.102429 2022 218       965     988
    ## 164 289238.4 4402770 20.579145 2022 218       965     988
    ## 165 289239.6 4402770 20.628806 2022 218       965     988
    ## 166 289240.8 4402770 19.866348 2022 218       965     988
    ## 167 289242.0 4402770 20.161145 2022 218       965     988
    ## 168 289243.2 4402770 20.978074 2022 218       965     988

We can plot these data with `ggplot2` to already get a sense of the
thermal characteristics of the study area:

``` r

c_flights_data |>
  mutate(hour = sprintf("%02d:%02d", mod_start %/% 60, mod_start %% 60)) |>
  mutate(hour = fct_reorder(hour, mod_start)) |>
  ggplot(aes(x = x, y = y, fill = surf_temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma") +
  facet_grid(cols = vars(hour)) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines")) +
  guides(fill = guide_colorbar(title = "Surface temperature (°C)",
                               title.position = "top"))
```

![Surface temperature of the study area in the three flights; panel
titles are the time of each
flight.](example_files/figure-html/plot_c_flights_data-1.png)

Surface temperature of the study area in the three flights; panel titles
are the time of each flight.

### Reading and processing OTMs data

The next step is to read and process the data collected by the OTMs,
with the `rnp_otms_data` function. Before doing so, we should check the
structure of the raw OTM `.csv` files. In this example, they look like
this:

    ##     raw_date_time temp otm
    ## 1 6/13/2022 14:18 27.0 H22
    ## 2 6/13/2022 15:18 18.0 H22
    ## 3 6/13/2022 16:18 21.5 H22
    ## 4 6/13/2022 17:18 16.0 H22
    ## 5 6/13/2022 18:18 10.0 H22
    ## 6 6/13/2022 19:18  8.0 H22

Looking at this (and other) files, we can tell that there is no need to
skip any rows when reading them, so we can set the `rows_skip` argument
of `rnp_otms_data` to `0` to start reading from the first row. We can
also see that the `raw_data_time` column contains both the date and the
time of each measurement, so we should set the `date_col` argument to
`1`. We could also specify `time_col = 1`, but that is not necessary: if
no `time_col` is specified, `rnp_otms_data` assumes that
`time_col = date_col`. Lastly, the operative temperatures are stored in
the second column, so we should set the `op_temp_col` argument to `2`.
With this in mind, we can read and process the OTM data as follows:

``` r

## The code below is an example of how to read and process the flights data, DO NOT RUN ##

# specify the path to where the OTM .csv files are stored
otm_files_path <- "x" # This would be a folder within the user's computer, not specified here

# read and process OTMs data (using the metadata file that was previously loaded)
c_otms_data <- rnp_otms_data(path = otm_files_path,
                             metadata = c_otms_metadata,
                             rows_skip = 0,
                             date_col = 1, # same as time_col
                             op_temp_col = 2)
```

The result is an OTM data `tibble` with all the observations made by all
OTMs:

``` r

head(c_otms_data)
```

    ##   otm_id year doy  mod op_temp latitude longitude        x       y
    ## 1     H1 2022 164  850    17.0 39.74506 -119.4597 289251.9 4402355
    ## 2     H1 2022 164  910    15.0 39.74506 -119.4597 289251.9 4402355
    ## 3     H1 2022 164  970    17.0 39.74506 -119.4597 289251.9 4402355
    ## 4     H1 2022 164 1030    16.0 39.74506 -119.4597 289251.9 4402355
    ## 5     H1 2022 164 1090    15.5 39.74506 -119.4597 289251.9 4402355
    ## 6     H1 2022 164 1150    13.0 39.74506 -119.4597 289251.9 4402355

### Generate OTM spline models

Having read the OTM data, the next step is to fit **cubic spline
models** that describe the thermal dynamics of each OTM on each `doy` of
its deployment, with the `gen_otm_splines` function. A crucial input in
this step is the `knot_p` argument, which determines the “wiggliness” of
the spline models. [Choosing the appropriate `knot_p`
value](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.html#choosing-the-appropriate-knot_p-value)
depends on the recording frequency of the OTMs and on the thermal
properties of the organism of interest. Based on the thermal properties
of *Sceloporus occidentalis*, we would ideally want a spline model with
1 knot every 15 minutes, the typical time this lizard takes to acclimate
to a new temperature. However, our OTMs recorded only 1 observation per
hour. At such a low frequency, we want to preserve as much information
on the thermal fluctuations of the OTMs as possible, which is why
setting `knot_p = 1` works fine. To obtain the spline models, we simply
run:

``` r

c_otms_splines <- gen_otm_splines(otm_data = c_otms_data, knot_p = 1)
```

This returns a nested `tibble` with the model of each `otm_id` and `doy`
(in the `spline` column):

``` r

c_otms_splines
```

    ## # A tibble: 11,008 × 8
    ##    otm_id  year   doy latitude longitude       x        y spline    
    ##    <chr>  <dbl> <dbl>    <dbl>     <dbl>   <dbl>    <dbl> <list>    
    ##  1 H1      2022   164     39.7     -119. 289252. 4402355. <smth.spl>
    ##  2 H1      2022   165     39.7     -119. 289252. 4402355. <smth.spl>
    ##  3 H1      2022   166     39.7     -119. 289252. 4402355. <smth.spl>
    ##  4 H1      2022   167     39.7     -119. 289252. 4402355. <smth.spl>
    ##  5 H1      2022   168     39.7     -119. 289252. 4402355. <smth.spl>
    ##  6 H1      2022   169     39.7     -119. 289252. 4402355. <smth.spl>
    ##  7 H1      2022   170     39.7     -119. 289252. 4402355. <smth.spl>
    ##  8 H1      2022   171     39.7     -119. 289252. 4402355. <smth.spl>
    ##  9 H1      2022   172     39.7     -119. 289252. 4402355. <smth.spl>
    ## 10 H1      2022   173     39.7     -119. 289252. 4402355. <smth.spl>
    ## # ℹ 10,998 more rows

### Correcting flight data

The next step of the `throne` workflow is to correct the flights data
with the OTM data, using the `correct_flights_data` function. We specify
that we want a time correction (`time_correction = TRUE`) using the mean
bias (`time_correction_metric = "mean"`), but no flight-specific
correction (`flight_specific_correction = FALSE`):

``` r

c_flights_data_corr <- correct_flights_data(flights_data = c_flights_data, 
                                            otm_splines = c_otms_splines,
                                            time_correction = TRUE,
                                            time_correction_metric = "mean",
                                            flight_specific_correction = FALSE)
```

    ## Warning: OTM(s) more than one tile away from the flights were dropped: H104,
    ## H105, H107, H108, H109, H111, H112, H113, H114, H115, H116, H117, H118, H120,
    ## H121, H123, H127, H129, H13, H130, H131, H134, H14, H140, H141, H143, H146,
    ## H147, H148, H149, H15, H16, H18, H2, H22, H27, H35, H38, H44, H52, H56, H60,
    ## H62, H66, H82, H85, H9

We can visualize the effect of the correction by comparing the corrected
flights with the original ones:

``` r

# combine the flights before and after correction
bind_rows(
  c_flights_data |> mutate(stage = "Before correction",
                           temp = surf_temp),
  c_flights_data_corr |> mutate(stage = "After correction",
                                temp = op_temp)) |>
  mutate(stage = fct_inorder(stage)) |>
  mutate(hour = sprintf("%02d:%02d", mod_start %/% 60, mod_start %% 60)) |>
  mutate(hour = fct_reorder(hour, mod_start)) |>
  ggplot(aes(x = x, y = y, fill = temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma") +
  facet_grid(rows = vars(stage), cols = vars(hour), switch = "y") +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines"),
        strip.placement = "outside") +
  guides(fill = guide_colorbar(title = "Temperature (°C)", title.position = "top"))
```

![The three flights before (top: surface temperature) and after (bottom:
operative temperature) correction with correct_flights_data(), using the
time correction with the mean bias and no flight-specific
correction.](example_files/figure-html/plot_comparison_pre-post_flight_correction-1.png)

The three flights before (top: surface temperature) and after (bottom:
operative temperature) correction with
[`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md),
using the time correction with the mean bias and no flight-specific
correction.

### Match flight to OTM data

The last step before predicting thermal landscapes is to match the
thermal dynamics of each tile of the corrected flights data to those of
an OTM, with the `match_data` function. This function needs two
user-specific inputs: `coverage_per` and `error_max`. The first one sets
the share of flights in which a tile must be covered to be considered in
the matching. Our flights overlapped particularly well:

``` r

c_flights_data_corr |>
  group_by(y, x) |>
  summarise(coverage_per = 100*(n()/3)) |>
  mutate(coverage_per = ifelse(coverage_per > 100, 100, coverage_per)) |>
  ggplot(aes(x = x, y = y)) +
  geom_raster(aes(fill = coverage_per)) +
  guides(fill = guide_colorbar(title = "Coverage (%)")) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank())
```

![Coverage of each tile across the three flights. Most of the site was
covered by all three
flights.](example_files/figure-html/plot_coverage_across_flights-1.png)

Coverage of each tile across the three flights. Most of the site was
covered by all three flights.

In our case, we can set `coverage_per = 1` to make sure that only the
areas covered by all flights are considered, although with a larger
number of flights we would recommend `coverage_per = 0.9`. The second
input (`error_max`) sets the maximum mean absolute error allowed between
the thermal dynamics of a tile and those of its OTM. If the mean
absolute difference between a tile and the OTM that best describes it is
larger than `error_max`, the tile is not matched to any OTM and is left
out. Here, we follow our own recommendations and set `error_max = 5`. We
can now run `match_data` as follows:

``` r

c_matches <- match_data(flights_data = c_flights_data_corr, otm_splines = c_otms_splines, coverage_per = 1, error_max = 5)
```

The result is a matches `tibble` with the OTM that best describes the
dynamics of each tile of the site:

``` r

head(c_matches)
```

    ##            x       y coverage      error otm_id
    ## 63  289065.6 4402654        1 11.8962132   H129
    ## 114 289066.8 4402654        1  1.5364074    H39
    ## 184 289068.0 4402654        1  0.4646073    H89
    ## 220 289068.0 4402686        1 10.3619358    H93
    ## 279 289069.2 4402654        1  0.2772866    H49
    ## 328 289069.2 4402686        1  2.7483973    H32

We can visualize the results of the matching as shown below:

![OTM assigned to each tile by match_data(); each colour is a different
OTM. Without any user input, the matching picked up the topography of
the site, assigning different OTMs to the east- and west-facing sides of
the ridge that divides
it.](example_files/figure-html/plot_assigned_OTM_id_map-1.png)

OTM assigned to each tile by
[`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md);
each colour is a different OTM. Without any user input, the matching
picked up the topography of the site, assigning different OTMs to the
east- and west-facing sides of the ridge that divides it.

![Matching error of each tile: the mean absolute difference between its
temperatures and those of its OTM (tiles with errors of 10 °C or more
are not shown). The error was generally low, and very few tiles exceeded
error_max = 5 and were left without an
OTM.](example_files/figure-html/plot_matching_error-1.png)

Matching error of each tile: the mean absolute difference between its
temperatures and those of its OTM (tiles with errors of 10 °C or more
are not shown). The error was generally low, and very few tiles exceeded
`error_max = 5` and were left without an OTM.

### Predicting thermal landscapes

Using all the above, we can finally predict the thermal landscapes of
the site with the `predict_thermal_landscape` function. As an example,
below we predict the thermal landscape every hour between 06:00
(`mod = 360`) and 21:00 (`mod = 1260`) on 10 August (`doy = 222`). To
obtain this prediction, we simply run:

``` r

example_prediction <- predict_thermal_landscape(
  matches = c_matches, 
  otm_splines = c_otms_splines,
  doy = 222,
  mod = seq(360,1260, by = 60))
```

We can visualize some of these predictions as follows:

``` r

example_prediction |>
  filter(!is.na(mod)) |>
  filter(mod %in% c(6*60, 9*60, 13*60, 19*60)) |>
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

![Predicted operative temperature of the site on 10 August (doy = 222)
at 06:00, 09:00, 13:00 and 19:00 (panel titles are hours of the day).
Blank tiles could not be matched to any
OTM.](example_files/figure-html/visualize_thermal_landscape_prediction-1.png)

Predicted operative temperature of the site on 10 August (`doy = 222`)
at 06:00, 09:00, 13:00 and 19:00 (panel titles are hours of the day).
Blank tiles could not be matched to any OTM.

## Ecological application of the method

Once we have predicted the thermal landscape, we can use it to infer
characteristics of the thermal environment experienced by the organism
of interest. As an example, here we combine the thermal landscape
prediction with the home ranges of 10 lizards of our population. Below
is the mark–recapture data set we use:

``` r

lizard_mr
```

    ## # A tibble: 36 × 7
    ##    id    sex    year   doy   mod        y       x
    ##    <chr> <chr> <int> <dbl> <dbl>    <dbl>   <dbl>
    ##  1 H005  M      2022   175   720 4402397. 289268.
    ##  2 H005  M      2022   200   767 4402413. 289264.
    ##  3 H005  M      2022   173   678 4402417. 289269.
    ##  4 H005  M      2022   180   720 4402415. 289295.
    ##  5 H009  M      2022   193   704 4402510. 289395.
    ##  6 H009  M      2022   216   630 4402492. 289327.
    ##  7 H009  M      2022   173   753 4402553. 289316.
    ##  8 H009  M      2022   214   784 4402560. 289324.
    ##  9 H020  M      2023   166   765 4402683. 289237.
    ## 10 H020  M      2022   195   774 4402683. 289234.
    ## # ℹ 26 more rows

Our spatially explicit mark–recapture data allow us to estimate the home
range of each individual as a minimum convex polygon. As an example, we
can plot the home range of each individual on top of the thermal
landscape predicted for 10:00:

``` r

ggplot() +
  geom_raster(data = example_prediction |> filter(mod == 10*60),
              aes(x = x, y = y, fill = pred_op_temp)) +
  scale_fill_viridis(option = "magma") +
  geom_polygon(data = lizard_mr,
               aes(x = x, y = y, group = id),
               fill = NA, col = "white", linewidth = 0.8) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank()) +
  guides(fill = guide_colorbar(title = "Predicted operative\ntemperature (°C)"))
```

![Home ranges of the 10 lizards (white outlines; minimum convex polygons
from the mark–recapture data) on top of the thermal landscape predicted
for
10:00.](example_files/figure-html/plot_lizard_territories_on_top_of_thermal_landscape-1.png)

Home ranges of the 10 lizards (white outlines; minimum convex polygons
from the mark–recapture data) on top of the thermal landscape predicted
for 10:00.

We can then calculate the predicted operative temperatures experienced
by each individual within its home range. To do so, we keep the tiles
whose centre falls inside the minimum convex polygon of each lizard,
using the `terra` package (which `throne` already depends on):

``` r

# tile centres of the prediction as spatial points
tiles <- unique(example_prediction[, c("x", "y")])
tiles_points <- terra::vect(as.data.frame(tiles), geom = c("x", "y"))

# get unique lizard id list
lizard_list <- unique(lizard_mr$id)

# filter the prediction for the tiles within each lizard's home range
example_pred_lizards <- lapply(lizard_list, function(lizard){

  # home range polygon of the lizard (vertices of its minimum convex polygon)
  lizard_polygon <- lizard_mr |> filter(id == lizard)
  home_range <- terra::vect(as.matrix(lizard_polygon[, c("x", "y")]), type = "polygons")

  # tiles whose centre falls inside the home range
  inside <- terra::is.related(tiles_points, home_range, "intersects")
  home_range_tiles <- tiles[inside, ]

  # thermal landscape prediction for those tiles
  example_prediction |>
    inner_join(home_range_tiles, by = c("x", "y")) |>
    mutate(id = lizard) |>
    select(id, y, x, mod, pred_op_temp)
})
example_pred_lizards <- do.call(rbind, example_pred_lizards)
```

Each tile is 1.2 × 1.2 m, so the area of the tiles selected for each
lizard (`tiles_area_m2`) closely matches the area of its home range
polygon (`mcp_area_m2`, calculated with the shoelace formula from its
vertices):

``` r

# area of each home range polygon
mcp_areas <- lizard_mr |>
  group_by(id) |>
  summarise(mcp_area_m2 = abs(sum(x * lead(y, default = first(y)) -
                                    lead(x, default = first(x)) * y)) / 2)

# area covered by the tiles selected within each home range
example_pred_lizards |>
  distinct(id, x, y) |>
  count(id, name = "tiles") |>
  mutate(tiles_area_m2 = tiles * 1.2^2) |>
  left_join(mcp_areas, by = "id")
```

    ##      id tiles tiles_area_m2 mcp_area_m2
    ## 1  H005   214        308.16   308.42017
    ## 2  H009  1833       2639.52  2641.04968
    ## 3  H020   374        538.56   536.86450
    ## 4  H026    40         57.60    59.01868
    ## 5  H032   155        223.20   224.64185
    ## 6  H065   878       1264.32  1253.17151
    ## 7  H097   141        203.04   203.70740
    ## 8  H117    80        115.20   116.13318
    ## 9  H134   117        168.48   168.96130
    ## 10 H137    73        105.12    99.94897

Here, home ranges are estimated as minimum convex polygons, the simplest
home-range estimator. Other estimators (e.g., kernel density or local
convex hulls) can be used in the same way: once the home range is a
polygon, the tiles within it are selected as above. For more on these
methods, see [“Using Spatial Data with
R”](https://cengel.github.io/R-spatial/).

We can visualize the mean predicted operative temperature experienced by
each individual within its home range as follows:

``` r

example_pred_lizards |>
  ggplot(aes(x = pred_op_temp, y = id)) +
  stat_summary(aes(col = id), linewidth = 1, size = 0.8) +
  ylab("Lizard ID") + xlab("Mean daytime operative temperature within home range (°C)") +
  theme(legend.position = "none")
```

![Mean daytime operative temperature (± standard error) within the home
range of each
lizard.](example_files/figure-html/plot_average_daytime_op_temp_in_each_lizard_territory-1.png)

Mean daytime operative temperature (± standard error) within the home
range of each lizard.

As seen above, individuals experience substantially different thermal
environments on average, but how does this change over the day?

``` r

example_pred_lizards |>
  ggplot(aes(x = mod/60, y = pred_op_temp)) +
  stat_summary(aes(col = id), geom = "line", linewidth = 1.2, alpha = 0.6) +
  stat_summary(geom = "line", col = "black", linewidth = 1.6) +
  ylab("Mean operative temperature\nwithin home range (°C)") +
  xlab("Hour of the day") +
  labs(colour = "Lizard ID")
```

![Mean operative temperature within the home range of each lizard
(coloured lines) and across all lizards (black line), by hour of the
day.](example_files/figure-html/plot_mean_operative_temp_in_lizard_territory_by_hour_of_the_day-1.png)

Mean operative temperature within the home range of each lizard
(coloured lines) and across all lizards (black line), by hour of the
day.

Lastly, we can consider the ecological relevance of the different
conditions experienced by each individual by looking at the percentage
of its home range within the **preferred temperature range**
($`T_{pref}`$) of the species, between 30 and 35 °C. We can visualize
this percentage by hour of the day as follows:

``` r

example_pred_lizards |>
  mutate(at_tpref = ifelse(pred_op_temp >= 30 & pred_op_temp <= 35, 1, 0)) |>
  group_by(mod, id) |> summarise(at_tpref = mean(at_tpref, na.rm = TRUE)) |>
  ggplot(aes(x = mod / 60, y = at_tpref * 100)) +
  geom_line(aes(col = id), linewidth = 1.2, alpha = 0.6) +
  stat_summary(geom = "line", col = "black", linewidth = 1.6) +
  ylab("% of home range within 30–35 °C") +
  xlab("Hour of the day") +
  labs(colour = "Lizard ID")
```

![Percentage of the home range of each lizard (coloured lines) within
the preferred temperature range of the species (30–35 °C), and the mean
across lizards (black line), by hour of the
day.](example_files/figure-html/plot_percentage_of_home_range_within_thermal_optima_range-1.png)

Percentage of the home range of each lizard (coloured lines) within the
preferred temperature range of the species (30–35 °C), and the mean
across lizards (black line), by hour of the day.

Individuals differ substantially in the percentage of their home range
that falls within their preferred temperature range. This information
can be used to infer the potential impact of the thermal landscape on
the fitness of each individual.

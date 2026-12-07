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
mark–recapture during the summers of 2022 and 2023.

![A western fence lizard basking on a rock in the study area. The colour
combination painted on its side (blue–silver–pink) identifies the
individual in the field.](images/c_study_organism.png)

A western fence lizard basking on a rock in the study area. The colour
combination painted on its side (blue–silver–pink) identifies the
individual in the field.

## Field workflow

### Collect and process thermal images

We flew 6 flights over an area of ~128,000 m², overlapping with most of
the area surveyed as part of the lizard mark–recapture. The flights
spread over the 2023 activity season of the lizards, from June to
September: two took place on the same day (`06/14/2023`), at `11:04` and
`12:44`, and the other four on `06/06/2023`, `07/12/2023`, `08/10/2023`
and `09/17/2023`, all in the morning or around midday. Below is the
metadata of all flights:

``` r

# specify folder where the package data is stored
folder <- "../../" # case_study_data/ sits at the root of the throne repository

# load the metadata file for all flights
load(paste(folder, "case_study_data/c_flights_metadata.RData", sep = ""))

# show metadata
c_flights_metadata
```

    ##             flight_id      date time_start time_end
    ## 1      HE_S3_06062023  6/6/2023       9:03     9:12
    ## 2 HE_S3_06142023_11AM 6/14/2023      11:04    11:15
    ## 3 HE_S3_06142023_12PM 6/14/2023      12:44    12:54
    ## 4      HE_S3_07122023 7/12/2023       9:08     9:16
    ## 5      HE_S3_08102023 8/10/2023       9:50    10:00
    ## 6      HE_S3_09172023 9/17/2023      12:30    12:39

All flights were processed with `Pix4D`, following the steps presented
in the [Collect and process thermal images
vignette](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.md),
to obtain 6 thermal orthomosaics (`.tif` files).

### Collect and process operative temperature data

We 3D printed 90 operative temperature models in ABS plastic with the
same shape and size as the western fence lizard, and painted them to
match its reflective properties. Inside each model, we placed a
Thermochron iButton logger set to record the temperature every 50
minutes. We divided the site into 9 sectors and, within each sector,
placed one OTM in each of the 10 microhabitats available to the lizards:
in the open (`free_1` and `free_2`), on the ground, under a bush, in a
tree, in a rock crevice and on the north-, east-, south- and west-facing
sides of rocks (`rock_n`, `rock_e`, `rock_s` and `rock_w`). The OTMs
were deployed on 22 May 2023, retrieved on 1 August to download their
data, redeployed on 2 August and retrieved for good on 26 September.

![One of the 90 operative temperature models used in this
study.](images/otm_model.png)

One of the 90 operative temperature models used in this study.

We left out the OTMs placed in crevices, since the drone cannot see
inside them and their temperatures can never be matched to those of a
tile, as well as those whose loggers failed or were lost. The metadata
of the remaining 75 OTMs looks like this:

``` r

# load metadata file 
load(paste(folder, "case_study_data/c_otms_metadata.RData", sep = ""))

# show metadata 
c_otms_metadata
```

    ##    otm_id sector microhabitat latitude longitude elevation
    ## 1     H12      1       free_2 39.74869 -119.4601   2422.90
    ## 2     H17      1       rock_w 39.74909 -119.4602   2411.26
    ## 3     H24      1         tree 39.74926 -119.4607   2403.09
    ## 4     H35      1       rock_n 39.74878 -119.4602   2417.55
    ## 5     H44      1       free_1 39.74881 -119.4606   2408.07
    ## 6      H6      1       rock_s 39.74930 -119.4608   2401.15
    ## 7     H62      1       rock_e 39.74885 -119.4605   2408.46
    ## 8     H81      1       ground 39.74878 -119.4604   2411.65
    ## 9     H88      1         bush 39.74906 -119.4605   2407.16
    ## 10    H10      2       rock_s 39.74822 -119.4600   2416.36
    ## 11    H19      2         bush 39.74891 -119.4598   2421.32
    ## 12    H21      2       free_2 39.74918 -119.4598   2423.42
    ## 13    H23      2       ground 39.74878 -119.4599   2421.89
    ## 14    H29      2       rock_n 39.74838 -119.4599   2422.55
    ## 15    H30      2       rock_w 39.74812 -119.4600   2415.61
    ## 16    H45      2         tree 39.74860 -119.4599   2423.55
    ## 17     H8      2       rock_e 39.74845 -119.4601   2423.35
    ## 18     H9      2       free_1 39.74866 -119.4597   2424.44
    ## 19    H27      3       rock_s 39.74794 -119.4603   2407.66
    ## 20     H4      3       free_1 39.74755 -119.4605   2401.47
    ## 21    H41      3       rock_n 39.74771 -119.4602   2408.62
    ## 22    H46      3         bush 39.74766 -119.4604   2402.21
    ## 23    H54      3         tree 39.74802 -119.4605   2404.14
    ## 24    H60      3       rock_w 39.74774 -119.4603   2406.67
    ## 25    H73      3       ground 39.74770 -119.4599   2414.05
    ## 26    H86      3       rock_e 39.74779 -119.4605   2402.00
    ## 27     H2      4       rock_w 39.74851 -119.4593   2423.89
    ## 28    H22      4       ground 39.74796 -119.4592   2415.94
    ## 29    H32      4         tree 39.74799 -119.4589   2415.89
    ## 30    H33      4         bush 39.74807 -119.4589   2418.46
    ## 31    H40      4       rock_n 39.74847 -119.4588   2421.71
    ## 32    H43      4       free_2 39.74832 -119.4586   2422.14
    ## 33     H5      4       rock_s 39.74858 -119.4590   2422.43
    ## 34    H79      4       free_1 39.74841 -119.4592   2421.97
    ## 35    H50      5         tree 39.74796 -119.4583   2421.97
    ## 36    H57      5       free_1 39.74792 -119.4586   2415.38
    ## 37    H59      5       rock_e 39.74812 -119.4581   2420.02
    ## 38    H63      5       free_2 39.74772 -119.4580        NA
    ## 39    H67      5       rock_n 39.74825 -119.4579   2416.37
    ## 40    H71      5       rock_w 39.74800 -119.4584   2421.70
    ## 41    H82      5         bush 39.74762 -119.4585   2409.58
    ## 42    H89      5       ground 39.74761 -119.4584   2409.29
    ## 43    H36      6       rock_w 39.74696 -119.4581   2403.87
    ## 44    H48      6       rock_n 39.74671 -119.4577   2396.97
    ## 45    H49      6       rock_s 39.74648 -119.4580   2393.74
    ## 46    H64      6       free_1 39.74657 -119.4581   2395.05
    ## 47    H65      6       free_2 39.74663 -119.4580   2395.62
    ## 48    H69      6       ground 39.74642 -119.4579   2391.32
    ## 49    H72      6       rock_e 39.74661 -119.4575   2388.56
    ## 50    H74      6         bush 39.74708 -119.4579   2403.87
    ## 51    H76      6         tree 39.74731 -119.4579   2407.73
    ## 52    H16      7         tree 39.74678 -119.4588   2400.44
    ## 53    H28      7         bush 39.74711 -119.4587   2403.94
    ## 54    H34      7       free_2 39.74711 -119.4591   2410.05
    ## 55    H39      7       free_1 39.74650 -119.4587   2396.47
    ## 56    H56      7       rock_s 39.74698 -119.4588   2403.18
    ## 57    H75      7       ground 39.74662 -119.4587   2400.35
    ## 58    H77      7       rock_e 39.74699 -119.4587   2401.94
    ## 59    H78      7       rock_w 39.74702 -119.4586   2401.24
    ## 60    H13      8       rock_s 39.74650 -119.4598   2408.25
    ## 61    H26      8         tree 39.74678 -119.4601   2414.84
    ## 62    H37      8       free_2 39.74624 -119.4598   2408.80
    ## 63    H47      8       rock_n 39.74656 -119.4600   2413.79
    ## 64    H61      8       rock_e 39.74680 -119.4599   2410.40
    ## 65    H70      8       free_1 39.74668 -119.4600   2414.21
    ## 66    H85      8         bush 39.74636 -119.4597   2406.17
    ## 67    H87      8       ground 39.74664 -119.4601   2414.34
    ## 68    H11      9       free_2 39.74589 -119.4596   2410.62
    ## 69    H14      9       rock_w 39.74529 -119.4596   2417.52
    ## 70     H3      9         tree 39.74533 -119.4596   2417.78
    ## 71    H38      9       rock_e 39.74580 -119.4594   2409.13
    ## 72    H42      9       free_1 39.74526 -119.4595   2415.05
    ## 73    H51      9         bush 39.74572 -119.4595   2410.38
    ## 74    H68      9       rock_s 39.74540 -119.4595   2413.35
    ## 75    H90      9       rock_n 39.74601 -119.4593   2405.87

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

    ##          x       y surf_temp year doy mod_start mod_end
    ## 1 289194.0 4402694 -3.760167 2023 157       543     552
    ## 2 289195.2 4402694 -4.806279 2023 157       543     552
    ## 3 289149.6 4402693 -5.457913 2023 157       543     552
    ## 4 289150.8 4402693 -6.301333 2023 157       543     552
    ## 5 289152.0 4402693 -5.530812 2023 157       543     552
    ## 6 289153.2 4402693 -4.836901 2023 157       543     552

We can plot these data with `ggplot2` to already get a sense of the
thermal characteristics of the study area:

``` r

c_flights_data |>
  mutate(flight = paste(format(as.Date(doy - 1, origin = "2023-01-01"), "%d %b"),
                        sprintf("%02d:%02d", mod_start %/% 60, mod_start %% 60))) |>
  mutate(flight = fct_reorder(flight, doy * 1440 + mod_start)) |>
  ggplot(aes(x = x, y = y, fill = surf_temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma") +
  facet_wrap(~ flight, ncol = 3) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines")) +
  guides(fill = guide_colorbar(title = "Surface temperature (°C)",
                               title.position = "top"))
```

![Surface temperature of the study area in the six flights; panel titles
are the date and time of each
flight.](example_files/figure-html/plot_c_flights_data-1.png)

Surface temperature of the study area in the six flights; panel titles
are the date and time of each flight.

### Reading and processing OTMs data

The next step is to read and process the data collected by the OTMs,
with the `rnp_otms_data` function. Before doing so, we should check the
structure of the OTM `.csv` files. The iButtons export each deployment
to its own `.csv` file, with a 14-line header describing the mission
before the measurements. As our OTMs were deployed twice, we first
merged the two files of each OTM into a single one, keeping only the
measurements taken between the day after each deployment and the day
before each retrieval, when the OTMs were in place. The code for this
step is in `case_study_data/prep_data_case_study.R`. After merging, the
OTM files look like this:

    ##          date_time temp
    ## 1 05/23/2023 10:22 22.0
    ## 2 05/23/2023 11:12 24.5
    ## 3 05/23/2023 12:02 22.5
    ## 4 05/23/2023 12:52 22.5
    ## 5 05/23/2023 13:42 22.5
    ## 6 05/23/2023 14:32 21.0

Looking at this (and other) files, we can tell that there is no need to
skip any rows when reading them, so we can set the `rows_skip` argument
of `rnp_otms_data` to `0` to start reading from the first row. We can
also see that the `date_time` column contains both the date and the time
of each measurement, so we should set the `date_col` argument to `1`. We
could also specify `time_col = 1`, but that is not necessary: if no
`time_col` is specified, `rnp_otms_data` assumes that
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

    ##   otm_id year doy mod op_temp sector microhabitat latitude longitude elevation
    ## 1    H10 2023 143 630    25.0      2       rock_s 39.74822   -119.46   2416.36
    ## 2    H10 2023 143 680    25.5      2       rock_s 39.74822   -119.46   2416.36
    ## 3    H10 2023 143 730    26.5      2       rock_s 39.74822   -119.46   2416.36
    ## 4    H10 2023 143 780    25.0      2       rock_s 39.74822   -119.46   2416.36
    ## 5    H10 2023 143 830    25.5      2       rock_s 39.74822   -119.46   2416.36
    ## 6    H10 2023 143 880    29.0      2       rock_s 39.74822   -119.46   2416.36
    ##          x       y
    ## 1 289233.7 4402707
    ## 2 289233.7 4402707
    ## 3 289233.7 4402707
    ## 4 289233.7 4402707
    ## 5 289233.7 4402707
    ## 6 289233.7 4402707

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
to a new temperature. However, our OTMs recorded only 1 observation
every 50 minutes. At such a low frequency, we want to preserve as much
information on the thermal fluctuations of the OTMs as possible, which
is why setting `knot_p = 1` works fine. To obtain the spline models, we
simply run:

``` r

c_otms_splines <- gen_otm_splines(otm_data = c_otms_data, knot_p = 1)
```

This returns a nested `tibble` with the model of each `otm_id` and `doy`
(in the `spline` column). Some OTMs did not record on every day with a
flight, because their logger stopped or because they were deployed only
once. When matching, these OTMs would be compared with each tile over
fewer flights than the rest, so we keep only the 65 OTMs with a spline
model on every day with a flight:

``` r

# days of the year with a flight
flight_doys <- unique(c_flights_data$doy)

# keep OTMs with a spline model on every day with a flight
c_otms_splines <- c_otms_splines |>
  group_by(otm_id) |>
  filter(all(flight_doys %in% doy[!is.na(spline)])) |>
  ungroup()
```

The resulting splines look like this:

``` r

c_otms_splines
```

    ## # A tibble: 8,054 × 11
    ##    otm_id  year   doy sector microhabitat latitude longitude elevation       x
    ##    <chr>  <dbl> <dbl>  <int> <chr>           <dbl>     <dbl>     <dbl>   <dbl>
    ##  1 H10     2023   143      2 rock_s           39.7     -119.     2416. 289234.
    ##  2 H10     2023   144      2 rock_s           39.7     -119.     2416. 289234.
    ##  3 H10     2023   145      2 rock_s           39.7     -119.     2416. 289234.
    ##  4 H10     2023   146      2 rock_s           39.7     -119.     2416. 289234.
    ##  5 H10     2023   147      2 rock_s           39.7     -119.     2416. 289234.
    ##  6 H10     2023   148      2 rock_s           39.7     -119.     2416. 289234.
    ##  7 H10     2023   149      2 rock_s           39.7     -119.     2416. 289234.
    ##  8 H10     2023   150      2 rock_s           39.7     -119.     2416. 289234.
    ##  9 H10     2023   151      2 rock_s           39.7     -119.     2416. 289234.
    ## 10 H10     2023   152      2 rock_s           39.7     -119.     2416. 289234.
    ## # ℹ 8,044 more rows
    ## # ℹ 2 more variables: y <dbl>, spline <list>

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

    ## Warning: OTM(s) more than one tile away from the flights were dropped: H10,
    ## H12, H17, H19, H2, H21, H23, H29, H35, H40, H43, H44, H45, H48, H5, H6, H62,
    ## H69, H74, H79, H8, H81, H88, H9

`correct_flights_data` warns that some OTMs were dropped: these OTMs lie
outside the area covered by the flights, so there is no tile to compare
them with when estimating the correction. They are only left out of the
correction, and are still used to match the tiles below. We can
visualize the effect of the correction by comparing the corrected
flights with the original ones:

``` r

# combine the flights before and after correction
bind_rows(
  c_flights_data |> mutate(stage = "Before correction",
                           temp = surf_temp),
  c_flights_data_corr |> mutate(stage = "After correction",
                                temp = op_temp)) |>
  mutate(stage = fct_inorder(stage)) |>
  mutate(flight = paste(format(as.Date(doy - 1, origin = "2023-01-01"), "%d %b"),
                        sprintf("%02d:%02d", mod_start %/% 60, mod_start %% 60))) |>
  mutate(flight = fct_reorder(flight, doy * 1440 + mod_start)) |>
  ggplot(aes(x = x, y = y, fill = temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma") +
  facet_grid(rows = vars(stage), cols = vars(flight), switch = "y") +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines"),
        strip.placement = "outside") +
  guides(fill = guide_colorbar(title = "Temperature (°C)", title.position = "top"))
```

![The six flights before (top: surface temperature) and after (bottom:
operative temperature) correction with correct_flights_data(), using the
time correction with the mean bias and no flight-specific correction.
Panel titles are the date and time of each
flight.](example_files/figure-html/plot_comparison_pre-post_flight_correction-1.png)

The six flights before (top: surface temperature) and after (bottom:
operative temperature) correction with
[`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md),
using the time correction with the mean bias and no flight-specific
correction. Panel titles are the date and time of each flight.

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
  summarise(coverage_per = 100*(n()/6)) |>
  mutate(coverage_per = ifelse(coverage_per > 100, 100, coverage_per)) |>
  ggplot(aes(x = x, y = y)) +
  geom_raster(aes(fill = coverage_per)) +
  guides(fill = guide_colorbar(title = "Coverage (%)")) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank())
```

![Coverage of each tile across the six flights. Almost all of the site
was covered by all six flights; only a thin strip along its edges was
missed by some of
them.](example_files/figure-html/plot_coverage_across_flights-1.png)

Coverage of each tile across the six flights. Almost all of the site was
covered by all six flights; only a thin strip along its edges was missed
by some of them.

Here, we follow our own recommendation and set `coverage_per = 0.9`.
With six flights, this means that a tile must be covered by all of them
to be considered, since a tile missed by a single flight has a coverage
of 5/6 (83%). The second input (`error_max`) sets the maximum mean
absolute error allowed between the thermal dynamics of a tile and those
of its OTM. If the mean absolute difference between a tile and the OTM
that best describes it is larger than `error_max`, the tile is not
matched to any OTM and is left out. Here, we also follow our own
recommendations and set `error_max = 5`. We can now run `match_data` as
follows:

``` r

c_matches <- match_data(flights_data = c_flights_data_corr, otm_splines = c_otms_splines, coverage_per = 0.9, error_max = 5)
```

The result is a matches `tibble` with the OTM that best describes the
dynamics of each tile of the site:

``` r

head(c_matches)
```

    ##          x       y coverage    error otm_id
    ## 1 289087.2 4402423        1 1.840224    H26
    ## 2 289087.2 4402424        1 1.929732    H50
    ## 3 289087.2 4402426        1 2.293020    H50
    ## 4 289087.2 4402427        1 1.712268     H3
    ## 5 289087.2 4402428        1 1.500413    H26
    ## 6 289087.2 4402429        1 1.868286    H50

We can visualize the results of the matching as shown below:

![OTM assigned to each tile by match_data(); each colour is a different
OTM. Many OTMs have similar thermal dynamics, so neighbouring tiles are
often matched to different OTMs, but the matching still picks up broad
patterns of the site, such as the different OTMs assigned to the east-
and west-facing sides of the ridge that divides
it.](example_files/figure-html/plot_assigned_OTM_id_map-1.png)

OTM assigned to each tile by
[`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md);
each colour is a different OTM. Many OTMs have similar thermal dynamics,
so neighbouring tiles are often matched to different OTMs, but the
matching still picks up broad patterns of the site, such as the
different OTMs assigned to the east- and west-facing sides of the ridge
that divides it.

![Matching error of each tile: the mean absolute difference between its
temperatures and those of its OTM (tiles with errors of 10 °C or more
are not shown). The error was generally low, around 2 °C, and almost no
tiles (0.01%) exceeded error_max = 5 and were left without an
OTM.](example_files/figure-html/plot_matching_error-1.png)

Matching error of each tile: the mean absolute difference between its
temperatures and those of its OTM (tiles with errors of 10 °C or more
are not shown). The error was generally low, around 2 °C, and almost no
tiles (0.01%) exceeded `error_max = 5` and were left without an OTM.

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
prediction with the home ranges of 10 lizards of our population. The
home ranges of 2 of them (`H020` and `H032`) lie at the northern edge of
the study area, outside the area covered by the flights, so the analyses
below include the other 8. Below is the mark–recapture data set we use:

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

![Home ranges of the 8 lizards within the area covered by the flights
(white outlines; minimum convex polygons from the mark–recapture data)
on top of the thermal landscape predicted for
10:00.](example_files/figure-html/plot_lizard_territories_on_top_of_thermal_landscape-1.png)

Home ranges of the 8 lizards within the area covered by the flights
(white outlines; minimum convex polygons from the mark–recapture data)
on top of the thermal landscape predicted for 10:00.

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
polygon (for `H009`, part of whose home range lies just outside the
flights, it is slightly smaller) (`mcp_area_m2`, calculated with the
shoelace formula from its vertices):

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

    ##     id tiles tiles_area_m2 mcp_area_m2
    ## 1 H005   214        308.16   308.42017
    ## 2 H009  1774       2554.56  2641.04968
    ## 3 H026    40         57.60    59.01868
    ## 4 H065   878       1264.32  1253.17151
    ## 5 H097   141        203.04   203.70740
    ## 6 H117    80        115.20   116.13318
    ## 7 H134   117        168.48   168.96130
    ## 8 H137    73        105.12    99.94897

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

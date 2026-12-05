# Reading and processing flight data

## Overview

The goal of this vignette is to illustrate how the `rnp_flights_data`
(**r**ead a**n**d **p**rocess flights data) function of `throne` works.
This function turns the raw `.tif` files obtained by combining the
images collected during each drone flight (see the [Collect and process
thermal images
vignette](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.html))
into a data frame that is easy to handle in `R`. These data will later
be related to operative temperature model (**OTM**) data to predict
thermal landscapes. Below, we highlight the part of the workflow covered
in this vignette:

![Flow chart of the throne workflow, highlighting the steps covered in
this
article](rnp_flights_data_files/figure-html/show_workflow_image-1.png)

The part of the `throne` workflow covered in this article: reading
thermal orthomosaics and their metadata into a flights data set with
[`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md).
Highlighted boxes are the steps covered in this article; faded boxes are
covered in other articles.

Next, we present how `rnp_flights_data` works by discussing its inputs,
processes and output.

## Inputs

`rnp_flights_data` takes 3 inputs:

1.  **`path`**: the path to the folder where the thermal orthomosaics
    (`.tif` files) of all flights are stored.
2.  **`metadata`**: a `data.frame` with the metadata of each flight. It
    must contain specific columns indicating the `flight_id`, the `date`
    of the flight and the times at which it started and ended. For more
    details, see the [function’s
    documentation](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md).
    Below is an example data set included in `throne` that shows how
    `metadata` should be structured:

&nbsp;

    ##    flight_id      date time_start time_end
    ## 1    VAL2_01 8/24/2023       8:35     8:39
    ## 6    VAL2_06 8/24/2023      10:38    10:42
    ## 7    VAL2_07 8/24/2023      10:57    11:01
    ## 8    VAL2_08 8/24/2023      11:20    11:24
    ## 11   VAL2_11 8/24/2023      12:21    12:25
    ## 12   VAL2_12 8/25/2023      10:27    10:31
    ## 13   VAL2_13 8/25/2023      10:49    10:53
    ## 25   VAL2_25 8/26/2023      15:26    15:30
    ## 27   VAL2_27 8/26/2023      16:16    16:20
    ## 30   VAL2_30 8/26/2023      17:31    17:35

3.  **`resolution`**: the spatial resolution, in m², to which the `.tif`
    files should be summarized. This parameter controls the spatial
    resolution of the output and should be chosen according to the
    spatial scale of the study organism. Its lower limit is 0.5 m² and,
    while there is no upper limit, we recommend not setting `resolution`
    to a value larger than the study area.

## Processes

To transform the original `.tif` files, `rnp_flights_data` goes through
the following steps for each `.tif` file:

1.  **Read** the `.tif` file as a raster object with the `rast` function
    of the [`terra`](https://rspatial.org/pkg/) package.
2.  **Rescale** the raster to the desired spatial `resolution` with
    `terra`’s `aggregate` function.
3.  **Convert** the raster into a `data.frame`.
4.  **Add metadata**, including the `year`, the day of the year (`doy`)
    and the minute of the day when the flight started (`mod_start`) and
    ended (`mod_end`).

Working with `doy` and `mod` means working with numeric columns. This
simplifies data management, as dates and times have their own formats in
`R` that are often difficult to handle and may lead to unintended
errors. Nonetheless, they can easily be transformed back into more
interpretable scales for visualization: [use the `as.Date` function to
transform `doy` (also known as Julian day) back into a YYYY-MM-DD
date](https://stackoverflow.com/questions/24200014/convert-day-of-year-to-date),
and divide `mod` by 60 to get hours.

## Output

The output of `rnp_flights_data` is a `data.frame` with the following
columns:

- `x` and `y`: [UTM
  coordinates](https://en.wikipedia.org/wiki/Universal_Transverse_Mercator_coordinate_system).
- `year`, `doy`, `mod_start` and `mod_end`: the year, the day of the
  year, and the minutes of the day when the flight started and ended.
- `surf_temp`: the surface temperature measured by the IR camera (°C).

Each row of the `data.frame` is therefore a `surf_temp` measurement of
one `tile` (a unique combination of `x` and `y`) in one flight. The
number of rows depends on 1) the number of flights processed and 2) the
spatial `resolution` chosen.

Below is an example data set showing what the output of
`rnp_flights_data` looks like:

    ##         x       y surf_temp year doy mod_start mod_end
    ## 75 275330 4416550  25.82156 2023 236       515     519
    ## 76 275331 4416550  25.08232 2023 236       515     519
    ## 77 275332 4416550  23.77567 2023 236       515     519
    ## 78 275333 4416550  24.48907 2023 236       515     519
    ## 79 275334 4416550  19.89712 2023 236       515     519
    ## 80 275335 4416550  10.46925 2023 236       515     519

These data can already be used to visualize and quantify the thermal
characteristics of a study site. Below, we show how to visualize them
with `ggplot2`:

``` r

flights_data |>
  filter(mod_start %in% c(515, 680, 926, 1051)) |>
  filter(surf_temp > 12) |>
  mutate(hour = round(mod_start/60)) |>
  mutate(hour = paste(hour,":00 h", sep = "")) |>
  ggplot(aes(x = x, y = y, fill = surf_temp)) +
  geom_raster() +
  scale_fill_viridis("Surface temperature (°C)", option = "magma") +
  facet_wrap(~ fct_reorder(hour, mod_start)) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), legend.position = "top",
        legend.key.width = unit(2.5, "lines")) +
  guides(fill = guide_colorbar(title.position = "top"))
```

![Surface temperature of the study site in 4 of the 10 flights in the
flights_data example data set, processed at a spatial resolution of 1
m². Panel titles are the hour of the day of each
flight.](rnp_flights_data_files/figure-html/plot_example_flight_data-1.png)

Surface temperature of the study site in 4 of the 10 flights in the
`flights_data` example data set, processed at a spatial `resolution` of
1 m². Panel titles are the hour of the day of each flight.

## Choosing the appropriate spatial resolution

`rnp_flights_data` lets users choose the spatial `resolution` to which
the `.tif` files are summarized. We leave it to users to determine the
appropriate resolution for their system, but note that a finer
`resolution` will result in longer processing times in all subsequent
steps. To choose it, we recommend running `rnp_flights_data` at several
resolutions and visualizing the output:

![One of the example flights processed by rnp_flights_data() at spatial
resolutions of 0.5, 1 and 5 m². Finer resolutions keep more detail but
make every later step
slower.](images/rnp_flights_data_resolution_comparison.png)

One of the example flights processed by
[`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
at spatial resolutions of 0.5, 1 and 5 m². Finer resolutions keep more
detail but make every later step slower.

Next, we present how `throne` reads and processes OTM data and generates
a spline model for each OTM and day.

## Bonus: extending the use of `throne`

While `throne` was designed with drone imagery in mind, any
georeferenced raster saved as a `.tif` file can be used as a source. A
potential way to extend the use of `throne` is to use satellite thermal
imagery, such as the
[VIIRS](https://ladsweb.modaps.eosdis.nasa.gov/missions-and-measurements/viirs/),
[MODIS](https://lpdaac.usgs.gov/products/mod11a1v006/) or
[Copernicus](https://climate.copernicus.eu/surface-air-temperature-maps)
data sets, instead of drone flights. Satellite rasters can be treated
like drone flights, although each cell will have a much coarser spatial
resolution. While this approach is possible, it brings a new logistical
challenge: the deployment of OTMs. The recommendations in the [Collect
OTM
data](https://ggcostoya.github.io/throne/articles/collect_otm_data.html)
vignette would need to be adapted to a much larger study area, deploying
OTMs over a large geographical region and making sure that they capture
representative microhabitats as well as any latitudinal, elevational or
other environmental gradients. This would allow users to model operative
thermal landscapes at much larger spatial scales, at the expense of
spatial resolution.

- [Previous: Collect OTM
  data](https://ggcostoya.github.io/throne/articles/collect_otm_data.md)
- [Next: Read and process OTM data and Generate OTM
  splines](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.md)

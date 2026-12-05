# An overview of throne

Welcome to `throne`! This vignette gives a general overview of the aims
and functionality of the package, with links to the vignettes that
detail each step of the process.

## The aim of `throne`

The overall aim of the `throne` package is to obtain a
**spatio-temporally complete prediction of the thermal landscape of an
area of interest**. By thermal landscape, we mean a data set of
operative temperatures across a specified area at multiple moments in
time. To generate these predictions, `throne` integrates spatially
complete but temporally discrete thermal data, collected via aerial
photogrammetry using **th**ermal imaging dr**one**s (hence `throne`),
with spatially discrete but temporally complete operative temperature
data, collected via **operative temperature models** (OTMs). The
resulting thermal landscapes characterize the thermal properties of a
study area at an unprecedented level of detail. Below is an example of
the final output of the `throne` package:

![The final output of throne: the predicted operative temperature of
every tile of the example study site, every 20 minutes from 05:00 to
21:00 on day 237. Drawn from the example data shipped with the package
by
plot_dynamic_thermal_landscape().](overview_files/figure-html/final_product_gif-1.gif)

The final output of `throne`: the predicted operative temperature of
every tile of the example study site, every 20 minutes from 05:00 to
21:00 on day 237. Drawn from the example data shipped with the package
by
[`plot_dynamic_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/plot_dynamic_thermal_landscape.md).

## The `throne` workflow

Below is a diagram of the entire `throne` workflow. The process is
divided into 8 steps, performed partly in external software and partly
in `R`:

![Flow chart of the throne workflow, highlighting the steps covered in
this article](overview_files/figure-html/workflow_overview_image-1.png)

The `throne` workflow. Field data (cylinders) are processed in external
software (pills) and read into `R`, where the package’s functions (dark
boxes) take data (parallelograms) and arguments (light boxes) to
produce, step by step, a predicted thermal landscape. Thermal imagery
follows the right branch and OTM data the left one; the two meet when
flights are corrected and matched to OTMs.

Each step is introduced below and covered in detail in its own vignette.

### Field workflow

#### 1. Collect and process thermal images

The first step is to collect thermal images with a thermal imaging
drone. To do this, users will need to:

1.  Acquire a thermal imaging drone.
2.  Plan and fly multiple flights over the area of interest.
3.  Process the thermal images with photogrammetry software to obtain a
    thermal orthomosaic (a `.tif` file) for each flight.

Although this step is not done in `R`, we provide a [step-by-step
guide](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.html)
on how to perform each of these tasks, with recommendations on the drone
and photogrammetry software to use.

#### 2. Collect OTM data

The second step is to collect operative temperature model (**OTM**)
data. We elaborate on this
[here](https://ggcostoya.github.io/throne/articles/collect_otm_data.html#building-otms)
but, in short, an operative temperature is the temperature measured
inside an object (a model) with zero heat capacity and the same size,
shape and radiative properties as the organism of interest. Measuring
operative temperatures (as opposed to air or surface temperatures) is
crucial to accurately characterize the thermal environment an organism
actually experiences. We also provide a [step-by-step
guide](https://ggcostoya.github.io/throne/articles/collect_otm_data.html)
to collect OTM data, which covers how to:

1.  Build OTMs.
2.  Program the temperature loggers that go inside the OTMs.
3.  Plan and carry out the deployment of OTMs in the field.
4.  Recover the OTMs and download their data into `.csv` files.

### `R` workflow

#### 3. Read and process flight data

The third step is to read and process the thermal orthomosaics (`.tif`
files that we call “flight data” for simplicity) into a data frame in
`R`. This is done with the
[`rnp_flights_data`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
function, which we present in detail in [this
vignette](https://ggcostoya.github.io/throne/articles/rnp_flights_data.md).

#### 4. Read and process OTM data

The fourth step is to read and process the data (in `.csv` format)
collected by the OTMs deployed in the field. To do this, `throne`
includes the
[`rnp_otms_data`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md)
function. More details on how this function works can be found
[here](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.html#reading-and-processing-otm-data).

#### 5. Generate OTM spline models

The fifth step is to fit cubic spline models to the OTM data with the
[`gen_otm_splines`](https://ggcostoya.github.io/throne/reference/gen_otm_splines.md)
function. In short, this function fits a separate cubic spline model to
each OTM for each day it was deployed, to obtain a continuous
description of its temperature fluctuations. In [this
vignette](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.html#generating-otm-cubic-spline-models)
we detail how the function works and give some guidelines on how to
choose the “wiggliness” of the models through the [`knot_p`
argument](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.html#choosing-the-appropriate-knot_p-value).

#### 6. Correct flight data

The sixth step is to correct the flight data with the newly created
spline models, using the
[`correct_flights_data`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md)
function. This correction is needed because the temperatures measured by
an IR thermal imaging camera mounted on a drone are physically different
from those measured by OTMs. Its goal is to transform the thermal maps
obtained from the flights into operative temperature maps. The logic of
this process, and how the `correct_flights_data` function works, are
described extensively in [this
vignette](https://ggcostoya.github.io/throne/articles/correct_flights_data.md).

#### 7. Match flight and OTM data

The seventh step is to match the flight and OTM data with the
[`match_data`](https://ggcostoya.github.io/throne/reference/match_data.md)
function. The goal of this step is to link the thermal dynamics of each
tile of the study area (i.e., each unique combination of `x` and `y`
coordinates) to those of an OTM. More details on how the matching works
can be found
[here](https://ggcostoya.github.io/throne/articles/predict_thermal_landscapes.html#the-match_data-function).

#### 8. Predict thermal landscapes

The last step is to predict thermal landscapes with the
[`predict_thermal_landscape`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md)
function. By combining the OTM spline models with the tile–OTM matches,
`predict_thermal_landscape` can predict the thermal landscape of the
area of interest at any date and time while the OTMs were deployed and
recording in the field. We discuss this process
[here](https://ggcostoya.github.io/throne/articles/predict_thermal_landscapes.html#predicting-thermal-landscapes),
together with the high predictive accuracy of the method, which we also
discuss in the accompanying manuscript.

To start, the next vignette introduces the field part of the `throne`
workflow, focusing on how to collect thermal imagery with a drone.

- [Next: Collect and process thermal
  imagery](https://ggcostoya.github.io/throne/articles/collect_n_process_thermal_images.md)

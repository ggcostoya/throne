# Correcting flight data

## Overview

The goal of this vignette is to illustrate how to correct the
temperature data obtained through thermal photogrammetry. By correcting,
we mean transforming the surface temperatures measured by the IR camera
mounted on a drone into **operative temperatures**, as measured by an
**operative temperature model** (OTM). Below, we highlight the part of
the workflow covered in this vignette:

![Flow chart of the throne workflow, highlighting the steps covered in
this
article](correct_flights_data_files/figure-html/show_workflow_part_image-1.png)

The part of the `throne` workflow covered in this article: correcting
flight data to operative temperatures with
[`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md),
and evaluating the correction with
[`eval_flights_correction()`](https://ggcostoya.github.io/throne/reference/eval_flights_correction.md).
Highlighted boxes are the inputs, arguments and outputs of these steps;
faded boxes are covered in other articles.

This correction is needed because of the fundamental difference between
the temperatures measured by an IR camera and by an OTM. The
measurements of an IR camera are influenced by a wide range of factors,
including the emissivity of the object and the conditions in which the
image is taken (ambient temperature, amount of light, etc.; see
[Playà-Montmany & Tattersall
2021](https://besjournals.onlinelibrary.wiley.com/doi/full/10.1111/2041-210X.13563)
for further details).

In contrast, OTMs are designed to match the body temperature of an
organism as closely as possible. This is achieved by enclosing a
temperature logger inside a structure with a similar size, surface and
overall thermal properties to the organism of interest. This method has
been used extensively in thermal ecology, and recent advances have
minimized the cost of building OTMs while maximizing their accuracy (see
[Alujević et
al. 2024](https://www.sciencedirect.com/science/article/pii/S0306456523003030)).

As a result, the IR camera of the drone and the OTMs record
fundamentally different temperatures. For the temperatures measured by
the drone to represent what the organism experiences, they must be
corrected so that they describe operative temperatures instead.

## Correcting flights data

To transform the surface temperatures measured by a drone-mounted IR
camera into operative temperatures, `throne` includes the
`correct_flights_data` function. Next, we present its inputs, processes
and output.

### Inputs

The function takes 2 inputs:

1.  **`flights_data`**: a `data.frame` obtained with `rnp_flights_data`.
2.  **`otm_splines`**: a nested `tibble` obtained with
    `gen_otm_splines`.

Both data sets contain positional information (`x` and `y` UTM
coordinates), which is crucial to perform the correction.

### Processes

#### Obtaining correction data and the `eval_flights_correction` function

The first step to correct flight data is to keep only the tiles (i.e.,
unique combinations of `x` and `y` coordinates) where OTMs were
deployed. The function then uses the spline model of each OTM and day to
estimate the temperature of each OTM at the exact `year`, day of the
year (`doy`) and minute of the day (`mod`) of each flight. The result is
a `data.frame` in which each `x` and `y` combination, in each `year`,
`doy` and `mod`, has a surface temperature measured by the drone
(`surf_temp`) paired with an operative temperature from the OTM
(`op_temp`). `throne` also includes a function to obtain these data,
`eval_flights_correction`:

``` r

# calculate OTM splines
otms_splines <- gen_otm_splines(otm_data = otms_data, knot_p = 0.02)
```

    ## Generating OTM & doy-specific spline models...

    ## 33 OTM-day(s) had too few measurements and have no spline (NA)

    ## Spline generation complete

``` r

# evaluate flights correction
head(eval_flights_correction(flights_data, otms_splines))
```

    ##        x       y year doy mod_start mod_end surf_temp  op_temp
    ## 1 275285 4416482 2023 236       515     519  20.36518 19.57843
    ## 2 275285 4416485 2023 236       515     519  21.53136 31.43599
    ## 3 275285 4416491 2023 236       515     519  17.11944 17.67412
    ## 4 275286 4416495 2023 236       515     519  21.85653 23.97190
    ## 5 275287 4416498 2023 236       515     519  23.37091 31.99681
    ## 6 275288 4416486 2023 236       515     519  25.09869 21.50428

The `data.frame` above contains the `mod_start` and `mod_end` columns,
the `mod` at which each flight started and ended. In the example data,
all flights were fairly quick (~4 minutes), but flights covering larger
areas will take longer. In that case, the predicted operative
temperature (`op_temp`) of each OTM tile is its average temperature over
the duration of the flight.

With these data, we can visualize the need for a correction:

![Surface temperature measured by the drone's IR camera against the
operative temperature of the OTM in the same tile at the time of each
flight, coloured by the minute of the day of the flight. The dashed line
is the ideal 1:1 relationship and the solid line the linear fit: IR
temperatures are cooler than operative temperatures when both are high,
and warmer when both are
low.](correct_flights_data_files/figure-html/plot_output_of_eval_flights_correction%20-1.png)

Surface temperature measured by the drone’s IR camera against the
operative temperature of the OTM in the same tile at the time of each
flight, coloured by the minute of the day of the flight. The dashed line
is the ideal 1:1 relationship and the solid line the linear fit: IR
temperatures are cooler than operative temperatures when both are high,
and warmer when both are low.

The bias between the two measurements, and how far the line of best fit
is from the ideal 1:1 relationship, can be quantified with a simple
linear regression between `surf_temp` and `op_temp`:

``` r

# define correction data
correction_data <- eval_flights_correction(flights_data, otms_splines)

# run linear model between surface and operative temperature
mod <- lm(surf_temp ~ op_temp, data = correction_data)
summary(mod)$coefficients
```

    ##               Estimate Std. Error   t value     Pr(>|t|)
    ## (Intercept) 12.1501683 1.45271222  8.363782 1.685716e-15
    ## op_temp      0.6059729 0.03658133 16.565085 2.236395e-45

``` r

summary(mod)$r.squared
```

    ## [1] 0.4517634

The `(Intercept)` and the slope (i.e., the `Estimate` of `op_temp`
above) are `12.15` and `0.6`, when ideally they should be `0` and `1`.
Furthermore, the $`R^2`$ of this relationship is `0.45`, and for a good
match between the two measurements we would want it closer to `1`. To
solve this, `correct_flights_data` implements a two-step correction,
which users can adapt to what is most appropriate for their system.

Fitting a linear model to the correction data obtained with
`eval_flights_correction` also lets users assess the uncertainty around
the parameter estimates.

#### Time correction

The first step is a time-specific correction. Because flights took place
on different days and at different times (`mod`), both the environmental
temperature and the light conditions varied between them. This leads to
consistent biases between measurements (i.e., `op_temp` − `surf_temp`)
depending on the time of day (`mod`):

![Bias between operative and surface temperature (op_temp − surf_temp)
of every OTM tile in each flight, by the time of the flight; large dots
are the mean of each flight and the dashed line marks no bias. Flights
around midday (11:00–13:00, mod 660–800), when light conditions are
best, are less biased than morning and afternoon
flights.](correct_flights_data_files/figure-html/plot_bias_by_time_of_day-1.png)

Bias between operative and surface temperature (`op_temp` − `surf_temp`)
of every OTM tile in each flight, by the time of the flight; large dots
are the mean of each flight and the dashed line marks no bias. Flights
around midday (11:00–13:00, `mod` 660–800), when light conditions are
best, are less biased than morning and afternoon flights.

Based on this, the first correction 1) **calculates the average bias of
each flight** and 2) **adds that bias to all `surf_temp` measurements of
that flight**. Once this is done, the time-specific bias is removed:

![The same bias after the time correction: adding the mean bias of each
flight to all of its surface temperatures removes the differences
between
flights.](correct_flights_data_files/figure-html/apply_time_correction_factors_and_plot_bias_by_mod_after_correction-1.png)

The same bias after the time correction: adding the mean bias of each
flight to all of its surface temperatures removes the differences
between flights.

After this correction, the relationship between `surf_temp` and
`op_temp` looks like this:

![Surface temperature after the time correction against operative
temperature, coloured by the minute of the day of the flight. The dashed
line is the 1:1 relationship and the solid line the linear fit; the
scatter around the fit is smaller than before the correction (Figure
2).](correct_flights_data_files/figure-html/plot_surf_temp_to_op_temp_after_applying_time_correction-1.png)

Surface temperature after the time correction against operative
temperature, coloured by the minute of the day of the flight. The dashed
line is the 1:1 relationship and the solid line the linear fit; the
scatter around the fit is smaller than before the correction (Figure 2).

``` r

# run linear model between time corrected ir temp and operative temp.
mod <- lm(surf_temp_corr ~ op_temp, data = correction_data)
summary(mod)$coefficients
```

    ##               Estimate Std. Error  t value     Pr(>|t|)
    ## (Intercept) 16.0349437 1.13967755 14.06972 1.309373e-35
    ## op_temp      0.5899107 0.02869868 20.55532 3.345447e-61

``` r

summary(mod)$r.squared
```

    ## [1] 0.5592448

Although the model’s intercept and slope have worsened (from `12.15` to
`16` and from `0.6` to `0.58`), its $`R^2`$ has improved (from `0.45` to
`0.56`), as the smaller scatter around the line of best fit shows.

While we believe this first correction step is beneficial, we leave it
to users to choose:

1.  **Whether to perform it at all**, by setting the `time_correction`
    argument to `TRUE` (to perform it) or `FALSE`.
2.  **Which metric to use** to summarize the bias of each flight, by
    setting the `time_correction_metric` argument to `"mean"`,
    `"median"` or `"mode"`. In most cases, `"mean"` is ideal, but
    `"median"` or `"mode"` may be more appropriate if, after inspection,
    the data are heavily skewed.

To help inspect the data and choose the best approach,
`eval_flights_correction` also has a `summary` argument which, when set
to `TRUE`, returns a set of summary statistics of the bias between IR
and operative temperatures for each flight. Below is an example of how
to run `eval_flights_correction` for diagnostic purposes:

``` r

correction_data_summary <- eval_flights_correction(flights_data, otms_splines, summary = TRUE)
```

    ## Summary statistics of bias between op_temp and surf_temp provided

``` r

correction_data_summary
```

    ## # A tibble: 10 × 13
    ##     year   doy mod_start mod_end mean_bias median_bias mode_bias sd_bias
    ##    <dbl> <dbl>     <dbl>   <dbl>     <dbl>       <dbl>     <dbl>   <dbl>
    ##  1  2023   236       515     519     4.57        5.02      5.45     4.65
    ##  2  2023   236       638     642    -0.441       0.202    -1.67     4.69
    ##  3  2023   236       657     661     1.19        0.736    -0.8      4.66
    ##  4  2023   236       680     684     1.14        1.48      1.8      4.47
    ##  5  2023   236       741     745     8.49        7.79     10.8      4.37
    ##  6  2023   237       627     631     1.11        1.09      2.6      4.62
    ##  7  2023   237       649     653     1.22        1.24      0.133    4.76
    ##  8  2023   238       926     930     3.20        4.56      5.4      5.02
    ##  9  2023   238       976     980     6.30        6.04      5.77     5.52
    ## 10  2023   238      1051    1055     5.99        5.89      6.62     3.93
    ## # ℹ 5 more variables: skewness_bias <dbl>, max_bias <dbl>, min_bias <dbl>,
    ## #   max_abs_bias <dbl>, min_abs_bias <dbl>

These summary statistics can also be used to visualize the bias of each
flight:

![Mean, median and mode of the bias (op_temp − surf_temp) of each
example flight, by the time of the flight, from
eval_flights_correction(summary = TRUE). The shaded band spans the
minimum to the maximum bias, and the dashed line marks no
bias.](correct_flights_data_files/figure-html/plot_bias_by_mod_depending_on_metric-1.png)

Mean, median and mode of the bias (`op_temp` − `surf_temp`) of each
example flight, by the time of the flight, from
`eval_flights_correction(summary = TRUE)`. The shaded band spans the
minimum to the maximum bias, and the dashed line marks no bias.

#### Temperature correction

Next, `correct_flights_data` applies a second correction, based on the
temperature value itself (whether or not the time correction was
applied, as set by `time_correction`). To do this, the function fits a
linear regression between the surface and operative temperatures of the
tiles with OTMs, and applies its estimates to all surface temperatures
measured in each flight. In essence, the function fits the linear
regression:

``` math
IRT\sim\alpha + \beta OT
```
where $`IRT`$ is the surface temperature (measured by an **IR** camera,
hence the abbreviation), $`OT`$ is the operative temperature, $`\alpha`$
is the intercept and $`\beta`$ is the slope of the relationship. The
estimates of $`\alpha`$ and $`\beta`$ can then be used to transform
$`IRT`$ into $`OT`$:

``` math
OT = \frac{IRT - \alpha}{\beta}
```
Alternatively, `correct_flights_data` can perform a flight-specific
correction, by setting the `flight_specific_correction` argument to
`TRUE`. In this case, it models $`IRT`$ not only as a function of
$`OT`$, but also of the day of the year ($`DOY`$) and the minute of the
day ($`MOD`$):

``` math
IRT\sim\alpha + \beta_1 OT + \beta_2 DOY + \beta_3 MOD
```

where $`\beta_1`$, $`\beta_2`$ and $`\beta_3`$ are the effects of
$`OT`$, $`DOY`$ and $`MOD`$, respectively. The estimates of $`\alpha`$,
$`\beta_1`$, $`\beta_2`$ and $`\beta_3`$ can then be used to transform
$`IRT`$ into $`OT`$:

``` math
OT = \frac{IRT - \alpha - \beta_2 DOY - \beta_3 MOD}{\beta_1} 
```
Below, we fit several linear models to show how each correction
influences the relationship between surface and operative temperatures:

``` r

# run linear model assuming no time correction or flight specific correction
mod1 <- lm(surf_temp ~ op_temp, data = correction_data)
summary(mod1)$coefficients
```

    ##               Estimate Std. Error   t value     Pr(>|t|)
    ## (Intercept) 12.1501683 1.45271222  8.363782 1.685716e-15
    ## op_temp      0.6059729 0.03658133 16.565085 2.236395e-45

``` r

summary(mod1)$r.squared
```

    ## [1] 0.4517634

``` r

# run model assuming no time correction but flight specific correction
mod2 <- lm(surf_temp ~ op_temp + doy + mod_start, data = correction_data)
summary(mod2)$coefficients
```

    ##                  Estimate   Std. Error   t value     Pr(>|t|)
    ## (Intercept) -2.683225e+02 1.212445e+02 -2.213069 2.757467e-02
    ## op_temp      6.364703e-01 3.757752e-02 16.937531 8.784397e-47
    ## doy          1.209171e+00 5.189914e-01  2.329848 2.041510e-02
    ## mod_start   -9.446292e-03 2.767644e-03 -3.413117 7.219671e-04

``` r

summary(mod2)$r.squared
```

    ## [1] 0.4715391

These corrections can be applied on top of the time correction performed
earlier:

``` r

# run linear model assuming time correction but no flight specific correction
mod3 <- lm(surf_temp_corr ~ op_temp, data = correction_data)
summary(mod3)$coefficients
```

    ##               Estimate Std. Error  t value     Pr(>|t|)
    ## (Intercept) 16.0349437 1.13967755 14.06972 1.309373e-35
    ## op_temp      0.5899107 0.02869868 20.55532 3.345447e-61

``` r

summary(mod3)$r.squared
```

    ## [1] 0.5592448

``` r

# run linear model assuming time correction and flight specific correction
mod4 <- lm(surf_temp_corr ~ op_temp + doy + mod_start, data = correction_data)
summary(mod4)$coefficients
```

    ##                 Estimate  Std. Error    t value     Pr(>|t|)
    ## (Intercept) 53.353422124 94.22805058  0.5662159 5.716307e-01
    ## op_temp      0.553774534  0.02920426 18.9621149 8.428119e-55
    ## doy         -0.170583405  0.40334649 -0.4229203 6.726281e-01
    ## mod_start    0.006013041  0.00215094  2.7955409 5.483729e-03

``` r

summary(mod4)$r.squared
```

    ## [1] 0.5830597

As shown above, the $`R^2`$ of the models increases when both the time
and the flight-specific corrections are applied. We can also visualize
this:

``` r

# re-run correction
correction_data <- eval_flights_correction(flights_data, otms_splines)

# get year, doy and mod correction factors
time_correction_factors <- correction_data |> 
  group_by(year, doy, mod_start) |>
  summarise(time_corr_factor = mean(op_temp - surf_temp))

# merge date and time correction factors with correlation data
correction_data <- merge(correction_data, time_correction_factors,
                         by = c("year", "doy", "mod_start"), all = TRUE)

# apply time correction
correction_data$surf_temp_corr_time <- correction_data$surf_temp + correction_data$time_corr_factor

# apply corrections
correction_data <- correction_data |>
  mutate(ir_temp_corr_00 = (surf_temp - mod1$coefficients[1])/mod1$coefficients[2],
         ir_temp_corr_01 = (surf_temp - mod2$coefficients[1] - mod2$coefficients[3]*doy - mod2$coefficients[4]*mod_start) / mod2$coefficients[2],
         ir_temp_corr_10 = (surf_temp_corr_time - mod3$coefficients[1])/mod3$coefficients[2],
         ir_temp_corr_11 = (surf_temp_corr_time - mod4$coefficients[1] - mod4$coefficients[3]*doy - mod4$coefficients[4]*mod_start) / mod4$coefficients[2]) |>
  pivot_longer(cols = c(surf_temp, surf_temp_corr_time, ir_temp_corr_00, ir_temp_corr_01, ir_temp_corr_10, ir_temp_corr_11), 
               names_to = "correction", values_to = "ir_temp_corr") |> 
  mutate(correction = ifelse(correction == "surf_temp", "0 - Uncorrected", correction),
         correction = ifelse(correction == "surf_temp_corr_time", "1 - Time corrected", correction),
         correction = ifelse(correction == "ir_temp_corr_00", "2 - Temp. corrected", correction),
         correction = ifelse(correction == "ir_temp_corr_01", "3 - Temp. corrected, FS", correction),
         correction = ifelse(correction == "ir_temp_corr_10", "4 - Time & Temp. corrected", correction),
         correction = ifelse(correction == "ir_temp_corr_11", "5 - Time & Temp. corrected, FS", correction))

# plot different corrections
correction_data |> 
  ggplot(aes(x = op_temp, y = ir_temp_corr, col = mod_start)) +
  geom_point(size = 2, alpha = 0.5) +
  geom_abline(intercept = 0, slope = 1, col = "black", linewidth = 1.25, linetype = 2) +
  geom_smooth(method = "lm", col = "black") +
  xlab("Operative temperature (°C)") +
  ylab("Surface temperature (°C)") +
  facet_wrap(~correction, scales = "free") +
  labs(colour = "Minute of\nthe day (mod)")
```

![Surface against operative temperature after each combination of
corrections (panels). Temp. is the temperature correction, based on the
temperature value itself, and FS its flight-specific version. The dashed
line is the 1:1 relationship and the solid line the linear fit. Applying
the time and temperature corrections together puts the intercept at 0
and the slope at 1 while maximizing R²; the flight-specific version
improves the fit only
slightly.](correct_flights_data_files/figure-html/plot_correction_comparisons-1.png)

Surface against operative temperature after each combination of
corrections (panels). *Temp.* is the temperature correction, based on
the temperature value itself, and *FS* its flight-specific version. The
dashed line is the 1:1 relationship and the solid line the linear fit.
Applying the time and temperature corrections together puts the
intercept at 0 and the slope at 1 while maximizing R²; the
flight-specific version improves the fit only slightly.

With this information in hand, we leave it to users to decide which
correction to apply.

The corrections above follow the method of the accompanying manuscript:
surface temperature is modelled as a function of operative temperature,
and the model is then inverted ($`OT = (IRT - \alpha) / \beta`$). By
default, however, `correct_flights_data` uses a direct calibration
(`calibration = "direct"`), which models operative temperature as a
function of surface temperature and predicts it from it. The direct
calibration minimizes the error of each corrected temperature, but it
pulls extreme temperatures towards the mean when the relationship
between the two is weak; the inverse calibration
(`calibration = "inverse"`, the method of the manuscript) preserves the
range of temperatures, but amplifies noise when the relationship is
weak. In both cases, the fitted model is kept in the
`"correction_model"` attribute of the output, e.g.,
`summary(attr(flights_data_corr, "correction_model"))`.

### Output

The output of `correct_flights_data` is a `data.frame` with the same
structure as the `flights_data` input, but with an `op_temp` column
instead of `surf_temp`: the surface temperatures, now corrected to be
equivalent to operative temperatures. If the time correction is applied,
flights without any tile where an OTM was recording cannot be corrected:
their `op_temp` is `NA`, and the function warns which flights they are.
Below, we show the data before and after applying the correction by both
time (using the mean bias) and temperature:

``` r

# perform correction
flights_data_corr <- correct_flights_data(flights_data, 
                                          otms_splines, 
                                          time_correction = TRUE, 
                                          time_correction_metric = "mean",
                                          flight_specific_correction = TRUE)
# show output of correction
head(flights_data_corr)
```

    ##        x       y year doy mod_start mod_end  op_temp
    ## 1 275330 4416550 2023 236       515     519 30.74628
    ## 2 275331 4416550 2023 236       515     519 30.05121
    ## 3 275332 4416550 2023 236       515     519 28.82265
    ## 4 275333 4416550 2023 236       515     519 29.49341
    ## 5 275334 4416550 2023 236       515     519 25.17588
    ## 6 275335 4416550 2023 236       515     519 16.31144

``` r

# merge and compare data
merge(flights_data, flights_data_corr, 
      by = c("x", "y", "year", "doy", "mod_start", "mod_end"))|> 
  filter(mod_start %in% c(515, 680, 1051)) |>
  mutate(hour = round(mod_start/60)) |>
  pivot_longer(cols = c(surf_temp, op_temp), 
               names_to = "type", values_to = "temp") |>
  mutate(type = ifelse(type == "surf_temp", 
                       "Surface Temperature", "Operative Temperature")) |>
  ggplot(aes(x = x, y = y, fill = temp)) +
  geom_raster() +
  scale_fill_viridis(option = "magma", limits = c(5,60)) +
  facet_grid(cols = vars(type), rows = vars(hour)) +
  coord_equal() +
  theme(axis.title = element_blank(), axis.text = element_blank(),
        axis.line = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank()) +
  guides(fill = guide_colorbar(title = "Temp. (°C)")) 
```

![Operative temperature after correct_flights_data() corrected the
surface temperatures measured by the drone (left), and the original
surface temperatures (right), for three example flights (rows: hour of
the day of the flight). Corrected with the time correction (mean bias)
and the flight-specific temperature
correction.](correct_flights_data_files/figure-html/plot_before_and_after_of_correction-1.png)

Operative temperature after
[`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md)
corrected the surface temperatures measured by the drone (left), and the
original surface temperatures (right), for three example flights (rows:
hour of the day of the flight). Corrected with the time correction (mean
bias) and the flight-specific temperature correction.

Next, we introduce the final step of the `throne` workflow: how to use
the corrected flights data together with the OTM splines to match the
two data types and, ultimately, predict thermal landscapes.

- [Previous: Read and process OTM data and generate OTM
  splines](https://ggcostoya.github.io/throne/articles/rnp_otms_data_gen_otm_splines.md)
- [Next: Match data and predict thermal
  landscapes](https://ggcostoya.github.io/throne/articles/predict_thermal_landscapes.md)

# Animate a predicted thermal landscape as a GIF

Turns a thermal landscape predicted at several moments in time (the
output of
[`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md))
into an animated GIF, one frame per day of the year and minute of the
day. All frames share one colour scale, so colours compare across time.

## Usage

``` r
plot_dynamic_thermal_landscape(
  prediction,
  file = "thermal_landscape.gif",
  fps = 6,
  width = 6,
  height = 6,
  dpi = 200,
  limits = NULL,
  title = NULL,
  loop = TRUE,
  base_family = NULL,
  progress = interactive()
)
```

## Arguments

- prediction:

  A data frame from
  [`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md),
  with columns `x`, `y`, `mod`, `pred_op_temp` and, optionally, `doy`.

- file:

  Path of the GIF to write.

- fps:

  Frames per second.

- width, height:

  Size of each frame, in inches.

- dpi:

  Resolution, in dots per inch. The GIF is `width * dpi` by
  `height * dpi` pixels.

- limits:

  Range of the colour scale, in °C. By default the range of
  `pred_op_temp` across all frames.

- title:

  Optional title shown above the landscape in every frame.

- loop:

  Should the GIF loop forever?

- base_family:

  Font family. By default `"Assistant"` if installed (and the `ragg`
  package is available), otherwise `"sans"`.

- progress:

  Show a progress bar while rendering frames?

## Value

The path of the GIF, invisibly.

## Details

Requires the `ggplot2` and `gifski` packages. Frames are drawn with the
`ragg` device when it is installed, which supports system fonts.

## See also

[`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md)
to obtain `prediction`.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("gifski", quietly = TRUE)) {
  splines <- gen_otm_splines(throne::otms_data, knot_p = 0.1, verbose = FALSE)
  prediction <- predict_thermal_landscape(throne::matches, splines, doy = 237,
                                          mod = seq(6 * 60, 18 * 60, by = 120))
  gif <- plot_dynamic_thermal_landscape(prediction,
                                        file.path(tempdir(), "landscape.gif"),
                                        dpi = 72)
}
```

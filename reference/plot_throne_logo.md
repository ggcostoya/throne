# Draw the throne logo

Draws the hexagonal logo of `throne`: at dawn, a drone flies over a
rocky outcrop of the Great Basin desert and captures a thermal image of
the ground, where the first ray of sun has warmed a single patch, with
the name of the package in front. The logo is drawn with `grid`, so it
needs no other package, and can be drawn on the current graphics device
or saved as a PNG file.

## Usage

``` r
plot_throne_logo(
  file = NULL,
  height = 5,
  dpi = 300,
  base_family = NULL,
  seed = 7
)
```

## Arguments

- file:

  Path of a `.png` file to save the logo to. If `NULL` (the default),
  the logo is drawn on the current graphics device.

- height:

  Height of the saved logo, in inches. The width follows from the shape
  of the hexagon (`height * sqrt(3) / 2`).

- dpi:

  Resolution of the saved logo, in dots per inch.

- base_family:

  Font family of the package name. By default `"Assistant"` if it is
  installed and the graphics device can use system fonts (e.g. the
  `ragg` device), otherwise `"sans"`.

- seed:

  Seed of the random variation in the sagebrush and the thermal image,
  so that the logo is the same every time it is drawn. The random number
  generator of the session is restored afterwards.

## Value

`file`, invisibly, or `NULL` when the logo is drawn on the current
device.

## Details

Gradients and clipping paths need R \>= 4.1 and a device that supports
them (e.g.
[`ragg::agg_png()`](https://ragg.r-lib.org/reference/agg_png.html) or
`png(type = "cairo")`). When `file` is given, `ragg` is used if
installed.

## Examples

``` r
# draw the logo on the current device
plot_throne_logo()


# save it as a PNG file
logo <- plot_throne_logo(file = tempfile(fileext = ".png"), height = 2)
```

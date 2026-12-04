# Plot the throne workflow

Draws the \`throne\` workflow as a flow chart: the field data, the
software used to process it, the package's functions, their key
arguments and the data each step produces. Parts of the workflow can be
highlighted, and everything else is faded, to show where a step fits in
the whole process.

## Usage

``` r
plot_throne_workflow(
  highlight = "all",
  base_family = NULL,
  code_family = NULL,
  text_size = 3.5
)
```

## Arguments

- highlight:

  What to highlight. \`"all"\` (the default) shows the whole workflow at
  full colour. Otherwise, a character vector of steps and/or node ids.
  Steps are \`"collect_thermal_images"\`, \`"collect_otm_data"\`,
  \`"rnp_flights_data"\`, \`"rnp_otms_data"\`, \`"gen_otm_splines"\`,
  \`"correct_flights_data"\`, \`"match_data"\` and
  \`"predict_thermal_landscape"\`. Each step highlights the function
  together with its inputs, arguments and output. Node ids (e.g.
  \`"otm_splines"\`, \`"knot_p"\`) highlight single boxes.

- base_family:

  Font family for the labels. By default \`"Assistant"\` if it is
  installed and the graphics device can use system fonts (e.g. the
  \`ragg\` or \`svglite\` devices, RStudio), otherwise \`"sans"\`.

- code_family:

  Font family for function and argument names. By default \`"JetBrains
  Mono"\` under the same conditions, otherwise \`"mono"\`.

- text_size:

  Size of the main labels, in mm. The layout is designed for a figure
  about 9 x 7.5 inches; scale \`text_size\` with the figure.

## Value

A \`ggplot\` object.

## Details

Requires the \`ggplot2\` package.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  plot_throne_workflow()
  plot_throne_workflow(highlight = c("match_data", "predict_thermal_landscape"))
}

```

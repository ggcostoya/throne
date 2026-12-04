# Changelog

## throne (development version)

### New features

- New
  [`plot_throne_workflow()`](https://ggcostoya.github.io/throne/reference/plot_throne_workflow.md)
  draws the package workflow as a flow chart, with any step
  (e.g. `highlight = "match_data"`) highlighted and the rest faded. The
  vignettes now use it instead of static images.

- The package website has a new look: Assistant and JetBrains Mono
  fonts, a palette and accents based on the magma gradient of thermal
  images, and distinct callout boxes for notes and tips.

### Bug fixes that change results

- [`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
  identified tiles by `(y - min(y) + 1) * (x - min(x) + 1)`, which is
  not unique. Tiles whose offsets multiply to the same number shared an
  id and were all matched, and given an error, using their pooled
  measurements. On whole-metre grids (e.g. `resolution = 1`, `4` or `9`)
  most tiles were affected, producing curved (hyperbolic) bands of
  identical matches, large uniform patches and inflated errors. At 1.2 m
  tiles about 3% of tiles were affected. Tiles are now identified by
  their coordinates and every tile is matched using only its own
  measurements. Results are unchanged for tiles whose old id was unique.

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
  now resamples every flight onto one exact grid shared by all flights.
  It previously aggregated each flight by a whole-number factor of its
  native resolution and rounded coordinates onto the grid. Because
  native resolution differs between orthomosaics, aggregated pixels were
  not exactly one tile wide, which dropped or merged a row or column of
  tiles every few tens to hundreds of metres, at a different place in
  each flight.

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
  now treats zeros as missing data *before* averaging native pixels into
  tiles. Tiles at the edge of a flight previously averaged real
  temperatures with no-data zeros and were biased low.

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
  returned mislabelled columns: the column named `year` held surface
  temperature, `doy` held the year, and so on. Columns are now `x`, `y`,
  `surf_temp`, `year`, `doy`, `mod_start`, `mod_end`.

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
  looked up each flight’s metadata by position in the unfiltered list of
  files in `path`, so any non-`.tif` file in the folder
  (e.g. `.aux.xml`, `.tfw`, `.DS_Store`) could give flights the wrong
  date and time, or make reading fail. Metadata is now matched by file
  name, and only files ending in `.tif` or `.tiff` are read.

- [`rnp_otms_data()`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md)
  misread date-times without seconds (`MM/DD/YYYY HH:MM`),
  e.g. `06/15/2023 13:30` was read as 2020-06-15 23:13:30. With a
  separate `time_col`, it failed because it read dates and times from
  the wrong object.

- [`predict_thermal_landscape()`](https://ggcostoya.github.io/throne/reference/predict_thermal_landscape.md)
  ignored the year when looking up splines, so with more than one year
  it could use the wrong year’s spline. It gains a `year` argument,
  required when `otm_splines` holds several years. It also computed the
  recording window from the number of columns instead of the number of
  OTMs, and its check on `mod` accepted any value.

- [`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md)
  and
  [`eval_flights_correction()`](https://ggcostoya.github.io/throne/reference/eval_flights_correction.md)
  now select the splines of the flight’s year as well as its day of the
  year.

- [`correct_flights_data()`](https://ggcostoya.github.io/throne/reference/correct_flights_data.md)
  could not be run with `time_correction = FALSE` unless a
  `time_correction_metric` was also given, and giving one silently
  switched time correction back on. `time_correction = FALSE` now always
  skips the time correction.

- [`rnp_otms_data()`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md)
  projected OTM coordinates to the mean of their UTM zone numbers, which
  is not a valid zone when OTMs straddle a zone boundary, and ignored
  the southern hemisphere. It now uses the zone of the mean longitude
  and the southern UTM projection for sites south of the equator.

### Other changes

- [`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
  is vectorised and runs in seconds instead of hours on large
  landscapes. [`Sys.sleep()`](https://rdrr.io/r/base/Sys.sleep.html)
  calls were removed from all functions.

- Functions no longer stop to ask for confirmation with
  [`readline()`](https://rdrr.io/r/base/readline.html).
  [`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
  warns instead when coverage is low or many tiles are unassigned.

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md),
  [`rnp_otms_data()`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md),
  [`gen_otm_splines()`](https://ggcostoya.github.io/throne/reference/gen_otm_splines.md)
  and
  [`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
  gain a `verbose` argument. Messages use
  [`message()`](https://rdrr.io/r/base/message.html).

- [`rnp_flights_data()`](https://ggcostoya.github.io/throne/reference/rnp_flights_data.md)
  reports the tile side length it uses, checks that each flight has
  exactly one metadata row and that flights end after they start.

- [`rnp_otms_data()`](https://ggcostoya.github.io/throne/reference/rnp_otms_data.md)
  accepts a single file as `path`, as documented, reads only `.csv`
  files and warns about OTM files without metadata.

- OTM-days without a spline (`NA` from
  [`gen_otm_splines()`](https://ggcostoya.github.io/throne/reference/gen_otm_splines.md))
  are treated as missing by downstream functions instead of causing
  errors.

- [`eval_flights_correction()`](https://ggcostoya.github.io/throne/reference/eval_flights_correction.md)
  returns the raw correction data when `summary = FALSE`, as documented.

- [`match_data()`](https://ggcostoya.github.io/throne/reference/match_data.md)
  falls back to `surf_temp` when `op_temp` is absent, as documented.

- The documentation of the example datasets now matches their contents.

- Vignettes load the installed package with
  [`library(throne)`](https://ggcostoya.github.io/throne/) instead of
  [`devtools::load_all()`](https://devtools.r-lib.org/reference/load_all.html).

- DESCRIPTION: title in title case, a new Description citing the
  accompanying paper, `BugReports`, removed placeholder author emails
  and the misspelled `Manteiner` field.

## throne 1.0

- Initial release.

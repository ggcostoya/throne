# Read and process OTM data

Read and processes data from multiple operative temperature model (OTM)
`.csv` files and adds metadata

## Usage

``` r
rnp_otms_data(
  path,
  rows_skip,
  date_col,
  time_col,
  op_temp_col,
  metadata,
  verbose = TRUE
)
```

## Arguments

- path:

  A character specifying either the path for a single or the folder for
  multiple OTM files in `.csv` format. The file needs to have at least a
  column with information on the moment (i.e., date and time of the day)
  when each measurement was made and a column with an operative
  temperature value for each measurement

- rows_skip:

  An integer \>= 0 indicating the rows to skip when reading OTM `.csv`
  files. If omitted, it defaults to `0`.

- date_col:

  An integer \>= 1 indicating the column in the OTM `.csv` file that
  contains date of the measurement. Dates can be in MM/DD/YYYY,
  DD/MM/YYYY or YYYY/MM/DD format (tried in that order, keeping the
  first that reads every row), followed by the time (HH:MM:SS or HH:MM,
  24-hour or with AM/PM) if `time_col` is not specified.

- time_col:

  An integer \>= 1 indicating the column in the OTM `.csv` file that
  contains the time of the measurement. Times need to be in HH:MM:SS or
  HH:MM format. If not specified, it will try to extract the date
  information from `date_col`.

- op_temp_col:

  An integer \>= 1 indicating the column column in the OTM `.csv` file
  that contains the operative temperature measurement

- metadata:

  A `tibble` or `data.frame` containing metadata related to each OTM. It
  must include an `otm_id` character column matching the names of each
  of the OTM files and numeric columns for `latitude` and `longitude`

- verbose:

  If `TRUE` (default), progress messages and a progress bar are shown.

## Value

A `tibble` where each row represents a unique operative temperature
measurement (`op_temp`) taken by a given OTM (specified by `otm_id`),
that occurred in a given `year`, date of the year (`doy`) and minute of
the day (`mod`). The `tibble` will have as many additional columns as
metadata characteristics included in `metadata`.

## Examples

``` r
# write the recordings of two example OTMs as .csv files, with the date and
# time in the first column and the temperature in the second
path <- file.path(tempdir(), "otms")
dir.create(path, showWarnings = FALSE)
for(id in c("OTM01", "OTM07")){
  otm <- otms_data[otms_data$otm_id == id, ]
  moment <- as.POSIXct(paste0(otm$year, "-01-01"), tz = "UTC") +
    (otm$doy - 1) * 86400 + otm$mod * 60
  utils::write.csv(data.frame(date_time = format(moment, "%m/%d/%Y %H:%M"),
                              temperature = otm$op_temp),
                   file.path(path, paste0(id, ".csv")), row.names = FALSE)
}

# read and process them
otms <- rnp_otms_data(path, date_col = 1, op_temp_col = 2,
                      metadata = otms_metadata)
#> `time_col` not specified, time will be obtained from date column
#> Reading and processing OTMs data...
#> OTM data reading and processing complete!
head(otms)
#>   otm_id year doy mod op_temp microhabitat orientation latitude longitude
#> 1  OTM01 2023 236 367    13.5      outcrop           N 39.86873  -119.627
#> 2  OTM01 2023 236 369    13.5      outcrop           N 39.86873  -119.627
#> 3  OTM01 2023 236 371    13.5      outcrop           N 39.86873  -119.627
#> 4  OTM01 2023 236 373    13.5      outcrop           N 39.86873  -119.627
#> 5  OTM01 2023 236 375    13.5      outcrop           N 39.86873  -119.627
#> 6  OTM01 2023 236 377    13.5      outcrop           N 39.86873  -119.627
#>   elevation        x       y
#> 1   1311.73 275314.9 4416490
#> 2   1311.73 275314.9 4416490
#> 3   1311.73 275314.9 4416490
#> 4   1311.73 275314.9 4416490
#> 5   1311.73 275314.9 4416490
#> 6   1311.73 275314.9 4416490

# plot the temperature recorded by each OTM over the days of the deployment
if(requireNamespace("ggplot2", quietly = TRUE)){
  ggplot2::ggplot(otms, ggplot2::aes(x = doy + mod / 1440, y = op_temp,
                                     colour = otm_id)) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "Day of the year", y = "Operative temperature (\u00b0C)")
}

```

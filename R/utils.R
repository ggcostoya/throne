## Internal helpers ##

# Mean temperature predicted by a spline over every minute between `mod_start`
# and `mod_end`. Returns NA when there is no valid spline (gen_otm_splines()
# stores NA for days with too few measurements).
mean_spline_temp <- function(spline, mod_start, mod_end) {
  if (!inherits(spline, "smooth.spline")) return(NA_real_)
  mean(stats::predict(spline, mod_start:mod_end)$y)
}

# Parse a vector of dates written as MM/DD/YYYY, DD/MM/YYYY or YYYY/MM/DD. The
# first format that parses every date is used, in that order.
parse_dates <- function(dates) {
  for (parser in list(lubridate::mdy, lubridate::dmy, lubridate::ymd)) {
    parsed <- suppressWarnings(parser(dates))
    if (!anyNA(parsed)) return(parsed)
  }
  stop("incorrect `date` format in metadata, must be MM/DD/YYYY, DD/MM/YYYY or YYYY/MM/DD",
       call. = FALSE)
}

# Minute of the day from HH:MM strings
minute_of_day <- function(times, column) {
  parsed <- suppressWarnings(lubridate::hm(times))
  if (anyNA(parsed)) {
    stop("incorrect `", column, "` format in metadata, change to HH:MM", call. = FALSE)
  }
  lubridate::hour(parsed) * 60 + lubridate::minute(parsed)
}

# Validate flight metadata and add year, month, doy, mod_start and mod_end
prepare_flight_metadata <- function(metadata) {
  required <- c("flight_id", "date", "time_start", "time_end")
  missing_cols <- setdiff(required, colnames(metadata))
  if (length(missing_cols) > 0) {
    stop("column(s) missing in metadata: ",
         paste0("`", missing_cols, "`", collapse = ", "), call. = FALSE)
  }
  duplicated_ids <- unique(metadata$flight_id[duplicated(metadata$flight_id)])
  if (length(duplicated_ids) > 0) {
    stop("duplicated `flight_id` in metadata: ",
         paste(duplicated_ids, collapse = ", "), call. = FALSE)
  }

  date <- parse_dates(metadata$date)
  metadata$year <- lubridate::year(date)
  metadata$month <- lubridate::month(date)
  metadata$doy <- lubridate::yday(date)
  metadata$mod_start <- minute_of_day(metadata$time_start, "time_start")
  metadata$mod_end <- minute_of_day(metadata$time_end, "time_end")

  backwards <- metadata$mod_end <= metadata$mod_start
  if (any(backwards)) {
    stop("flights must end after they start (use 24-hour times); check: ",
         paste(metadata$flight_id[backwards], collapse = ", "), call. = FALSE)
  }
  metadata[, c("flight_id", "year", "month", "doy", "mod_start", "mod_end")]
}

# Progress bar that tolerates a single iteration and can be switched off;
# shown only in interactive sessions (it is noise in logs and knitted output)
progress_bar <- function(n, verbose) {
  if (!verbose || n < 1 || !interactive()) return(NULL)
  utils::txtProgressBar(min = 0, max = n, style = 3)
}

tick <- function(pb, i) {
  if (!is.null(pb)) utils::setTxtProgressBar(pb, i)
}

close_bar <- function(pb) {
  if (!is.null(pb)) close(pb)
}

# `.data` is the tidy-evaluation pronoun used inside ggplot2::aes()
utils::globalVariables(".data")

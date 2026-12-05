## Internal helpers ##

# Is each `mod` covered by the measurements a spline was fitted to? A minute is
# covered when a measurement was taken within one sampling interval of it, so
# splines are never used to extrapolate before the OTM started recording,
# after it stopped or across gaps in its recordings.
in_spline_range <- function(spline, mod){

  # no valid spline covers nothing
  if(!inherits(spline, "smooth.spline")){return(rep(FALSE, length(mod)))}

  # sampling interval of the OTM and distance to the closest measurement
  interval <- stats::median(diff(spline$x))
  closest <- vapply(mod, function(m) min(abs(spline$x - m)), numeric(1))

  return(closest <= interval)
}

# Mean temperature predicted by a spline over every minute between `mod_start`
# and `mod_end`. Returns NA when there is no valid spline (gen_otm_splines()
# stores NA for days with too few measurements) or when the OTM was not
# recording during part of that time.
mean_spline_temp <- function(spline, mod_start, mod_end){
  mods <- mod_start:mod_end
  if(!all(in_spline_range(spline, mods))){return(NA_real_)}
  return(mean(stats::predict(spline, mods)$y))
}

# Most frequent value of `x` rounded to one decimal (the mean if several values
# are equally frequent)
find_mode <- function(x){
  x <- round(x[!is.na(x)], digits = 1)
  ux <- unique(x)
  tab <- tabulate(match(x, ux))
  most_freq <- ux[tab == max(tab)]
  return(mean(most_freq))
}

# Move each OTM onto the closest tile of the flights. OTMs further than one tile
# from the flights (e.g., outside the area flown or in another coordinate
# system) are dropped with a warning, instead of being paired with an edge tile.
snap_otms_to_tiles <- function(otm_splines, flights_data){

  # coordinates of the tiles and their side length
  unique_x <- sort(unique(flights_data$x))
  unique_y <- sort(unique(flights_data$y))
  tile_size <- suppressWarnings(min(diff(unique_x), diff(unique_y)))

  # find closest x and y in flights for each OTM
  otms_xy <- unique(otm_splines[, c("otm_id", "x", "y")])
  far <- rep(FALSE, nrow(otms_xy))
  for(i in seq_len(nrow(otms_xy))){
    which_x <- which.min(abs(otms_xy$x[i] - unique_x))
    which_y <- which.min(abs(otms_xy$y[i] - unique_y))
    far[i] <- abs(otms_xy$x[i] - unique_x[which_x]) > tile_size |
      abs(otms_xy$y[i] - unique_y[which_y]) > tile_size
    otms_xy$x[i] <- unique_x[which_x]
    otms_xy$y[i] <- unique_y[which_y]
  }

  # drop OTMs that fall outside the flights
  if(any(far)){
    warning("OTM(s) more than one tile away from the flights were dropped: ",
            paste(otms_xy$otm_id[far], collapse = ", "), call. = FALSE)
    otms_xy <- otms_xy[!far, ]
  }

  # re-assign x and y coordinates to OTM splines
  otm_splines <- otm_splines[, !(names(otm_splines) %in% c("x", "y"))]
  otm_splines <- tibble::as_tibble(merge(otm_splines, otms_xy, by = "otm_id"))

  return(otm_splines)
}

# Pairs of surface (`surf_temp`, from the flights) and operative (`op_temp`,
# from the OTM splines) temperatures for every tile with an OTM in every flight.
# Shared by eval_flights_correction() and correct_flights_data().
correction_pairs <- function(flights_data, otm_splines){

  # identify each flight by its year, doy and mod start
  flight_id <- paste(flights_data$year, flights_data$doy, flights_data$mod_start, sep = "_")

  # place OTMs on the tiles of the flights
  otm_splines <- snap_otms_to_tiles(otm_splines, flights_data)

  # pair each OTM tile with the mean OTM temperature during each flight
  corr_data <- lapply(unique(flight_id), function(id){

    # filter flight of interest and splines on the day it took place
    flight <- flights_data[flight_id == id, ]
    flight_splines <- otm_splines[otm_splines$year == flight$year[1] &
                                    otm_splines$doy == flight$doy[1], ]

    # mean operative temperature of each OTM during the flight
    flight_splines$op_temp <- vapply(flight_splines$spline, mean_spline_temp, numeric(1),
                                     mod_start = flight$mod_start[1],
                                     mod_end = flight$mod_end[1])

    # merge flight tiles with OTMs and keep columns of interest
    pairs <- merge(flight, flight_splines, by = c("year", "doy", "x", "y"))
    pairs[, c("x", "y", "year", "doy", "mod_start", "mod_end", "surf_temp", "op_temp")]
  })
  corr_data <- do.call(rbind, corr_data)

  # drop OTM-days without a valid spline or not recording during the flight
  corr_data <- corr_data[!is.na(corr_data$op_temp), ]
  if(nrow(corr_data) == 0){
    stop("No tiles with OTMs found in the flights, check that coordinates match",
         call. = FALSE)}

  return(corr_data)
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

## Match Flights to OTM data ##

#' Match flights to OTM data
#'
#' Matches thermal dynamics of specific tiles (i.e., specific latitude and longitudes)
#' collected across multiple flights to the thermal dynamics of an operative
#' temperature model (OTM).
#'
#' Each tile is identified by its coordinates and is matched using only its own
#' temperature measurements. For every tile and OTM, the error is the mean
#' absolute difference between the tile's temperature in each flight and the
#' OTM's mean predicted temperature during that flight. The tile is assigned
#' the OTM with the lowest error. If several OTMs tie, the first in
#' alphabetical order of \code{otm_id} is assigned.
#'
#' @param flights_data A data frame of flights data obtained through \code{rnp_flights_data}
#'    and corrected using \code{correct_flights_data}. The temperature
#'    column should be \code{op_temp} but the function will also work if \code{surf_temp} is provided.
#' @param otm_splines A nested \code{tibble} obtained using \code{gen_otm_splines}
#' @param coverage_per A numeric between 0 - 1 indicating the minimum coverage that
#'    a tile should have across all flights provided in order to be included in the matching.
#'    Coverage is calculated as the number of times temperature was measured in a given tile
#'    divided by the total number of flights. Values >= 0.9 are recommended.
#'    The function warns if fewer than 50\% of tiles meet this coverage.
#'    Defaults to 0.9.
#' @param error_max The maximum average absolute error between temperature measurements
#'    of a tile and an OTM that makes a match between a tile and OTM valid.
#'    Error is calculated as the average absolute value between the OTM prediction
#'    and the temperature measurements of the tile. Defaults to 100,
#'    a sufficiently large number so all tiles are assigned regardless of error.
#'    The function warns if more than 10\% of tiles cannot be assigned.
#' @param verbose If \code{TRUE} (default), progress messages are shown.
#'
#' @return A matches data frame with columns for \code{x}, \code{y} (UTM coordinates),
#'    the \code{coverage} of each tile, the \code{otm_id} that best describes
#'    the thermal dynamics of that tile and the average absolute \code{error}
#'    between tile measurements and OTM predictions.
#'    Rows where \code{is.na(otm_id)} indicate tiles where \code{error} was not
#'    \code{<= error_max} for any of the OTMs provided.
#'
#' @examples
#' otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)
#' flights_data_corr <- correct_flights_data(flights_data, otm_splines,
#'                                           time_correction = TRUE,
#'                                           time_correction_metric = "mean",
#'                                           flight_specific_correction = FALSE)
#'
#' # match every tile to the OTM that best describes it
#' matches <- match_data(flights_data_corr, otm_splines, coverage_per = 0.9)
#' head(matches)
#'
#' # map the matching error
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   ggplot2::ggplot(matches, ggplot2::aes(x = x, y = y, fill = error)) +
#'     ggplot2::geom_raster() +
#'     ggplot2::scale_fill_viridis_c(option = "magma") +
#'     ggplot2::coord_equal() +
#'     ggplot2::labs(fill = "Error (\u00b0C)")
#' }
#'
#' @export

match_data <- function(flights_data, otm_splines, coverage_per = 0.9, error_max = 100,
                       verbose = TRUE){

  # checks
  if(coverage_per > 1 | coverage_per < 0){stop("`coverage_per` must be between > 0 & <= 1")}
  if(error_max < 0){stop("`error_max` must be positive")}

  # check if operative temperature column is provided
  if(!"op_temp" %in% colnames(flights_data)){
    if(!"surf_temp" %in% colnames(flights_data)){
      stop("No column indicating temperature found")}
    warning("Column `op_temp` not found, the matching will proceed using `surf_temp`")
    flights_data$op_temp <- flights_data$surf_temp
  }
  flights_data <- flights_data[!is.na(flights_data$op_temp), ]

  # identify flights and tiles
  flight_cols <- c("year", "doy", "mod_start", "mod_end")
  flight_key <- do.call(paste, flights_data[, flight_cols])
  flights <- unique(flights_data[, flight_cols])
  flights_key <- do.call(paste, flights)
  tile_key <- paste(flights_data$x, flights_data$y)
  tiles <- unique(flights_data[, c("x", "y")])
  tiles_key <- paste(tiles$x, tiles$y)
  n_flights <- nrow(flights)
  n_tiles <- nrow(tiles)

  # tiles x flights matrix of temperatures (repeated measurements are averaged)
  cell <- match(tile_key, tiles_key) + (match(flight_key, flights_key) - 1) * n_tiles
  sums <- rowsum(flights_data$op_temp, cell, reorder = FALSE)
  counts <- rowsum(rep(1, length(cell)), cell, reorder = FALSE)
  observed <- matrix(NA_real_, n_tiles, n_flights)
  observed[as.integer(rownames(sums))] <- sums / counts

  # filter tiles by coverage
  coverage <- rowSums(!is.na(observed)) / n_flights
  keep <- coverage >= coverage_per
  if(mean(keep) < 0.5){
    warning("Coverage was >= ", coverage_per * 100, "% in only ",
            round(mean(keep) * 100, digits = 2),
            "% of tiles, consider reducing `coverage_per`")
  }else if(verbose){
    message("Coverage was >= ", coverage_per * 100, "% in ",
            round(mean(keep) * 100, digits = 2), "% of tiles")
  }
  if(!any(keep)){stop("No tiles meet the coverage threshold, reduce `coverage_per`")}
  observed <- observed[keep, , drop = FALSE]
  tiles <- tiles[keep, , drop = FALSE]
  coverage <- coverage[keep]

  # flights x OTMs matrix of mean predicted operative temperatures
  otm_ids <- sort(unique(as.character(otm_splines$otm_id)), method = "radix")
  predicted <- matrix(NA_real_, n_flights, length(otm_ids))
  spline_otm <- match(as.character(otm_splines$otm_id), otm_ids)
  for(f in seq_len(n_flights)){
    day <- which(otm_splines$year == flights$year[f] & otm_splines$doy == flights$doy[f])
    for(k in day){
      predicted[f, spline_otm[k]] <- mean_spline_temp(
        otm_splines$spline[[k]], flights$mod_start[f], flights$mod_end[f])
    }
  }

  # mean absolute error of every tile against every OTM
  if(verbose){message("Matching tiles to OTMs...")}
  errors <- vapply(seq_along(otm_ids), function(j){
    rowMeans(abs(sweep(observed, 2, predicted[, j])), na.rm = TRUE)
  }, numeric(nrow(observed)))
  errors <- matrix(errors, ncol = length(otm_ids))
  errors[is.nan(errors)] <- NA

  # best OTM for each tile
  best <- max.col(-replace(errors, is.na(errors), Inf), ties.method = "first")
  error <- errors[cbind(seq_along(best), best)]
  otm_id <- otm_ids[best]

  # assign NA to inaccurate matches and prepare dataset for return
  unassigned <- is.na(error) | error > error_max
  otm_id[unassigned] <- NA
  error[unassigned] <- NA
  matches <- data.frame(x = tiles$x, y = tiles$y, coverage = coverage,
                        error = error, otm_id = otm_id)
  matches <- matches[order(matches$x, matches$y), ]
  rownames(matches) <- NULL

  # posterior checks about matching
  unassigned_per <- round(mean(unassigned) * 100, digits = 2)
  if(mean(unassigned) > 0.1){
    warning(unassigned_per, "% of tiles could not be assigned to any OTM, ",
            "consider increasing `error_max`")
  }else if(verbose){
    message(unassigned_per, "% of tiles could not be assigned to any OTM")
  }

  if(verbose){message("Done!")}
  return(matches)
}

## Correct flights data ##

#' Correct flights data
#'
#' Corrects flights data to transform IR-measured temperatures into operative temperatures
#'
#' @param flights_data A data frame of flights data obtained through the \code{rnp_flights_data}
#'    function.
#' @param otm_splines A nested \code{tibble} obtained using the \code{gen_otm_splines} function.
#' @param time_correction A logical value (\code{TRUE} or \code{FALSE})
#'    indicating whether first correction step should be applied. If set to \code{TRUE},
#'    the function will add the mean, median or mode (based on \code{time_correction_metric},
#'    see below) bias between all surface and operative temperatures in tiles where
#'    OTMs were present to all surface temperature measurements within a flight.
#'    The goal of applying a time correction is to account for day and time-specific
#'    systematic biases between operative and surface temperatures which may be a
#'    by product of the inherent nature of thermal imaging (e.g., measurements being
#'    influenced by light conditions, sensor calibration. etc.).
#'    \code{time_correction = TRUE} if \code{flight_specific_correction = FALSE} is
#'    recommended.
#' @param time_correction_metric A character string indicating the metric to be
#'    used to perform the time correction. The metric can be either \code{"mean"},
#'    \code{"median"} or \code{"mode"}.For most cases, \code{"mean"} is recommended
#'    but \code{"median"} could be used if outliers are detected. To evaluate
#'    the best method, use the function \code{eval_flights_correction} also
#'    included in \code{throne}.
#'    Ignored when \code{time_correction = FALSE}.
#' @param flight_specific_correction A logical value (\code{TRUE} or \code{FALSE})
#'    indicating whether the second correction step should be applied to all flights
#'    or each flight specifically. If set to \code{TRUE} the second correction
#'    step will also incorporate the effects of day of the year and minute of day
#'    into the linear model from which the correction will be performed.
#' @param calibration How the second correction step converts surface into
#'    operative temperatures. With \code{"direct"} (default), operative
#'    temperature is modelled as a function of surface temperature and predicted
#'    from it. With \code{"inverse"} (the method of Alujević et al. 2025),
#'    surface temperature is modelled as a function of operative temperature and
#'    the model is inverted. The direct calibration minimizes the error of each
#'    corrected temperature, but it pulls extreme temperatures towards the mean
#'    when the relationship is weak; the inverse calibration preserves the range
#'    of temperatures, but amplifies noise when the relationship is weak.
#' @return A processed \code{flights_data} \code{tibble} where IR-measured surface
#'    temperatures (\code{surf_temp}) has been corrected to operative
#'    temperatures (\code{op_temp}). The linear model used for the correction
#'    is kept in its \code{"correction_model"} attribute. If the time correction
#'    is applied, flights without tiles where OTMs were recording cannot be
#'    corrected and get \code{NA}, with a warning.
#'
#' @examples
#' otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)
#'
#' # correct the example flights by time (mean bias) and temperature
#' flights_data_corr <- correct_flights_data(flights_data, otm_splines,
#'                                           time_correction = TRUE,
#'                                           time_correction_metric = "mean",
#'                                           flight_specific_correction = FALSE)
#' head(flights_data_corr)
#'
#' # model used for the correction
#' summary(attr(flights_data_corr, "correction_model"))$r.squared
#'
#' # map one flight before and after the correction
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   before <- flights_data[flights_data$mod_start == 741, ]
#'   after <- flights_data_corr[flights_data_corr$mod_start == 741, ]
#'   both <- rbind(data.frame(before[, c("x", "y")], temp = before$surf_temp,
#'                            stage = "Surface temperature"),
#'                 data.frame(after[, c("x", "y")], temp = after$op_temp,
#'                            stage = "Operative temperature"))
#'   both$stage <- factor(both$stage, levels = c("Surface temperature",
#'                                               "Operative temperature"))
#'   ggplot2::ggplot(both, ggplot2::aes(x = x, y = y, fill = temp)) +
#'     ggplot2::geom_raster() +
#'     ggplot2::scale_fill_viridis_c(option = "magma") +
#'     ggplot2::facet_wrap(~ stage) +
#'     ggplot2::coord_equal()
#' }
#'
#' @export

correct_flights_data <- function(flights_data, otm_splines,
                                 time_correction, time_correction_metric,
                                 flight_specific_correction,
                                 calibration = "direct"){

  # checks
  if(missing(time_correction)){stop("Missing `time_correction`, set to TRUE or FALSE")}
  if(!isTRUE(time_correction) && !isFALSE(time_correction)){
    stop("`time_correction` must be TRUE or FALSE")}
  if(isTRUE(time_correction)){
    if(missing(time_correction_metric)){
      stop("`time_correction` is applied but `time_correction_metric` is missing, ",
           "set to 'mean', 'median' or 'mode'")}
    if(!isTRUE(time_correction_metric %in% c("mean", "median", "mode"))){
      stop("`time_correction_metric` must be 'mean', 'median' or 'mode'")}
  }
  if(missing(flight_specific_correction)){
    stop("Missing `flight_specific_correction`, set to TRUE or FALSE")}
  if(!isTRUE(flight_specific_correction) && !isFALSE(flight_specific_correction)){
    stop("`flight_specific_correction` must be TRUE or FALSE")}
  if(!isTRUE(calibration %in% c("inverse", "direct"))){
    stop("`calibration` must be 'inverse' or 'direct'")}

  # pair surface and operative temperatures of tiles with OTMs in every flight
  corr_data <- correction_pairs(flights_data, otm_splines)

  # calculate time correction factors with user metric and apply them
  if(isTRUE(time_correction)){
    metric <- switch(time_correction_metric,
                     mean = mean, median = stats::median, mode = find_mode)
    time_correction_factors <- corr_data |>
      dplyr::group_by(get("year"), get("doy"), get("mod_start")) |>
      dplyr::summarise(time_corr_factor = metric(get("op_temp") - get("surf_temp"))) |>
      dplyr::ungroup()
    colnames(time_correction_factors) <- c("year", "doy", "mod_start", "time_corr_factor")

    # apply correction to correction data and flights
    corr_data <- merge(corr_data, time_correction_factors,
                       by = c("year", "doy", "mod_start"), all = TRUE)
    corr_data$surf_temp <- corr_data$surf_temp + corr_data$time_corr_factor
    flights_data <- merge(flights_data, time_correction_factors,
                          by = c("year", "doy", "mod_start"), all = TRUE)
    flights_data$surf_temp <- flights_data$surf_temp + flights_data$time_corr_factor

    # flights without OTM tiles have no time correction factor
    uncorrected <- unique(flights_data[is.na(flights_data$time_corr_factor),
                                       c("year", "doy", "mod_start")])
    if(nrow(uncorrected) > 0){
      warning(nrow(uncorrected), " flight(s) had no tiles with recording OTMs and ",
              "could not be time corrected, their `op_temp` is NA: ",
              paste(uncorrected$year, uncorrected$doy, uncorrected$mod_start,
                    sep = "_", collapse = ", "), call. = FALSE)}
  }

  # model linking surface and operative temperatures, with doy and mod for
  # flight specific corrections
  predictors <- if(isTRUE(flight_specific_correction)) " + doy + mod_start" else ""
  if(calibration == "direct"){

    # predict operative temperature from surface temperature
    model <- stats::lm(stats::as.formula(paste("op_temp ~ surf_temp", predictors)),
                       data = corr_data)
    flights_data$op_temp <- stats::predict(model, newdata = flights_data)

  }else{

    # model surface temperature from operative temperature and invert the model
    model <- stats::lm(stats::as.formula(paste("surf_temp ~ op_temp", predictors)),
                       data = corr_data)
    b <- model$coefficients
    offset <- if(isTRUE(flight_specific_correction)){
      b[["doy"]] * flights_data$doy + b[["mod_start"]] * flights_data$mod_start
    }else{
      0
    }
    flights_data$op_temp <- (flights_data$surf_temp - b[["(Intercept)"]] - offset) / b[["op_temp"]]

  }

  # select columns of interest, keep the model and return
  flights_data <- flights_data[, c("x", "y", "year", "doy", "mod_start", "mod_end", "op_temp")]
  attr(flights_data, "correction_model") <- model

  return(flights_data)
}

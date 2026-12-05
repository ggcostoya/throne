## Evaluate flight correction ##

#' Evaluate flight correction
#'
#' Allows users to evaluate the flight correction process
#'
#' @param flights_data A data frame of flights data obtained through the \code{rnp_flights_data}
#'    function.
#' @param otm_splines A nested \code{tibble} obtained using the \code{gen_otm_splines} function.
#' @param summary If set to \code{TRUE}, the function returns a summary dataset of the correction
#'    process. If set to \code{FALSE} (default), the function returns a raw correction dataset
#'
#' @return If \code{summary = TRUE}, a summary dataset with information on the mean, median,
#'    mode, standard deviation, skewness, minimum and maximum bias between surface and operative temperatures
#'    for every flight considered. If \code{summary = FALSE}, the function returns
#'    a raw correction dataset with all observations of surface temperature
#'    (\code{surf_temp}) and operative temperature (\code{op_temp}) for all tiles
#'    where OTMs were deployed for all flights considered. OTMs more than one tile
#'    away from the flights are dropped with a warning, and OTMs that were not
#'    recording during a flight are left out of that flight.
#'
#' @examples
#' otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)
#'
#' # surface and operative temperature of every OTM tile in every flight
#' correction_data <- eval_flights_correction(flights_data, otm_splines)
#' head(correction_data)
#'
#' # summary of the bias of each flight
#' eval_flights_correction(flights_data, otm_splines, summary = TRUE)
#'
#' # surface against operative temperature, with the 1:1 line
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   ggplot2::ggplot(correction_data, ggplot2::aes(x = op_temp, y = surf_temp,
#'                                                 colour = mod_start)) +
#'     ggplot2::geom_point() +
#'     ggplot2::geom_abline(intercept = 0, slope = 1, linetype = 2) +
#'     ggplot2::labs(x = "Operative temperature (\u00b0C)",
#'                   y = "Surface temperature (\u00b0C)")
#' }
#'
#' @export

eval_flights_correction <- function(flights_data, otm_splines, summary = FALSE){

  # pair surface and operative temperatures of tiles with OTMs in every flight
  corr_data <- correction_pairs(flights_data, otm_splines)

  # return raw correction data unless a summary is requested
  if(!isTRUE(summary)){return(corr_data)}

  # send message
  message("Summary statistics of bias between op_temp and surf_temp provided")

  # define function to calculate skewness
  skew <- function(x){
    x <- x[!is.na(x)]
    n <- length(x)
    skw <- (n / ((n - 1) * (n - 2))) * sum(((x - mean(x)) / stats::sd(x))^3)
    return(skw)
  }

  # generate evaluation summary statistics
  eval_summary <- corr_data |>
    dplyr::mutate(bias = get("op_temp") - get("surf_temp")) |>
    dplyr::group_by(get("year"), get("doy"), get("mod_start"), get("mod_end")) |>
    dplyr::summarise(mean_bias = mean(get("bias"), na.rm = TRUE),
                     median_bias = stats::median(get("bias"), na.rm = TRUE),
                     mode_bias = find_mode(get("bias")),
                     sd_bias = stats::sd(get("bias"), na.rm = TRUE),
                     skewness_bias = skew(get("bias")),
                     max_bias = max(get("bias"), na.rm = TRUE),
                     min_bias = min(get("bias"), na.rm = TRUE),
                     max_abs_bias = max(abs(get("bias")), na.rm = TRUE),
                     min_abs_bias = min(abs(get("bias")), na.rm = TRUE)) |>
    dplyr::ungroup()
  names(eval_summary)[1:4] <- c("year", "doy", "mod_start", "mod_end")

  return(eval_summary)
}

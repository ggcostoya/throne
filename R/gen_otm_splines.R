## Generate OTM splines

#' Generate OTM splines
#'
#' Generate a unique spline model for each OTM on each date (Julian) while the OTM was measuring
#'
#' @param otm_data An OTM data \code{tibble} obtained via the function
#'    \code{rnp_otms_data}.
#' @param knot_p The number of knots the spline model should have to describe the
#'    temperature dynamics of the OTM for a given day taken as a proportion
#'    (between 0 and 1) of the total number of operative measurements in a
#'    given day. It is capped at one knot per distinct minute measured. The
#'    smoothness of each spline is then chosen by generalized cross-validation
#'    (GCV) in \code{stats::smooth.spline}, so \code{knot_p} sets how flexible
#'    the spline can be at most rather than exactly how wiggly it is.
#' @param verbose If \code{TRUE} (default), progress messages and a progress
#'    bar are shown.
#'
#' @return A nested data frame (\code{tibble}) with columns for \code{otm_id},
#'    \code{year}, \code{doy} and \code{spline}. The spline column is nested and
#'    contains a OTM, year and DOY \code{smooth.spline} model with the specified
#'    number of knots. Days with too few measurements to fit a spline (4 knots
#'    or fewer) have \code{NA} in the spline column; downstream functions treat
#'    these OTM-days as missing.
#'
#' @examples
#' # fit a spline to each OTM and day of the example data
#' otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1)
#' otm_splines
#'
#' # compare the measurements of one OTM on one day with its spline
#' otm <- otms_data[otms_data$otm_id == "OTM01" & otms_data$doy == 237, ]
#' spline <- otm_splines$spline[[which(otm_splines$otm_id == "OTM01" &
#'                                       otm_splines$doy == 237)]]
#' otm$spline <- stats::predict(spline, otm$mod)$y
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   ggplot2::ggplot(otm, ggplot2::aes(x = mod / 60)) +
#'     ggplot2::geom_point(ggplot2::aes(y = op_temp), alpha = 0.3) +
#'     ggplot2::geom_line(ggplot2::aes(y = spline), colour = "#b73779", linewidth = 1) +
#'     ggplot2::labs(x = "Hour of the day", y = "Operative temperature (\u00b0C)")
#' }
#'
#' @export

gen_otm_splines <- function(otm_data, knot_p, verbose = TRUE){

  # check knot_p is valid
  if(missing(knot_p) || !is.numeric(knot_p) || length(knot_p) != 1){
    stop("`knot_p` must be a single number between 0 & 1")}
  if(!dplyr::between(knot_p, 0, 1)){stop("`knot_p` must be between 0 & 1")}

  # extract unique OTM + doy data to hold the splines
  otm_splines <- otm_data[, !(names(otm_data) %in% c("op_temp", "mod"))]
  otm_splines <- unique(otm_splines)

  # rows of each OTM and doy in the data
  day_key <- paste(otm_data$otm_id, otm_data$year, otm_data$doy)
  day_rows <- split(seq_len(nrow(otm_data)), day_key)

  # set up progress bar
  if(verbose){message("Generating OTM & doy-specific spline models...")}
  pb <- progress_bar(nrow(otm_splines), verbose)

  # calculate splines
  otm_spline_list <- lapply(seq_len(nrow(otm_splines)), function(i){

    # select columns of interest, order and prepare data for splining
    rows <- day_rows[[paste(otm_splines$otm_id[i], otm_splines$year[i], otm_splines$doy[i])]]
    otm_x <- otm_data[rows, c("op_temp", "mod")]
    otm_x <- otm_x[order(otm_x$mod), ] # order by minute of the day
    otm_x <- otm_x[!is.na(otm_x$mod) & !is.na(otm_x$op_temp), ] # remove NA observations

    # number of knots, at most one per distinct minute measured
    knot_n <- min(ceiling(nrow(otm_x) * knot_p), length(unique(otm_x$mod)))

    # fit a spline only if there are enough knots, otherwise spline is NA
    tick(pb, i)
    if(knot_n > 3){
      stats::smooth.spline(x = otm_x$mod, y = otm_x$op_temp, nknots = knot_n, cv = FALSE)
    }else{
      NA
    }
  })
  close_bar(pb)
  if(verbose){
    n_na <- sum(!vapply(otm_spline_list, inherits, logical(1), "smooth.spline"))
    if(n_na > 0){
      message(n_na, " OTM-day(s) had too few measurements and have no spline (NA)")}
    message("Spline generation complete")
  }

  # add spline to the otm_splines tibble
  otm_splines$spline <- otm_spline_list

  return(tibble::as_tibble(otm_splines))
}

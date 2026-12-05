## Predict thermal landscape ##

#' Predict thermal landscape
#'
#' Predicts a thermal landscape by integrating information from an OTM-tile match
#' object and an \code{otm_splines} object for a specified range of days of the
#' year (\code{doy}) and minutes of the day (\code{mod}).
#'
#' @param matches A matches data frame obtained using the \code{match_data} function.
#' @param otm_splines A nested \code{tibble} obtained using the \code{gen_otm_splines} function.
#' @param doy An integer or vector of integers indicating the day(s) of the year
#'    (\code{doy}) for which the thermal landscape should be predicted. All elements within
#'    \code{doy} must be within the range between when the OTMs started and finished
#'    recording operative temperatures.
#' @param mod A numeric vector of length >=1 indicating the minute(s) of the
#'    day (\code{mod}) for which the thermal landscape should be predicted. All elements
#'    within \code{mod} must fall within the 0 to 1440 range. If \code{mod} includes
#'    values when the OTMs were not recording the function will remove them and provide
#'    a diagnostics message indicating the percentage of predictions removed.
#'    An OTM counts as recording at a given minute when it took a measurement
#'    within one sampling interval of it, so splines are never extrapolated
#'    before an OTM started recording, after it stopped or across gaps.
#' @param year The year for which the thermal landscape should be predicted.
#'    Only needed when \code{otm_splines} contains more than one year.
#'
#' @return A data frame with a predicted thermal landscape with \code{x}, \code{y},
#'    (UTM coordinates), \code{doy},\code{mod} and predicted operative temperature
#'    columns (\code{pred_op_temp}).
#'
#' @examples
#' otm_splines <- gen_otm_splines(otms_data, knot_p = 0.1, verbose = FALSE)
#'
#' # predict the example site every three hours on day 237 (24 August 2023)
#' prediction <- predict_thermal_landscape(matches, otm_splines, doy = 237,
#'                                         mod = seq(6 * 60, 18 * 60, by = 180))
#' head(prediction)
#'
#' # map the predicted operative temperature at each time
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   ggplot2::ggplot(prediction, ggplot2::aes(x = x, y = y, fill = pred_op_temp)) +
#'     ggplot2::geom_raster() +
#'     ggplot2::scale_fill_viridis_c(option = "magma") +
#'     ggplot2::facet_wrap(~ mod / 60) +
#'     ggplot2::coord_equal() +
#'     ggplot2::labs(fill = "Predicted operative\ntemperature (\u00b0C)")
#' }
#'
#' @export

predict_thermal_landscape <- function(matches, otm_splines, doy, mod, year = NULL){

  # select the year to predict
  years <- unique(otm_splines$year)
  if(is.null(year)){
    if(length(years) > 1){
      stop("`otm_splines` has more than one year (", paste(sort(years), collapse = ", "),
           "), set `year`")}
    year <- years
  }
  if(length(year) != 1 || !year %in% years){
    stop("`year` must be one of the years in `otm_splines`: ",
         paste(sort(years), collapse = ", "))}
  otm_splines <- otm_splines[otm_splines$year == year, ]
  has_spline <- vapply(otm_splines$spline, inherits, logical(1), "smooth.spline")

  # check if doy and mod fall within range
  if(!all(doy %in% unique(otm_splines$doy))){
    stop(paste("Some `doy` not available, set between",
               min(otm_splines$doy), "and", max(otm_splines$doy), sep = " "))}
  if(!all(mod >= 0 & mod <= 1440)){
    stop("Some `mod` fall outside day range, set between 0 and 1440")}

  # generate thermal landscape object
  landscape <- matches[, !names(matches) %in% "error"]
  landscape <- landscape[!is.na(landscape$otm_id),]
  otm_ids <- unique(landscape$otm_id)

  # predict operative temperatures for every OTM, doy and mod
  combos <- expand.grid(otm_id = otm_ids, doy = doy, stringsAsFactors = FALSE)
  pred <- lapply(seq_len(nrow(combos)), function(i){
    k <- which(otm_splines$otm_id == combos$otm_id[i] & otm_splines$doy == combos$doy[i])
    if(length(k) > 0 && has_spline[k[1]]){
      spline <- otm_splines$spline[[k[1]]]
      pred_op_temp <- stats::predict(spline, mod)$y
      pred_op_temp[!in_spline_range(spline, mod)] <- NA # only when the OTM was recording
    }else{
      pred_op_temp <- rep(NA_real_, length(mod))
    }
    data.frame(otm_id = combos$otm_id[i], doy = combos$doy[i], mod = mod,
               pred_op_temp = pred_op_temp)
  })
  pred <- do.call(rbind, pred)

  # merge landscape with predictions and clean output
  landscape_pred <- merge(landscape, pred, by = "otm_id", all = TRUE)

  # remove predictions when OTMs were not recording or had no spline
  temps_removed <- sum(is.na(landscape_pred$pred_op_temp))
  if(temps_removed > 0){
    message(paste(round(100 *(temps_removed/nrow(landscape_pred)), digits = 2),
                  "% of predictions were removed because OTMs were not recording",
                  "at that time or had no spline that day"))}
  landscape_pred <- landscape_pred[!is.na(landscape_pred$pred_op_temp),]
  rownames(landscape_pred) <- NULL

  return(landscape_pred)
}

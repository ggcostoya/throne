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
#' @param year The year for which the thermal landscape should be predicted.
#'    Only needed when \code{otm_splines} contains more than one year.
#'
#' @return A data frame with a predicted thermal landscape with \code{x}, \code{y},
#'    (UTM coordinates), \code{doy},\code{mod} and predicted operative temperature
#'    columns (\code{pred_op_temp}).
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

  # get minimum and maximum doy
  min_doy <- min(otm_splines$doy, na.rm = T)
  max_doy <- max(otm_splines$doy, na.rm = T)

  # latest first minute recorded on the first day and earliest last minute
  # recorded on the last day across all OTMs
  first_day <- otm_splines$spline[otm_splines$doy == min_doy & has_spline]
  last_day <- otm_splines$spline[otm_splines$doy == max_doy & has_spline]
  min_mod <- max(vapply(first_day, function(s) min(s$x), numeric(1)), -Inf)
  max_mod <- min(vapply(last_day, function(s) max(s$x), numeric(1)), Inf)

  # generate thermal landscape object
  landscape <- matches[, !names(matches) %in% "error"]
  landscape <- landscape[!is.na(landscape$otm_id),]
  otm_ids <- unique(landscape$otm_id)

  # predict operative temperatures for every OTM, doy and mod
  combos <- expand.grid(otm_id = otm_ids, doy = doy, stringsAsFactors = FALSE)
  pred <- lapply(seq_len(nrow(combos)), function(i){
    k <- which(otm_splines$otm_id == combos$otm_id[i] & otm_splines$doy == combos$doy[i])
    if(length(k) > 0 && has_spline[k[1]]){
      pred_op_temp <- stats::predict(otm_splines$spline[[k[1]]], mod)$y
    }else{
      pred_op_temp <- rep(NA_real_, length(mod))
    }
    data.frame(otm_id = combos$otm_id[i], doy = combos$doy[i], mod = mod,
               pred_op_temp = pred_op_temp)
  })
  pred <- do.call(rbind, pred)

  # merge landscape with predictions and clean output
  landscape_pred <- merge(landscape, pred, by = "otm_id", all = TRUE)

  # remove predictions that fell outside of the range when OTMs were recording
  landscape_pred$pred_op_temp <- ifelse(
    landscape_pred$doy == min_doy & landscape_pred$mod < min_mod, NA,
    landscape_pred$pred_op_temp)
  landscape_pred$pred_op_temp <- ifelse(
    landscape_pred$doy == max_doy & landscape_pred$mod > max_mod, NA,
    landscape_pred$pred_op_temp)
  temps_removed <- sum(is.na(landscape_pred$pred_op_temp))
  if(temps_removed > 0){
    message(paste(round(100 *(temps_removed/nrow(landscape_pred)), digits = 2),
                  "% of predictions were removed because OTMs were not recording",
                  "at that time or had no spline that day"))}
  landscape_pred <- landscape_pred[!is.na(landscape_pred$pred_op_temp),]
  rownames(landscape_pred) <- NULL

  return(landscape_pred)
}

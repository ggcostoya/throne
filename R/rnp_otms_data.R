
## Read and process OTMs data ##

#' Read and process OTM data
#'
#' Read and processes data from multiple operative temperature model (OTM)
#' \code{.csv} files and adds metadata
#'
#' @param path A character specifying either the path for a single or the folder
#'    for multiple OTM files in \code{.csv} format. The file needs to have at least a
#'    column with information on the moment (i.e., date and time of the day) when
#'    each measurement was made and a column with an operative temperature value
#'    for each measurement
#' @param rows_skip An integer >= 0 indicating the rows to skip when reading
#'    OTM \code{.csv} files. If omitted, it defaults to \code{0}.
#' @param date_col An integer >= 1 indicating the column in the OTM \code{.csv} file
#'    that contains date of the measurement. Dates can be in MM/DD/YYYY,
#'    DD/MM/YYYY or YYYY/MM/DD format (tried in that order, keeping the first
#'    that reads every row), followed by the time (HH:MM:SS or HH:MM, 24-hour or
#'    with AM/PM) if \code{time_col} is not specified.
#' @param time_col An integer >= 1 indicating the column in the OTM \code{.csv} file
#'    that contains the time of the measurement. Times need to be in HH:MM:SS or HH:MM
#'    format. If not specified, it will try to extract the date information
#'    from \code{date_col}.
#' @param op_temp_col An integer >= 1 indicating the column column in the
#'    OTM \code{.csv} file that contains the operative temperature measurement
#' @param metadata A \code{tibble} or \code{data.frame} containing metadata related to each
#'    OTM. It must include an \code{otm_id} character column matching the names of each
#'    of the OTM files and numeric columns for \code{latitude} and \code{longitude}
#' @param verbose If \code{TRUE} (default), progress messages and a progress
#'    bar are shown.
#'
#' @return A \code{tibble} where each row represents a unique operative temperature
#'    measurement (\code{op_temp}) taken by a given OTM (specified by \code{otm_id}),
#'    that occurred in a given \code{year}, date of the year (\code{doy}) and minute of
#'    the day (\code{mod}). The \code{tibble} will have as many additional columns as
#'    metadata characteristics included in \code{metadata}.
#'
#' @examples
#' # write the recordings of two example OTMs as .csv files, with the date and
#' # time in the first column and the temperature in the second
#' path <- file.path(tempdir(), "otms")
#' dir.create(path, showWarnings = FALSE)
#' for(id in c("OTM01", "OTM07")){
#'   otm <- otms_data[otms_data$otm_id == id, ]
#'   moment <- as.POSIXct(paste0(otm$year, "-01-01"), tz = "UTC") +
#'     (otm$doy - 1) * 86400 + otm$mod * 60
#'   utils::write.csv(data.frame(date_time = format(moment, "%m/%d/%Y %H:%M"),
#'                               temperature = otm$op_temp),
#'                    file.path(path, paste0(id, ".csv")), row.names = FALSE)
#' }
#'
#' # read and process them
#' otms <- rnp_otms_data(path, date_col = 1, op_temp_col = 2,
#'                       metadata = otms_metadata)
#' head(otms)
#'
#' # plot the temperature recorded by each OTM over the days of the deployment
#' if(requireNamespace("ggplot2", quietly = TRUE)){
#'   ggplot2::ggplot(otms, ggplot2::aes(x = doy + mod / 1440, y = op_temp,
#'                                      colour = otm_id)) +
#'     ggplot2::geom_line() +
#'     ggplot2::labs(x = "Day of the year", y = "Operative temperature (\u00b0C)")
#' }
#'
#' @export

rnp_otms_data <- function(path, rows_skip, date_col, time_col, op_temp_col,
                          metadata, verbose = TRUE){

  # define rows to skip, time and date column if not specified
  rows_skip <- ifelse(missing(rows_skip),0,rows_skip)
  time_col <- ifelse(missing(time_col),date_col,time_col)
  if(time_col == date_col && verbose){
    message("`time_col` not specified, time will be obtained from date column")}

  # run checks
  if(!is.character(path)){stop("path must be a character string")}
  if(!is.data.frame(metadata)){stop("metadata must be a data frame")}
  if(rows_skip %% 1 != 0){stop("rows_skip must be an integer")}
  if(rows_skip < 0){stop("rows_skip must be an integer >= 0")}
  if(date_col %%1 != 0){stop("date_col must be an integer")}
  if(date_col < 1){stop("date_col must be an integer >= 1")}
  if(time_col%%1 != 0){stop("time_col must be an integer")}
  if(time_col < 1){stop("time_col must be an integer >= 1")}
  if(op_temp_col %%1 != 0){stop("op_temp_col must be an integer")}
  if(op_temp_col < 1){stop("op_temp_col must be an integer >= 1")}
  if(!file.exists(path)){stop("path does not exist")}
  if("otm_id" %in% colnames(metadata) == F){stop("`otm_id` column missing in metadata")}
  if("latitude" %in% colnames(metadata) == F){stop("`latitude` column missing in metadata")}
  if("longitude" %in% colnames(metadata) == F){stop("`longitude` column missing in metadata")}
  if(any(is.na(metadata$latitude))){stop("`latitude` column has missing values")}
  if(any(is.na(metadata$longitude))){stop("`longitude` column has missing values")}
  if(any(is.na(metadata$otm_id))){stop("`otm_id` column has missing values")}

  # re-project coordinates of metadata file into UTM
  latlon <- data.frame(lon = metadata$longitude, lat = metadata$latitude)
  # one zone for all OTMs (from their mean longitude) so coordinates are comparable
  utm_zone <- floor((mean(latlon$lon) + 180) / 6) + 1
  hemisphere <- if(mean(latlon$lat) < 0) " +south" else ""
  new_crs <- paste0("+proj=utm +zone=", utm_zone, hemisphere, " +datum=WGS84 +units=m")
  xy <- terra::vect(latlon, geom=c("lon","lat"), crs="+proj=longlat")
  xy <- terra::project(xy, new_crs)
  xy <- terra::geom(xy)
  metadata$x <- xy[,3]
  metadata$y <- xy[,4]

  # define files list: a single file or all .csv files in a folder
  if(dir.exists(path)){
    otm_file_list <- list.files(path, pattern = "\\.csv$", full.names = TRUE,
                                ignore.case = TRUE)
  }else{
    otm_file_list <- path
  }
  if(length(otm_file_list) == 0){stop("there are no .csv files in path")}
  otm_ids <- tools::file_path_sans_ext(basename(otm_file_list))
  no_metadata <- otm_ids[!otm_ids %in% metadata$otm_id]
  if(length(no_metadata) > 0){
    warning("no metadata found for OTM(s), they will be dropped: ",
            paste(no_metadata, collapse = ", "))}

  # set up progress bar
  if(verbose){message("Reading and processing OTMs data...")}
  pb <- progress_bar(length(otm_file_list), verbose)

  # read all files
  otm_data <- lapply(seq_along(otm_file_list), function(i){

    # read OTM file
    file_name <- basename(otm_file_list[i])
    otm_file <- utils::read.csv(otm_file_list[i], skip = rows_skip)

    # errors if format of specific file is incorrect
    if(date_col > ncol(otm_file)){
      stop(paste(file_name, "has less columns than `date_col`"))}
    if(time_col > ncol(otm_file)){
      stop(paste(file_name, "has less columns than `time_col`"))}
    if(op_temp_col > ncol(otm_file)){
      stop(paste(file_name, "has less columns than `op_temp_col`"))}

    # parse dates and times, trying month-first, day-first and year-first dates
    # and keeping the first that reads every row
    date_orders <- c("mdy", "dmy", "ymd")
    if(date_col == time_col){
      for(date_order in date_orders){
        moment <- suppressWarnings(lubridate::parse_date_time(
          otm_file[, date_col], orders = paste(date_order, c("IMSp", "IMp", "HMS", "HM"))))
        if(!anyNA(moment)){break}
      }
      if(anyNA(moment)){
        stop(paste("incorrect `date` column format for", file_name,
                   "it should be MM/DD/YYYY HH:MM:SS, DD/MM/YYYY HH:MM:SS or",
                   "YYYY/MM/DD HH:MM:SS (seconds optional)"))}
      date <- moment
    }else{
      for(date_order in date_orders){
        date <- suppressWarnings(lubridate::parse_date_time(otm_file[, date_col],
                                                            orders = date_order))
        if(!anyNA(date)){break}
      }
      if(anyNA(date)){
        stop(paste("incorrect `date` column format for", file_name,
                   "it should be MM/DD/YYYY, DD/MM/YYYY or YYYY/MM/DD"))}
      moment <- suppressWarnings(lubridate::parse_date_time(
        otm_file[, time_col], orders = c("IMSp", "IMp", "HMS", "HM")))
      if(anyNA(moment)){
        stop(paste("incorrect `time` column for", file_name,
                   "it should be HH:MM:SS or HH:MM"))}
    }

    # operative temperatures must be numbers
    op_temp <- suppressWarnings(as.numeric(otm_file[, op_temp_col]))
    not_numeric <- is.na(op_temp) & !is.na(otm_file[, op_temp_col]) &
      trimws(as.character(otm_file[, op_temp_col])) != ""
    if(any(not_numeric)){
      stop(paste0("non-numeric temperature(s) in ", file_name, " (e.g., '",
                  otm_file[which(not_numeric)[1], op_temp_col], "'), check `op_temp_col`",
                  " and that decimals use a point"))}

    tick(pb, i)
    data.frame(otm_id = otm_ids[i],
               year = lubridate::year(date),
               doy = lubridate::yday(date),
               mod = lubridate::hour(moment) * 60 + lubridate::minute(moment),
               op_temp = op_temp)
  })
  close_bar(pb)
  if(verbose){message("OTM data reading and processing complete!")}
  otm_data <- do.call(rbind, otm_data)

  # merge with metadata and return
  otm_data <- merge(otm_data, metadata, by = "otm_id")
  return(otm_data)
}





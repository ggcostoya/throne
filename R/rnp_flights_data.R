# Read and process flights data

#' Reads and processes data from multiple flights in \code{.tif} format and adds metadata
#'
#' Each flight orthomosaic is resampled onto one grid of square tiles that is
#' shared by all flights, so that the same tile has exactly the same \code{x}
#' and \code{y} coordinates in every flight. Tile centres fall on whole
#' multiples of the tile side length. The temperature of a tile is the
#' area-weighted mean of the native pixels that overlap it. Pixels with a value
#' of exactly 0 are treated as missing data (the value photogrammetry software
#' such as Pix4D writes outside the mapped area) and are excluded from the mean.
#'
#' @param path A character string indicating the directory where all \code{.tif}
#'    files for flights are stored. The name of each flight \code{.tif} file
#'    (without extension) must match one \code{flight_id} in \code{metadata}.
#'    Other files in the directory (e.g., \code{.aux.xml} or \code{.tfw}) are ignored.
#' @param metadata A metadata \code{tibble} for the flights with information on
#'    the \code{flight_id} (character), \code{date} (MM/DD/YYYY, DD/MM/YYYY or
#'    YYYY/MM/DD), \code{time_start} (HH:MM, 24-hour) and \code{time_end}
#'    (HH:MM, 24-hour) of each flight.
#' @param resolution A numeric >= 0.5 indicating the area of each tile of the
#'    final processed output in squared meters. Tiles are square, and their side
#'    length is \code{sqrt(resolution)} rounded to one decimal (e.g., a
#'    \code{resolution} of 1.44 gives 1.2 m tiles). The side length used is
#'    reported in a message.
#' @param verbose If \code{TRUE} (default), progress messages and a progress
#'    bar are shown.
#'
#' @return A \code{data.frame} where each row represents a unique tile (a unique
#'    combination of \code{x} and \code{y} UTM coordinates), with an associated
#'    surface temperature measurement (\code{surf_temp}) for a unique flight.
#'    It also provides columns with the \code{year}, day of the year \code{doy},
#'    and the minute of the day when the flight started (\code{mod_start}) and
#'    ended (\code{mod_end}).
#'
#' @export

rnp_flights_data <- function(path, metadata, resolution, verbose = TRUE){

  # run checks
  if(!is.character(path) || length(path) != 1){stop("path must be a character string")}
  if(!dir.exists(path)){stop("path must be an existing directory")}
  if(!is.data.frame(metadata)){stop("metadata must be a data frame")}
  if(!is.numeric(resolution) || length(resolution) != 1){
    stop("resolution must be a numeric value")}
  if(resolution < 0.5){stop("resolution must be >= 0.5")}
  metadata <- prepare_flight_metadata(as.data.frame(metadata))

  # list flight files
  flight_files <- list.files(path, pattern = "\\.tiff?$", full.names = TRUE,
                             ignore.case = TRUE)
  if(length(flight_files) == 0){stop("there are no .tif files in path")}
  flight_ids <- tools::file_path_sans_ext(basename(flight_files))
  no_metadata <- flight_ids[!flight_ids %in% metadata$flight_id]
  if(length(no_metadata) > 0){
    stop("no metadata found for flight(s): ", paste(no_metadata, collapse = ", "))}

  # transform resolution from m^2 to the side length of a tile in m
  tile_size <- round(sqrt(resolution), digits = 1)
  if(verbose){message("Using square tiles of ", tile_size, " m side length")}

  # functions to snap the extent of a flight outwards onto the shared grid
  half <- tile_size / 2
  snap_down <- function(v) floor((v + half) / tile_size) * tile_size - half
  snap_up <- function(v) ceiling((v - half) / tile_size) * tile_size + half

  # set up progress bar
  if(verbose){message("Reading and processing flights data...")}
  pb <- progress_bar(length(flight_files), verbose)

  # read, resample and add metadata to all flights in `path`
  flights <- lapply(seq_along(flight_files), function(i){

    # first layer holds temperature, zeros are no data
    flight_raster <- terra::rast(flight_files[i])[[1]]
    flight_raster <- terra::classify(flight_raster, cbind(0, NA))

    # resample onto the shared grid
    e <- terra::ext(flight_raster)
    template <- terra::rast(
      xmin = snap_down(e$xmin), xmax = snap_up(e$xmax),
      ymin = snap_down(e$ymin), ymax = snap_up(e$ymax),
      resolution = tile_size, crs = terra::crs(flight_raster))
    tiles <- terra::as.data.frame(
      terra::resample(flight_raster, template, method = "average"),
      xy = TRUE, na.rm = TRUE)

    # rounding makes coordinates identical across flights, which is needed
    # because tiles are paired across flights by their exact coordinates
    flight_metadata <- metadata[metadata$flight_id == flight_ids[i], ]
    flight <- data.frame(
      x = round(tiles[[1]], 6),
      y = round(tiles[[2]], 6),
      surf_temp = tiles[[3]],
      year = flight_metadata$year,
      doy = flight_metadata$doy,
      mod_start = flight_metadata$mod_start,
      mod_end = flight_metadata$mod_end)

    tick(pb, i)
    flight
  })
  close_bar(pb)
  if(verbose){message("Flight data reading and processing complete!")}

  flights_data <- do.call(rbind, flights)
  rownames(flights_data) <- NULL
  return(flights_data)
}

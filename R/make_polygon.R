#' Create a Geographical Polygon with Specified Size and Shape
#'
#' @param lat A numeric latitude value of the center of the polygon.
#' @param lon A numeric longitude value of the center of the polygon.
#' @param size Total width of the shape, in kilometers: diameter of the circle,
#'   side of the square or distance between opposite vertices of the hexagon.
#' @param shape A character string specifying the shape of the polygon, either "circle", "square", or "hexagon".
#'
#' @return The created polygon
#' @details The vertices are placed on the WGS84 ellipsoid by
#'   [circle_coords()], [square_coords()] and [hexagon_coords()], so the
#'   polygon has the same size and proportions on the ground at any latitude.
#'   It is returned and written in WGS84 (EPSG:4326).
#'
#'   The polygon is also written as `polygon.shp` in the temporary folder of the
#'   R session, where [load_rasters()] and [load_lulc()] find it when no study
#'   area is given. A new call replaces it, sessions running at the same time do
#'   not share it, and it is removed when the session ends. To reuse a study
#'   area later or in parallel workers, save it with
#'   `sf::st_write(area$polygon, "area.gpkg")` and pass its path, or pass
#'   `area$polygon` itself.
#' @importFrom sf st_crs st_write st_set_crs
#' @export
#'
#' @examples
#' \dontrun{
#' make_polygon(lat = 40.7128, lon = -74.0060, size = 10, shape = "circle")
#' }
make_polygon <- function(lat = NULL, lon = NULL, size = NULL, shape = c("circle", "square", "hexagon") ){
  # Check if latitude and longitude are provided
  if (is.null(lat) | is.null(lon)){
    stop("Please provide latitude and longitude.")
  }

  # Check if buffer size is provided
  if(length(size)==0){
    stop("Please provide buffer size, in km.")
  }

  # Check if the specified buffer shape is valid
  if(shape %in% c("circle", "square", "hexagon") != 1 ){
    stop("Invalid buffer shape. Please enter 'circle', 'square', or 'hexagon'.")
  }

  # Create polygons based on the specified size (total width, in km) and geometry options
  poly_sf <- switch(shape,
                        "circle" = circle_coords(lat, lon, size),
                        "square" = square_coords(lat, lon, size),
                        "hexagon" = hexagon_coords(lat, lon, size),
                        stop("Invalid geometry. Please enter 'circle', 'square', or 'hexagon'.")
  )

  # the EPSG code 4326 corresponds to the WGS84 CRS, which is commonly used for representing latitude
  # and longitude coordinates on a spherical globe
  # Set the coordinate reference system (CRS)
  sf_object <- sf::st_set_crs(poly_sf, 4326)

  # Working copy for load_rasters() and load_lulc(), replaced at each call. The
  # process id separates forked processes, which share tempdir().
  folder <- file.path(tempdir(), paste0("biomastats-", Sys.getpid()))
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  session_path <- file.path(folder, "polygon.shp")
  sf::st_write(sf_object, session_path, delete_layer = TRUE, quiet = TRUE)
  .session_area$path <- session_path

  message("Polygon stored for this R session in ", session_path)

  # Return the created buffer
  return(list("polygon" = sf_object))
}

# Path of the last polygon drawn in this R session. A forked process starts with
# the polygon of its parent and keeps its own after calling make_polygon().
.session_area <- new.env(parent = emptyenv())

# Study area used when none is given: the last make_polygon() of the session.
.session_area_file <- function() {
  path <- .session_area$path
  if (is.null(path) || !file.exists(path)) {
    stop("Nenhuma area de estudo: informe shape_path (arquivo ou objeto sf) ou crie a area ",
         "com make_polygon() nesta sessao do R.", call. = FALSE)
  }
  path
}

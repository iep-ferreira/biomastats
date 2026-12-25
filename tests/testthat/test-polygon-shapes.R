# make_polygon() passes size to these shape builders unchanged, so they are
# tested directly.
ground_area_km2 <- function(shape) {
  as.numeric(sf::st_area(sf::st_set_crs(shape, 4326))) / 1e6
}

extent_km <- function(shape, lat, lon) {
  box <- sf::st_bbox(shape)
  c(geosphere::distGeo(c(lon, box[["ymin"]]), c(lon, box[["ymax"]])),
    geosphere::distGeo(c(box[["xmin"]], lat), c(box[["xmax"]], lat))) / 1000
}

test_that("size is the total width of the shape on the ground at any latitude", {
  # Regression: size went through a cos(lat) factor and became the same radius
  # in degrees of latitude and longitude. A 2 km circle in Liechtenstein came
  # out ~2.7 km north-south by ~1.8 km east-west.
  for (point in list(c(lat = -23.605, lon = -48.529), c(lat = 47.16, lon = 9.555))) {
    lat <- point[["lat"]]
    lon <- point[["lon"]]
    circle <- circle_coords(lat, lon, 2)
    square <- square_coords(lat, lon, 2)
    hexagon <- hexagon_coords(lat, lon, 2.5)
    expect_equal(extent_km(circle, lat, lon), c(2, 2), tolerance = 0.01)
    expect_equal(extent_km(square, lat, lon), c(2, 2), tolerance = 0.01)
    expect_equal(extent_km(hexagon, lat, lon), c(2.5 * sqrt(3) / 2, 2.5), tolerance = 0.01)
    expect_equal(ground_area_km2(circle), pi, tolerance = 0.01)
    expect_equal(ground_area_km2(square), 4, tolerance = 0.01)
    expect_equal(ground_area_km2(hexagon), 3 * sqrt(3) / 8 * 2.5^2, tolerance = 0.01)
  }
})

test_that("shapes are centred on the point, with vertices at a geodesic distance", {
  lat <- 47.16
  lon <- 9.555
  for (builder in list(circle_coords, square_coords, hexagon_coords)) {
    shape <- builder(lat, lon, 2)
    expect_equal(as.numeric(sf::st_coordinates(sf::st_centroid(shape))), c(lon, lat),
      tolerance = 1e-6)
  }
  radius <- function(shape) {
    vertices <- sf::st_coordinates(shape)[, c("X", "Y")]
    geosphere::distGeo(c(lon, lat), vertices[-nrow(vertices), ])
  }
  expect_equal(radius(circle_coords(lat, lon, 2)), rep(1000, 100), tolerance = 1e-6)
  expect_equal(radius(square_coords(lat, lon, 2)), rep(1000 * sqrt(2), 4), tolerance = 1e-6)
  expect_equal(radius(hexagon_coords(lat, lon, 2.5)), rep(1250, 6), tolerance = 1e-6)
})

# Runs `code` as in a new session (no polygon drawn yet) and restores the state.
with_new_session_area <- function(code) {
  state <- biomastats:::.session_area
  old <- state$path
  state$path <- NULL
  on.exit(state$path <- old)
  force(code)
}

# Vertices in a fixed order: the shapefile format reverses the ring.
vertices <- function(shape) {
  xy <- sf::st_coordinates(shape)[, c("X", "Y")]
  unname(xy[order(xy[, 1], xy[, 2]), ])
}

test_that("make_polygon writes to the session folder, not to the package", {
  package_files <- list.files(system.file("shp", package = "biomastats"), full.names = TRUE)
  before <- tools::md5sum(package_files)
  with_new_session_area({
    area <- suppressMessages(make_polygon(-23.605, -48.529, 4.4, "hexagon"))
    path <- biomastats:::.session_area_file()
    expect_true(startsWith(normalizePath(path, "/"), normalizePath(tempdir(), "/")))
    expect_equal(vertices(sf::st_read(path, quiet = TRUE)), vertices(area$polygon))
    # A new call replaces the previous polygon.
    other <- suppressMessages(make_polygon(-22, -47.9, 3, "circle"))
    expect_equal(vertices(sf::st_read(biomastats:::.session_area_file(), quiet = TRUE)),
                 vertices(other$polygon))
  })
  expect_identical(tools::md5sum(package_files), before)
})

test_that("load_rasters finds the session polygon and gives the same maps as path and object", {
  with_new_session_area({
    area <- suppressMessages(make_polygon(-23.605, -48.529, 1, "square"))
    folder <- withr::local_tempdir()
    # Synthetic national map around the area, read with method = "library".
    r <- terra::rast(terra::ext(-48.6, -48.4, -23.7, -23.5), resolution = 0.001, crs = "EPSG:4326")
    terra::values(r) <- rep_len(c(3, 15, 21, 33), terra::ncell(r))
    terra::writeRaster(r, file.path(folder, "brasil_coverage_2024.tif"), datatype = "INT1U")
    saved <- file.path(folder, "area.gpkg")
    sf::st_write(area$polygon, saved, quiet = TRUE)
    cells <- function(...) raster::getValues(load_rasters(..., start = 2024, end = 2024,
      method = "library", import_folder_path = folder)$raster[[1]])
    automatic <- cells()
    expect_gt(sum(!is.na(automatic)), 50)
    expect_identical(cells(saved), automatic)
    expect_identical(cells(area$polygon), automatic)
    # The saved file keeps the analysis after the session polygon changes.
    suppressMessages(make_polygon(-23.55, -48.45, 1, "circle"))
    expect_identical(cells(saved), automatic)
    expect_false(identical(cells(), automatic))
  })
})

test_that("without a study area or a session polygon the loaders stop", {
  with_new_session_area({
    expect_error(load_rasters(start = 2024, end = 2024, method = "library",
                              import_folder_path = tempdir()), "make_polygon")
    expect_error(load_lulc(), "make_polygon")
  })
})

test_that("forked processes start with the parent polygon and keep their own", {
  skip_on_os("windows") # no fork; separate R processes have their own tempdir()
  with_new_session_area({
    parent <- suppressMessages(make_polygon(-23.605, -48.529, 2, "square"))
    read_area <- function() {
      vertices(sf::st_read(biomastats:::.session_area_file(), quiet = TRUE))
    }
    same <- parallel::mclapply(1:2, function(i) {
      inherited <- isTRUE(all.equal(read_area(), vertices(parent$polygon)))
      own <- vapply(1:10, function(k) {
        area <- suppressMessages(make_polygon(-20 - i, -47, 2, "circle"))
        isTRUE(all.equal(read_area(), vertices(area$polygon)))
      }, logical(1))
      c(inherited, own)
    }, mc.cores = 2)
    expect_true(all(unlist(same)))
    expect_equal(read_area(), vertices(parent$polygon))
  })
})

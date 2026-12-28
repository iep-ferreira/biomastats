example_maps <- function() {
  path <- system.file("examples", "mapa_exemplo.Rdata", package = "biomastats")
  stopifnot(nzchar(path), file.exists(path))

  env <- new.env(parent = emptyenv())
  load(path, envir = env)
  mapas <- env[["mapas"]]

  # The bundled example (Lagoa do Sino, MapBiomas Collection 10, 1985-2024)
  # was produced by load_rasters() and already carries its collection; the
  # fallback only protects older saved objects.
  if (is.null(mapas[["collection"]])) {
    mapas[["collection"]] <- 10
  }

  mapas
}

series_fixture <- function(y, codes = 3, years = 1985:(1984 + length(y))) {
  d <- data.frame(land_class = codes, year = years, area = y)
  attr(d, "metadata") <- list(collection = 10, area_unit = "km2", years = years)
  attr(d, "class_dictionary") <- .biomastats_dictionary(10, unique(codes))
  d
}

# Several classes in one input: series_fixture_set("3" = y1, "15" = y2).
series_fixture_set <- function(...) {
  y <- list(...); codes <- as.numeric(names(y))
  parts <- Map(series_fixture, y, codes)
  d <- do.call(rbind, unname(parts))
  attr(d, "metadata") <- attr(parts[[1]], "metadata")
  attr(d, "class_dictionary") <- .biomastats_dictionary(10, codes)
  d
}

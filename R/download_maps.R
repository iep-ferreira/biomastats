# Prefix of the tile files: "coverage" for the "cover" data type.
.map_file_prefix <- function(type) {
  if (identical(as.character(type), "cover")) "coverage" else as.character(type)
}

.find_local_map_file <- function(
    export_folder_path,
    fragment,
    year,
    type = "cover",
    collection = "10") {

  file_prefix <- .map_file_prefix(type)
  candidates <- file.path(
    export_folder_path,
    paste0(
      file_prefix, "-collection-", collection,
      "-frag-", fragment, "-year-", year, c(".tif", ".tiff")
    )
  )
  sizes <- file.info(candidates)$size
  valid <- candidates[file.exists(candidates) & !is.na(sizes) & sizes > 0]

  if (length(valid) > 0L) valid[[1L]] else NA_character_
}

# MD5 recorded in the manifest for one copy of a tile, or NA when absent.
.record_md5 <- function(record) {
  value <- record$md5_checksum
  if (length(value) != 1L || is.na(value)) return(NA_character_)
  value <- tolower(trimws(as.character(value)))
  if (grepl("^[0-9a-f]{32}$", value)) value else NA_character_
}

# TRUE or FALSE; NA when the manifest has no checksum to compare with.
.md5_matches <- function(path, expected) {
  if (is.na(expected)) return(NA)
  identical(unname(tools::md5sum(path)), expected)
}

.has_content <- function(path) {
  size <- file.info(path)$size
  !is.na(size) && size > 0
}

# Obtain one copy of a tile. The download goes to a temporary file, which only
# enters the library if it is not empty and its MD5 matches the manifest.
# Returns the path and whether it was verified, or the reason of the failure.
.fetch_tile_copy <- function(record, export_folder_path) {
  if (!identical(basename(record$file_name), record$file_name)) {
    stop("The manifest returned an unsafe file name.", call. = FALSE)
  }
  local_path <- file.path(export_folder_path, record$file_name)
  expected <- .record_md5(record)
  if (.has_content(local_path) && !isFALSE(.md5_matches(local_path, expected))) {
    return(list(path = local_path, unverified = FALSE))
  }

  temporary <- tempfile("tile-", tmpdir = export_folder_path, fileext = ".part")
  on.exit(unlink(temporary, force = TRUE), add = TRUE)
  message("Downloading map fragment to: ", local_path)
  failure <- tryCatch({
    download_public_gdrive_file(
      file_link = record$shareable_link,
      local_path = temporary
    )
    NULL
  }, error = conditionMessage)
  if (is.null(failure) && !.has_content(temporary)) failure <- "empty file"
  if (is.null(failure) && isFALSE(.md5_matches(temporary, expected))) {
    failure <- "the MD5 checksum does not match the manifest"
  }
  if (!is.null(failure)) {
    message("Copy discarded: ", failure, ".")
    return(list(path = NA_character_, failure = failure))
  }
  if (!file.rename(temporary, local_path)) {
    stop("Could not save the map fragment to: ", local_path, call. = FALSE)
  }
  list(path = local_path, unverified = is.na(expected))
}

#' Download one map fragment for one or more years
#'
#' Reuses valid local files before reading the cached tile manifest. For each
#' missing year, the available copies are tried in random order until one passes
#' the integrity check.
#'
#' @details
#' **Integrity.** The manifest records the MD5 checksum of each tile. The
#' downloaded file is compared with it before entering `export_folder_path`; a
#' copy that differs is discarded and the next one is tried (a single copy is
#' downloaded twice before giving up). If no copy passes, the function stops and
#' nothing is saved for that year. Copies without a recorded checksum are used
#' last and reported in a warning. Files already in the folder are reused without
#' a new check, so that the library also works offline; use [verify_maps()] to
#' check them.
#'
#' @param fragment Fragment identifier.
#' @param type Data type used by the manifest cache.
#' @param collection Collection requested from the API and used to identify
#'   local files and the manifest cache.
#' @param year One or more years to select from the manifest.
#' @param export_folder_path Directory where the raster file will be stored.
#' @return Invisibly returns the local file paths in the same order as `year`.
#' @seealso [verify_maps()] to check files already downloaded.
#' @export
#'
#' @examples
#' \dontrun{
#' download_maps(
#'   fragment = 1, type = "cover", collection = "10", year = 1985,
#'   export_folder_path = "maps"
#' )
#' }
download_maps <- function(
    fragment,
    type = "cover",
    collection = "10",
    year,
    export_folder_path) {

  if (missing(year) || length(year) == 0L || anyNA(year)) {
    stop("'year' must contain one or more non-missing values.", call. = FALSE)
  }
  if (missing(export_folder_path) || length(export_folder_path) != 1L ||
      is.na(export_folder_path) || !nzchar(export_folder_path)) {
    stop("'export_folder_path' must be provided.", call. = FALSE)
  }
  if (!dir.exists(export_folder_path)) {
    dir.create(export_folder_path, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(export_folder_path)) {
    stop("Could not create the export directory.", call. = FALSE)
  }

  years <- as.character(year)
  local_paths <- vapply(
    years,
    function(current_year) {
      .find_local_map_file(
        export_folder_path = export_folder_path,
        fragment = fragment,
        year = current_year,
        type = type,
        collection = collection
      )
    },
    character(1L)
  )
  missing_files <- is.na(local_paths)
  if (!any(missing_files)) {
    return(invisible(unname(local_paths)))
  }

  manifest_json <- fetch_tile_manifest(
    type = type,
    collection = collection,
    fragment = fragment,
    use_cache = TRUE
  )
  response <- jsonlite::fromJSON(manifest_json, simplifyVector = FALSE)
  manifest <- response$result
  unverified <- character()
  for (index in which(missing_files)) {
    current_year <- years[[index]]
    year_records <- manifest$years[[current_year]]

    if (is.null(year_records) || length(year_records) == 0L) {
      stop(
        "No download is available for fragment ", fragment,
        " in year ", current_year, ".",
        call. = FALSE
      )
    }

    valid_record <- vapply(
      year_records,
      function(record) {
        is.list(record) &&
          length(record$shareable_link) == 1L &&
          !is.na(record$shareable_link) &&
          nzchar(record$shareable_link) &&
          length(record$file_name) == 1L &&
          !is.na(record$file_name) &&
          nzchar(record$file_name)
      },
      logical(1L)
    )
    year_records <- year_records[valid_record]

    if (length(year_records) == 0L) {
      stop(
        "The manifest has no valid link and file name for fragment ",
        fragment, " in year ", current_year, ".",
        call. = FALSE
      )
    }

    # Random order spreads the load; copies with a checksum come first.
    copies <- year_records[sample.int(length(year_records))]
    copies <- copies[order(is.na(vapply(copies, .record_md5, character(1L))))]
    for (copy in rep(copies, length.out = max(2L, length(copies)))) {
      result <- .fetch_tile_copy(copy, export_folder_path)
      if (!is.na(result$path)) break
    }
    if (is.na(result$path)) {
      stop(
        "No valid copy of fragment ", fragment, " in year ", current_year,
        " could be obtained (last failure: ", result$failure, "). ",
        "Nothing was saved for this year.",
        call. = FALSE
      )
    }
    if (result$unverified) unverified <- c(unverified, basename(result$path))
    local_paths[[index]] <- result$path
  }

  if (length(unverified) > 0L) {
    warning(
      "Integrity not verified, since the manifest has no MD5 checksum for: ",
      paste(unverified, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(unname(local_paths))
}

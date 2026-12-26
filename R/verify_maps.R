#' Verify the integrity of downloaded map fragments
#'
#' Compares the MD5 checksum of each tile in a local folder with the one
#' recorded in the manifest of the Biomastats API. [download_maps()] already
#' makes this comparison at each download; use this function for tiles obtained
#' with earlier versions, copied from another computer or stored for a long time.
#'
#' @param export_folder_path Directory where the tiles are stored.
#' @param fragment,year Optional fragments and years to check. By default, all
#'   the tiles of the collection found in the folder.
#' @param type,collection Data type and collection, as in [download_maps()].
#' @return A data frame with one row per file: `file`, `fragment`, `year`,
#'   `md5` (of the local file), `md5_manifest` and `status`: `"ok"`,
#'   `"mismatch"` (the file is not the one published) or `"no_checksum"` (the
#'   manifest has no checksum for it). No file is changed or removed. To replace
#'   a file with `"mismatch"`, delete it and download it again.
#' @seealso [download_maps()]
#' @export
#'
#' @examples
#' \dontrun{
#' check <- verify_maps("maps")
#' subset(check, status != "ok")
#' }
verify_maps <- function(
    export_folder_path,
    fragment = NULL,
    year = NULL,
    type = "cover",
    collection = "10") {

  if (missing(export_folder_path) || length(export_folder_path) != 1L ||
      is.na(export_folder_path) || !dir.exists(export_folder_path)) {
    stop("'export_folder_path' must be an existing directory.", call. = FALSE)
  }

  prefix <- paste0(.map_file_prefix(type), "-collection-", collection, "-frag-")
  pattern <- "^([A-Za-z0-9._-]+)-year-([0-9]{4})[.]tiff?$"
  files <- list.files(export_folder_path)
  files <- files[startsWith(files, prefix)]
  suffix <- substring(files, nchar(prefix) + 1L)
  tiles <- data.frame(
    file = files,
    fragment = sub(pattern, "\\1", suffix),
    year = sub(pattern, "\\2", suffix),
    stringsAsFactors = FALSE
  )[grepl(pattern, suffix), ]
  if (!is.null(fragment)) tiles <- tiles[tiles$fragment %in% as.character(fragment), ]
  if (!is.null(year)) tiles <- tiles[tiles$year %in% as.character(year), ]
  if (nrow(tiles) == 0L) {
    stop("No map fragment of this collection was found in the folder.", call. = FALSE)
  }

  tiles$md5 <- unname(tools::md5sum(file.path(export_folder_path, tiles$file)))
  tiles$md5_manifest <- NA_character_
  tiles$status <- "no_checksum"
  for (id in unique(tiles$fragment)) {
    manifest <- jsonlite::fromJSON(
      fetch_tile_manifest(type = type, collection = collection, fragment = id),
      simplifyVector = FALSE
    )$result
    for (row in which(tiles$fragment == id)) {
      expected <- vapply(manifest$years[[tiles$year[[row]]]], .record_md5, character(1L))
      expected <- unique(expected[!is.na(expected)])
      if (length(expected) == 0L) next
      ok <- tiles$md5[[row]] %in% expected
      tiles$md5_manifest[[row]] <- if (ok) tiles$md5[[row]] else expected[[1L]]
      tiles$status[[row]] <- if (ok) "ok" else "mismatch"
    }
  }

  tiles$year <- as.integer(tiles$year)
  tiles <- tiles[order(tiles$fragment, tiles$year), ]
  rownames(tiles) <- NULL
  tiles
}

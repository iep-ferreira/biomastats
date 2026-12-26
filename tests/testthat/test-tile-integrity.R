# Integrity of the tiles: MD5 of the manifest against the downloaded file. The
# network is simulated: each link returns the content defined in the test.

md5_of <- function(text) {
  path <- tempfile()
  on.exit(unlink(path))
  writeBin(charToRaw(text), path)
  unname(tools::md5sum(path))
}

tile_name <- function(year = 1985) {
  paste0("coverage-collection-7-frag-930001-year-", year, ".tif")
}

# records: list of c(link = , md5 = ) for each year; md5 = NA omits the field
manifest_of <- function(years) {
  records <- lapply(years, function(copies) {
    lapply(copies, function(copy) {
      record <- list(shareable_link = copy[["link"]], file_name = copy[["file"]])
      if (!is.na(copy[["md5"]])) record$md5_checksum <- copy[["md5"]]
      record
    })
  })
  as.character(jsonlite::toJSON(
    list(error = "", result = list(collection = 7, fragment = 930001, years = records)),
    auto_unbox = TRUE
  ))
}

copy_of <- function(link, md5, file = tile_name()) c(link = link, md5 = md5, file = file)

new_folder <- function() {
  path <- tempfile("biomastats-integrity-")
  dir.create(path)
  path
}

run_download <- function(manifest, contents, folder, year = 1985) {
  links <- character()
  local_mocked_bindings(
    fetch_tile_manifest = function(...) manifest,
    download_public_gdrive_file = function(file_link, local_path) {
      links <<- c(links, file_link)
      content <- contents[[file_link]]
      if (is.function(content)) content <- content(sum(links == file_link))
      writeBin(charToRaw(content), local_path)
    },
    .package = "biomastats"
  )
  path <- suppressMessages(download_maps(
    fragment = 930001, collection = "7", year = year, export_folder_path = folder
  ))
  list(path = path, links = links)
}

test_that("a copy with the wrong MD5 is discarded and the next one is used", {
  good <- md5_of("tile")
  manifest <- manifest_of(list("1985" = list(copy_of("bad", good), copy_of("good", good))))
  tried_bad <- FALSE
  for (seed in 1:8) {
    folder <- new_folder()
    result <- withr::with_seed(seed, run_download(
      manifest, list(bad = "corrupted", good = "tile"), folder
    ))
    tried_bad <- tried_bad || "bad" %in% result$links
    expect_identical(unname(tools::md5sum(result$path)), good)
    expect_identical(list.files(folder), tile_name())
  }
  expect_true(tried_bad)
})

test_that("nothing is saved when no copy passes the check", {
  folder <- new_folder()
  manifest <- manifest_of(list("1985" = list(copy_of("bad", md5_of("tile")))))
  expect_error(
    run_download(manifest, list(bad = "<html>quota exceeded</html>"), folder),
    "No valid copy of fragment 930001 in year 1985.*MD5"
  )
  expect_length(list.files(folder), 0L)
})

test_that("a single copy is downloaded again after a corrupted transfer", {
  folder <- new_folder()
  manifest <- manifest_of(list("1985" = list(copy_of("only", md5_of("tile")))))
  result <- run_download(
    manifest, list(only = function(n) if (n == 1L) "til" else "tile"), folder
  )
  expect_identical(result$links, c("only", "only"))
  expect_identical(unname(tools::md5sum(result$path)), md5_of("tile"))
})

test_that("empty files and connection errors move on to the next copy", {
  good <- md5_of("tile")
  for (content in list(function(n) "", function(n) stop("timeout"))) {
    for (seed in 1:4) {
      folder <- new_folder()
      manifest <- manifest_of(list("1985" = list(copy_of("bad", good), copy_of("good", good))))
      result <- withr::with_seed(seed, run_download(
        manifest, list(bad = content, good = "tile"), folder
      ))
      expect_identical(unname(tools::md5sum(result$path)), good)
      expect_identical(list.files(folder), tile_name())
    }
  }
})

test_that("copies without a checksum are used last and reported", {
  folder <- new_folder()
  good <- md5_of("tile")
  manifest <- manifest_of(list("1985" = list(copy_of("none", NA), copy_of("good", toupper(good)))))
  expect_no_warning(result <- run_download(manifest, list(none = "x", good = "tile"), folder))
  expect_identical(result$links, "good")

  folder <- new_folder()
  manifest <- manifest_of(list("1985" = list(copy_of("none", NA))))
  expect_warning(
    result <- run_download(manifest, list(none = "x"), folder),
    "Integrity not verified.*year-1985"
  )
  expect_true(file.exists(result$path))
})

test_that("a file already stored under the manifest name is checked", {
  folder <- new_folder()
  writeBin(charToRaw("old"), file.path(folder, "a.tif"))
  manifest <- manifest_of(list("1985" = list(copy_of("good", md5_of("tile"), "a.tif"))))
  result <- run_download(manifest, list(good = "tile"), folder)
  expect_identical(result$links, "good")
  expect_identical(unname(tools::md5sum(result$path)), md5_of("tile"))

  again <- run_download(manifest, list(good = "tile"), folder)
  expect_length(again$links, 0L)
})

test_that("verify_maps reports the status of each stored tile", {
  folder <- new_folder()
  for (year in 1985:1987) writeBin(charToRaw(paste("tile", year)), file.path(folder, tile_name(year)))
  writeBin(charToRaw("tile"), file.path(folder, "other.tif"))
  manifest <- manifest_of(list(
    "1985" = list(copy_of("a", md5_of("tile 1985"))),
    "1986" = list(copy_of("b", md5_of("another"))),
    "1987" = list(copy_of("c", NA))
  ))
  local_mocked_bindings(fetch_tile_manifest = function(...) manifest, .package = "biomastats")

  check <- verify_maps(folder, collection = "7")
  expect_identical(check$file, tile_name(1985:1987))
  expect_identical(check$year, 1985:1987)
  expect_identical(check$status, c("ok", "mismatch", "no_checksum"))
  expect_identical(check$md5_manifest, c(md5_of("tile 1985"), md5_of("another"), NA))
  expect_length(list.files(folder), 4L)

  expect_identical(verify_maps(folder, year = 1986, collection = "7")$status, "mismatch")
  expect_error(verify_maps(folder, fragment = 1, collection = "7"), "No map fragment")
  expect_error(verify_maps(folder, collection = "10"), "No map fragment")
  expect_error(verify_maps(file.path(folder, "absent")), "existing directory")
})

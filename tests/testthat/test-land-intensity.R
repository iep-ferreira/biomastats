# Forest gains 18 of the 90 ha available in one year, 6 from pasture (60 ha)
# and 12 from agriculture (30 ha): the uniform reference is 18/90 = 20%, against
# observed intensities of 6/60 = 10% (avoided) and 12/30 = 40% (targeted).
forest_matrix <- function() {
  matrix(c(10, 6, 12, 0, 54, 0, 0, 0, 18), 3, dimnames = rep(list(c("3", "15", "18")), 2))
}
pick <- function(d, ...) {
  keep <- list(...)
  d[Reduce(`&`, Map(function(n, v) d[[n]] == v, names(keep), keep)), ]
}

test_that("the three levels follow the equations of Aldwaik and Pontius (2012)", {
  l <- .intensity_levels(list(forest_matrix()), c(2000, 2001))
  expect_equal(l$interval$intensity, 18)
  expect_true(is.na(l$interval$behaviour))
  gain <- pick(l$category, process = "gain"); loss <- pick(l$category, process = "loss")
  expect_equal(gain$intensity, 100 * c(18 / 28, 0, 0))
  expect_equal(loss$intensity, 100 * c(0, 6 / 60, 12 / 30))
  expect_equal(gain$behaviour, c("active", "dormant", "dormant"))
  expect_equal(loss$behaviour, c("dormant", "dormant", "active"))
  forest <- pick(l$transition, process = "gain", to = 3)
  expect_equal(forest$from, c(15, 18))
  expect_equal(forest$intensity, c(10, 40))
  expect_equal(forest$uniform, c(20, 20))
  expect_equal(forest$uniform_ha, c(12, 6))
  expect_equal(forest$deviation_ha, c(-6, 6))
  expect_equal(forest$behaviour, c("avoided", "targeted"))
  # Agriculture lost 12 ha to forest (28 ha at the end) and none to pasture (54).
  farming <- pick(l$transition, process = "loss", from = 18)
  expect_equal(farming$intensity, 100 * c(12 / 28, 0))
  expect_equal(farming$uniform, rep(100 * 12 / 82, 2))
  # Pasture gained nothing: there is no gain to distribute among the classes.
  expect_true(all(is.na(pick(l$transition, process = "gain", to = 15)$behaviour)))
})

test_that("intervals of different duration are compared per year", {
  m <- forest_matrix()
  l <- .intensity_levels(list(m, m), c(2000, 2001, 2011))
  expect_equal(l$interval$intensity, c(18, 1.8))
  expect_equal(l$interval$uniform, rep(100 * 36 / 100 / 11, 2))
  expect_equal(l$interval$behaviour, c("fast", "slow"))
  # Same matrix, same sides of the reference: every evaluated line is stationary.
  s <- .intensity_stationarity(l)
  expect_true(all(s$stationary[s$evaluated == 2]))
  expect_false(any(s$stationary[s$evaluated == 0]))
  expect_equal(pick(s[s$level == "transition", ], process = "gain", from = 18, to = 3)$pattern, "targeted")
  same <- .intensity_levels(list(m, m), c(2000, 2005, 2010))
  expect_equal(same$interval$behaviour, rep("uniform", 2))
})

test_that("the tolerated error is the smallest one that brings a line to the reference", {
  # 7.5 of the 30 ha of agriculture mapped in excess: (12 - 7.5) / (30 - 7.5) = 20%.
  m <- forest_matrix()
  l <- .intensity_levels(list(m, m), c(2000, 2001, 2011))
  forest <- pick(l$transition, process = "gain", to = 3, start_year = 2000)
  expect_equal(forest$tolerated_error_percent, 100 * c(7.5 / 67.5, 7.5 / 30))
  expect_equal(l$interval$tolerated_error_percent, abs(c(18, 1.8) - 360 / 110) * c(1, 10))
  for (d in l[c("category", "transition")]) {
    expect_identical(is.na(d$tolerated_error_percent), is.na(d$behaviour))
    d <- d[!is.na(d$behaviour), ]
    e <- d$tolerated_error_percent / 100
    expect_true(all(e >= 0 & e <= 1))
    # Commission leaves the mapped class; omission returns to it.
    error <- ifelse(d$ratio > 1, -e * d$base_ha, e / (1 - e) * d$base_ha)
    years <- d$end_year - d$start_year
    left <- d$base_ha + error > 1e-9
    expect_equal((100 * (d$area_ha + error) / (d$base_ha + error) / years)[left], d$uniform[left])
  }
  expect_true(all(is.na(.intensity_levels(list(m), c(2000, 2001))$interval$tolerated_error_percent)))
  # Full change: every line is on the reference and there is no error to compute.
  swap <- matrix(c(0, 5, 3, 0), 2, dimnames = rep(list(c("3", "15")), 2))
  e <- .intensity_levels(list(swap), c(2000, 2001))$category$tolerated_error_percent
  expect_equal(e, rep(0, 4))
})

test_that("the tolerated error reproduces the published case of Aldwaik and Pontius (2013)", {
  # Plum Island Ecosystems, 1991-1999: pixel counts from Table 1 of Aldwaik and
  # Pontius (2012), in the four categories of the 2013 article.
  land <- c("Built", "Agriculture", "Range", "Forest", "Water", "Wetland", "Barren")
  m <- matrix(c(504079, 28, 499, 8550, 2, 150, 44,
                5609, 51661, 558, 291, 0, 0, 18,
                4062, 149, 20012, 213, 0, 12, 0,
                27146, 165, 463, 492813, 16, 510, 465,
                0, 0, 0, 9, 24744, 148, 216,
                208, 0, 31, 1556, 53, 105546, 25,
                2221, 0, 0, 49, 335, 33, 7452), 7, byrow = TRUE, dimnames = list(land, land))
  four <- c(Built = 1, Agriculture = 4, Range = 4, Forest = 2, Water = 3, Wetland = 3, Barren = 4)
  m <- t(rowsum(t(rowsum(m, four)), four))
  l <- .intensity_levels(list(m), c(1991, 1999))
  pixels_per_year <- function(d) {
    e <- d$tolerated_error_percent / 100
    round(d$base_ha * ifelse(d$ratio > 1, e, e / (1 - e)) / 8)
  }
  built <- 1; woods <- 2
  published <- function(level, ...) pixels_per_year(pick(l[[level]], ...))
  expect_equal(published("category", process = "gain", code = built), 2144)
  expect_equal(published("category", process = "gain", code = woods), 1366)
  expect_equal(published("category", process = "loss", code = woods), 896)
  expect_equal(published("category", process = "loss", code = built), 1602)
  expect_equal(published("transition", process = "gain", from = woods, to = built), 35)
  expect_equal(published("transition", process = "loss", from = woods, to = built), 843)
})

test_that("a landscape without change or with a single class has no reference", {
  still <- diag(c(5, 3)); dimnames(still) <- rep(list(c("3", "15")), 2)
  l <- .intensity_levels(list(still, still), c(2000, 2001, 2002))
  expect_equal(l$interval$intensity, c(0, 0))
  expect_true(all(is.na(c(l$interval$behaviour, l$category$behaviour, l$transition$behaviour))))
  one <- matrix(8, 1, 1, dimnames = list("3", "3"))
  expect_equal(nrow(.intensity_levels(list(one), c(2000, 2001))$transition), 0)
})

test_that("results conserve area and agree with land_change()", {
  maps <- example_maps()
  years <- c(1985, 2004, 2024)
  r <- land_intensity(maps, years = years, build_plot = FALSE)
  expect_s3_class(r, "biomastats_land_intensity")
  expect_null(r$plots)
  change <- land_change(maps, years = years, build_plot = FALSE)
  expect_equal(r$matrices, change$matrices[c("1985_2004", "2004_2024")])
  expect_equal(r$coverage, change$coverage)
  expect_equal(r$interval_level$change_ha, change$interval_metrics$change_ha[1:2])
  cm <- change$class_metrics[change$class_metrics$end_year - change$class_metrics$start_year < 30, ]
  expect_equal(pick(r$category_level, process = "gain")$area_ha, cm$gain_ha)
  expect_equal(pick(r$category_level, process = "loss")$area_ha, cm$loss_ha)
  # The duration-weighted mean of the intervals is the uniform reference.
  i <- r$interval_level
  expect_equal(stats::weighted.mean(i$intensity, i$duration_years), i$uniform[1])
  # Deviations from a uniform reference cancel out within each comparison.
  sums <- stats::aggregate(deviation_ha ~ start_year + process, r$category_level, sum)
  expect_equal(sums$deviation_ha, rep(0, 4), tolerance = 1e-8)
  t <- r$transition_level[!is.na(r$transition_level$behaviour), ]
  t$focus <- ifelse(t$process == "gain", t$to, t$from)
  sums <- stats::aggregate(deviation_ha ~ start_year + process + focus, t, sum)
  expect_equal(sums$deviation_ha, rep(0, nrow(sums)), tolerance = 1e-8)
  # Regression: a scalar reference recycled the ratio of the first class.
  k <- r$category_level[r$category_level$base_ha > 0, ]
  expect_equal(k$ratio, k$intensity / k$uniform)
  expect_equal(k$behaviour, ifelse(k$intensity > k$uniform, "active", "dormant"))
})

test_that("intensities reproduce the reference values computed with OpenLand", {
  # openland-reference.csv: OpenLand 1.0.5, intensityAnalysis(area_km2 = FALSE),
  # on the pixel counts of the bundled maps, for every gaining and losing class.
  ref <- utils::read.csv(test_path("fixtures", "openland-reference.csv"))
  r <- land_intensity(example_maps(), years = c(1985, 2004, 2024), build_plot = FALSE)
  l <- .intensity_levels(lapply(r$matrices, `[[`, "pixels"), r$years)
  key <- function(d) paste(d$level, d$start_year, d$process, d$from, d$to)
  ours <- rbind(
    data.frame(level = "interval", l$interval[c("start_year", "intensity", "uniform")], process = NA, from = NA, to = NA),
    data.frame(level = "category", l$category[c("start_year", "intensity", "uniform", "process")], from = l$category$code, to = NA),
    data.frame(level = "transition", l$transition[c("start_year", "intensity", "uniform", "process", "from", "to")]))
  i <- match(key(ref), key(ours))
  expect_false(anyNA(i))
  expect_equal(ours$intensity[i], ref$intensity, tolerance = 1e-10)
  expect_equal(ours$uniform[i], ref$uniform, tolerance = 1e-10)
  # OpenLand omits what did not happen; here those lines exist, with zero area.
  rest <- ours[-i, ]
  expect_true(all(is.na(rest$intensity) | rest$intensity == 0))
})

test_that("validation, classes in focus and the number of dates are explicit", {
  maps <- example_maps()
  expect_error(land_intensity(NULL), "data")
  expect_error(land_intensity(maps, years = 1985), "dois anos")
  for (years in list(c(1985, 1985), c(1985, 2030), c(1985.5, 1990))) {
    expect_error(land_intensity(maps, years = years), "years")
  }
  expect_error(land_intensity(maps, years = c(1985, 2024), gain_class = 999), "gain_class")
  expect_error(land_intensity(maps, years = c(1985, 2024), build_plot = NA), "build_plot")
  two <- land_intensity(maps, years = c(2024, 1985), build_plot = FALSE)
  expect_equal(two$years, c(1985, 2024))
  expect_true(all(is.na(two$stationarity$stationary)))
  annual <- land_intensity(maps, build_plot = FALSE)
  expect_equal(nrow(annual$interval_level), diff(maps$time_range))
})

test_that("tables and plots read in the chosen language, with stable names and codes", {
  maps <- example_maps()
  years <- c(1985, 2004, 2024)
  r <- lapply(c(pt = "pt", en = "en"), function(l) land_intensity(maps, years = years, language = l))
  for (n in c("interval_level", "category_level", "transition_level", "stationarity")) {
    pt <- r$pt[[n]]; en <- r$en[[n]]
    read <- grepl("label$", names(pt))
    expect_true(any(read))
    expect_identical(names(pt), names(en))
    expect_identical(pt[!read], en[!read])
    # Every code has its reading, and none of the terms is left untranslated.
    for (k in intersect(c("level", "process", "behaviour", "pattern"), names(pt))) {
      label <- paste0(k, "_label")
      expect_identical(is.na(pt[[label]]), is.na(pt[[k]]))
      expect_identical(en[[label]], pt[[k]])
      expect_false(any(pt[[label]] == en[[label]], na.rm = TRUE))
    }
  }
  expect_identical(r$pt$category_level$label, r$pt$category_level$classe)
  expect_identical(r$en$transition_level$from_label, r$en$transition_level$from_class)

  # Measuring text needs a device; the null one leaves no Rplots.pdf behind.
  grDevices::pdf(NULL); device <- grDevices::dev.cur(); on.exit(grDevices::dev.off(device), add = TRUE)
  drawn <- function(p) {
    text <- character()
    walk <- function(g) {
      if (!is.null(g$label)) text <<- c(text, as.character(g$label))
      for (child in c(g$grobs, g$children)) walk(child)
    }
    walk(ggplot2::ggplotGrob(p))
    unique(text[nzchar(text)])
  }
  # What both languages share are numbers, years, units and class codes.
  for (n in names(r$pt$plots)) {
    shared <- intersect(drawn(r$pt$plots[[n]]), drawn(r$en$plots[[n]]))
    expect_equal(grep("[[:alpha:]]", sub(" ha$", "", shared), value = TRUE), character(), info = n)
  }
})

test_that("numbers in the plots follow the language and the size of the area", {
  expect_equal(.intensity_number(1234567.891, 1, "pt"), "1.234.567,9")
  expect_equal(.intensity_number(1234567.891, 1, "en"), "1,234,567.9")
  expect_equal(.intensity_axis(c(0, 1e6), "pt"), c("0", "1.000.000"))
  expect_equal(.intensity_axis(c(0, .5), "pt"), c("0", "0,5"))
  maps <- example_maps()
  years <- c(1985, 2004, 2024)
  text <- function(r) r$plots$transition$data$text
  large <- small <- maps
  large$raster <- lapply(maps$raster, function(r) { raster::extent(r) <- raster::extent(-50, -48, -24, -22); r })
  large <- land_intensity(large, years = years, language = "en")
  expect_match(large$plots$transition$labels$subtitle, "thousand ha", fixed = TRUE)
  expect_true(all(nchar(text(large)) <= 5))
  small$raster <- lapply(maps$raster, function(r) raster::crop(r, raster::extent(r, 60, 80, 60, 80)))
  small <- land_intensity(small, years = years)
  expect_true(any(grepl(",", text(small), fixed = TRUE)))
  # "0" is kept for what did not happen; traces are shown as such.
  for (r in list(large, small)) expect_equal(text(r) == "0", r$plots$transition$data$area_ha == 0)
  # Classes stay in the order of the dictionary, whatever the layers contain.
  scales <- ggplot2::ggplot_build(small$plots$transition)$plot$scales
  expect_false(is.unsorted(-as.numeric(scales$get_scales("y")$get_limits())))
  expect_false(is.unsorted(as.numeric(scales$get_scales("x")$get_limits())))
})

test_that("plots are built in both languages and keep the dictionary colours", {
  maps <- example_maps()
  for (language in c("pt", "en")) {
    r <- land_intensity(maps, years = c(1985, 2004, 2024), language = language, gain_class = 3)
    expect_named(r$plots, c("interval", "stationarity", "category", "mosaic", "transition", "focus"))
    for (p in r$plots) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  }
  d <- r$class_dictionary
  scale <- ggplot2::ggplot_build(r$plots$mosaic)$plot$scales$get_scales("fill")
  expect_equal(unname(scale$map(as.character(d$code))), d$color)
  # In the mosaic, the rectangles add up to the annual change.
  m <- r$plots$mosaic$data
  expect_equal(sum((m$right - m$left) * m$intensity / 100), 2 * sum(r$interval_level$annual_change_ha))
  expect_true(any(grepl("Forest Formation", levels(r$plots$focus$data$panel))))
  long <- land_intensity(maps, years = 1985:1995)
  expect_s3_class(long$plots$stationarity, "ggplot")
  expect_null(long$plots$transition)
  # Without any change there is nothing to draw at the transition level.
  maps$raster[] <- maps$raster[1]
  still <- land_intensity(maps, years = c(1985, 2004, 2024))
  expect_null(still$plots$transition)
  expect_null(still$plots$focus)
  for (p in Filter(Negate(is.null), still$plots)) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

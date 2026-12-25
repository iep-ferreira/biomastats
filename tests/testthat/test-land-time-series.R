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

test_that("preparation preserves the native dictionary and data contract", {
  x <- 0:19; d <- series_fixture_set("3" = 100 + x, "15" = 200 - x)
  out <- land_time_series(d)
  expect_s3_class(out, "biomastats_time_series")
  expect_equal(out$class_dictionary$color, attr(d, "class_dictionary")$color)
  expect_equal(out$summary$status, c("ready", "ready"))
  expect_s3_class(ggplot2::ggplot_build(out$plot), "ggplot_built")
})

test_that("correlation compares two chosen series with association and significance", {
  x <- 0:29; d <- series_fixture_set("3" = 100 + x + sin(x), "15" = 200 - 2 * x - sin(x))
  z <- series_correlation(land_time_series(d), 3, 15)
  expect_s3_class(z, "biomastats_series_correlation")
  expect_lt(z$association$estimate, -.99)
  expect_equal(names(z$data), c("year", "area_x", "area_y"))
  expect_equal(names(z$plots), c("series", "association"))
  for (p in z$plots) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  en <- series_correlation(d, 3, 15, language = "en")
  expect_equal(en$plots$series$labels$x, "Year")
  expect_equal(z$plots$series$labels$x, "Ano")
})

test_that("continuous segmented and probabilistic bent-cable models recover a change", {
  x <- 0:39; yr <- 1985 + x; tau <- 20; scale <- 3
  h <- ifelse(x < tau - scale, 0, ifelse(x > tau + scale, x - tau, (x - tau + scale)^2 / (4 * scale)))
  obj <- land_time_series(series_fixture(100 + x + 3 * h, 3, yr), build_plot = FALSE)
  segmented <- series_fit_regime(obj, 3, model = "segmented", breaks = 1, bootstrap = 30, seed = 2)
  probabilistic <- series_fit_regime(obj, 3, model = "prob_bent_logistic", breaks = 1, bootstrap = 30, seed = 2)
  expect_equal(segmented$model, "segmented")
  expect_equal(probabilistic$model, "prob_bent_logistic")
  expect_lt(abs(probabilistic$change_points$estimate - (1985 + tau)), 2)
  expect_true(all(c("conf_low", "conf_high", "band_low", "band_high") %in% names(probabilistic$change_points)))
  expect_lte(probabilistic$change_points$conf_low, probabilistic$change_points$conf_high)
  expect_s3_class(ggplot2::ggplot_build(probabilistic$plot), "ggplot_built")
})

test_that("multiple transitions are selected by information criterion with kernels and bands", {
  x <- 0:49
  h <- function(tau, s) s * log1p(exp((x - tau) / s))
  y <- 100 + x - 3 * h(15, 1.5) + 4 * h(32, 2) + .05 * sin(3 * x)
  f <- series_fit_regime(series_fixture(y), 3, "prob_bent_logistic", max_breaks = 3, bootstrap = 25,
                         bootstrap_type = "block", seed = 1)
  expect_equal(f$breaks, 2L)
  expect_equal(f$model_table$breaks[f$model_table$selected], 2L)
  expect_lt(max(abs(f$change_points$estimate - (1985 + c(15, 32)))), 1)
  expect_equal(sort(unique(f$kernels$transition)), 1:2)
  expect_equal(nrow(f$transition_bands), 2L)
  expect_true(all(f$transition_bands$lower < f$change_points$estimate & f$change_points$estimate < f$transition_bands$upper))
  expect_equal(f$change_points$slope_after[1], f$change_points$slope_before[2])
  expect_equal(f$bootstrap_type, "block")
  expect_s3_class(ggplot2::ggplot_build(f$interval_plot), "ggplot_built")
  fixed <- series_fit_regime(series_fixture(y), 3, "segmented", breaks = 2, bootstrap = 0)
  expect_equal(nrow(fixed$model_table), 1L)
  expect_equal(nrow(fixed$kernels), 0L)
  auto <- series_fit_regime(series_fixture(y), 3, "auto", max_breaks = 2, bootstrap = 0, build_plot = FALSE)
  expect_true(all(c("segmented", "prob_bent_logistic") %in% auto$model_table$model))
  expect_equal(sum(auto$model_table$selected), 1L)
})

test_that("diagnostics and forecasts use one chosen fit without reselection", {
  x <- 0:24; obj <- land_time_series(series_fixture(50 + 1.5 * x + sin(x), 3), build_plot = FALSE)
  fit <- series_fit_regime(obj, 3, model = "linear", bootstrap = 0); diag <- series_diagnostics(fit); pred <- series_forecast(fit, horizon = 4)
  expect_equal(pred$model, "linear")
  expect_equal(pred$projection$year, 2010:2013)
  expect_true(all(pred$projection$upper > pred$projection$lower))
  expect_true(all(c("ljung_box_p_value", "rmse", "durbin_watson", "residual_acf1") %in% names(diag$quality)))
  for (p in diag$plots) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("dense curves and recovered threshold kernels agree with their models", {
  x <- 0:39
  y <- 100 + x + 3 * 2 * log1p(exp((x - 20) / 2)) + .1 * sin(x)
  f <- series_fit_regime(series_fixture(y), 3, "prob_bent_logistic", breaks = 1, bootstrap = 0)
  tau <- f$fit$origin + f$fit$taus; s <- f$fit$scales
  expect_gt(nrow(f$curve), length(x))
  expect_true(all((x + 1985) %in% f$curve$year))
  expect_equal(f$curve$fitted, as.numeric(.regime_design(f$curve$year, f$fit) %*% f$fit$coef))
  expect_equal(f$fitted$fitted, f$curve$fitted[match(f$fitted$year, f$curve$year)])
  expect_equal(f$kernels$density, stats::dlogis(f$kernels$year, tau, s))
  expect_equal(stats::plogis(c(f$transition_bands$lower, f$transition_bands$upper), tau, s), c(.1, .9))
  u <- series_fit_regime(series_fixture(y), 3, "prob_bent_uniform", breaks = 1, bootstrap = 0)
  expect_equal(c(u$transition_bands$lower, u$transition_bands$upper),
               u$fit$origin + u$fit$taus + c(-.8, .8) * u$fit$scales)
  expect_s3_class(ggplot2::ggplot_build(f$plot), "ggplot_built")
  expect_s3_class(ggplot2::ggplot_build(series_forecast(f)$plot), "ggplot_built")
  expect_match(f$plot$labels$y, "\u00c1rea")
})

test_that("serial adjustment, transformations and input checks", {
  set.seed(10); x <- 0:29
  d <- series_fixture_set("3" = 100 + x + rnorm(30), "15" = 100 + 2 * x + rnorm(30))
  a <- d[d$land_class == 3, ]; b <- d[d$land_class == 15, ]
  z <- series_correlation(d, 3, 15, transformation = "detrended")
  expect_equal(z$paired$area_x, as.numeric(residuals(lm(a$area ~ a$year))))
  expect_lte(z$association$n_effective, z$association$n)
  expect_equal(nrow(series_correlation(d, 3, 15, transformation = "difference")$paired), 29)
  k <- series_correlation(d, 3, 15, method = "kendall", build_plot = FALSE)
  expect_true(is.na(k$association$p_serial))
  expect_equal(k$association$estimate, unname(cor(a$area, b$area, method = "kendall")))
  expect_error(series_correlation(d[-5, ], 3, 15), "consecutivos")
  expect_error(series_correlation(d, 3, 3), "distintas")
})

# ---- Several pairs and multiple testing --------------------------------------

family_fixture <- function() {
  set.seed(42); shared <- cumsum(rnorm(30))
  series_fixture_set("3" = 50 + shared + rnorm(30, sd = .3), "15" = 90 - shared + rnorm(30, sd = .3),
                     "21" = 40 + cumsum(rnorm(30)), "39" = 60 + cumsum(rnorm(30)))
}

test_that("a single pair keeps its contract and is not adjusted", {
  d <- family_fixture()
  z <- series_correlation(d, 3, 15, build_plot = FALSE)
  expect_named(z, c("data", "paired", "association", "class_dictionary", "metadata", "plots"))
  expect_named(z$association, c("series_x", "series_y", "transformation", "method", "n", "estimate",
                                "p_value", "n_effective", "p_serial"))
  expect_warning(series_correlation(d, 3, 15, build_plot = FALSE, p_adjust = "BY"), "p_adjust")
  expect_no_warning(series_correlation(d, 3, 15, build_plot = FALSE))
})

test_that("all pairs reproduce the pairwise calls, for every transformation and method", {
  d <- family_fixture()
  for (transformation in c("level", "difference", "detrended")) for (method in c("pearson", "spearman", "kendall")) {
    z <- series_correlation(d, transformation = transformation, method = method, build_plot = FALSE)
    a <- z$association
    expect_equal(nrow(a), choose(4, 2))
    single <- do.call(rbind, lapply(seq_len(nrow(a)), function(i)
      series_correlation(d, a$series_x[i], a$series_y[i], transformation = transformation,
                         method = method, build_plot = FALSE)$association))
    expect_equal(a[names(single)], single)
    expect_equal(z$multiplicity$p_column, if (method == "pearson") "p_serial" else "p_value")
    expect_equal(a$p_adjusted, p.adjust(a[[z$multiplicity$p_column]], "holm"))
  }
})

test_that("Holm and Benjamini-Yekutieli follow their definitions and other adjustments are refused", {
  d <- family_fixture()
  p <- series_correlation(d, build_plot = FALSE)$association$p_serial
  m <- length(p); o <- order(p)
  adjusted <- function(method) series_correlation(d, build_plot = FALSE, p_adjust = method)$association$p_adjusted
  by <- numeric(m); by[o] <- pmin(1, rev(cummin(rev(p[o] * m * sum(1 / seq_len(m)) / seq_len(m)))))
  holm <- numeric(m); holm[o] <- pmin(1, cummax(p[o] * (m - seq_len(m) + 1)))
  expect_equal(adjusted("BY"), by)
  expect_equal(adjusted("holm"), holm)
  expect_equal(series_correlation(d, build_plot = FALSE)$association$p_adjusted, holm)
  for (method in list("BH", "fdr", "bonferroni", "none", "hochberg", "hommel", c("holm", "BY"), NA, NULL))
    expect_error(series_correlation(d, build_plot = FALSE, p_adjust = method), "dependentes")
})

test_that("the family is the set of distinct pairs that was requested", {
  d <- family_fixture()
  pairs <- function(...) {
    a <- series_correlation(d, ..., build_plot = FALSE)$association
    paste(a$series_x, a$series_y)
  }
  expect_equal(pairs(c(39, 15, 3)), c("39 15", "39 3", "15 3"))
  expect_equal(pairs(39, c(3, 15, 21)), c("39 3", "39 15", "39 21"))
  expect_setequal(pairs(c(3, 15), c(3, 15, 39)), c("15 3", "3 39", "15 39"))
  expect_error(pairs(39), "series_y")
  expect_error(pairs(series_y = c(3, 15)), "series_x")
  expect_error(pairs(c(3, 3)), "distintas")
  expect_error(pairs(c(3, 15, 99)), "99")
  expect_error(series_correlation(d[-5, ], build_plot = FALSE), "consecutivos")
})

test_that("pairs with a constant series have no test and do not count", {
  y <- cumsum(c(1, -2, 3, 1, -1, 2, -3, 1, 2, -1))
  d <- series_fixture_set("3" = 50 + y, "15" = 80 - y + sin(1:10), "39" = 20 + cos(1:10), "33" = rep(5, 10))
  z <- series_correlation(d)
  constant <- z$association$series_x == 33 | z$association$series_y == 33
  expect_equal(sum(constant), 3)
  expect_true(all(is.na(z$association$p_adjusted[constant])))
  expect_equal(z$multiplicity[c("pairs", "n_tests")], list(pairs = 6L, n_tests = 3L))
  expect_equal(z$association$p_adjusted[!constant], p.adjust(z$association$p_serial[!constant], "holm"))
  expect_no_error(ggplot2::ggplot_build(z$plots$matrix))
})

test_that("the coefficient matrix is an editable ggplot with labels in both languages", {
  d <- family_fixture()
  pt <- series_correlation(d); en <- series_correlation(d, language = "en", p_adjust = "BY")
  expect_named(pt$plots, "matrix")
  for (z in list(pt, en)) expect_s3_class(ggplot2::ggplot_build(z$plots$matrix), "ggplot_built")
  expect_match(pt$plots$matrix$labels$caption, "Holm; 6 testes", fixed = TRUE)
  expect_match(en$plots$matrix$labels$caption, "Benjamini-Yekutieli; 6 tests", fixed = TRUE)
  restored <- tempfile(fileext = ".rds"); on.exit(unlink(restored))
  saveRDS(pt, restored)
  expect_equal(readRDS(restored)$association, pt$association)
})

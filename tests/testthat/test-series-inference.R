broken_series <- function(tau = c(13, 26), change = c(4, -4), rho = 0, seed = 1, scale = 0) {
  t <- 0:39; set.seed(seed)
  h <- vapply(tau, function(a) if (scale) scale * log1p(exp((t - a) / scale)) else pmax(0, t - a), numeric(40))
  200 + .5 * t + as.numeric(h %*% change) + as.numeric(.ar1_draws(t, 1, rho, 1))
}

test_that("the regime fit does not depend on the area unit", {
  y <- broken_series() / 1000
  for (model in c("segmented", "prob_bent_logistic")) {
    a <- series_fit_regime(series_fixture(y), 3, model, breaks = 2, bootstrap = 60, seed = 1, build_plot = FALSE)
    b <- series_fit_regime(series_fixture(1e4 * y), 3, model, breaks = 2, bootstrap = 60, seed = 1, build_plot = FALSE)
    expect_equal(a$change_points$estimate, b$change_points$estimate, tolerance = 1e-6)
    expect_equal(a$change_points$conf_low, b$change_points$conf_low, tolerance = 1e-5)
    expect_equal(1e4 * a$regimes$slope, b$regimes$slope, tolerance = 1e-4)
  }
})

test_that("the exact gradient agrees with numerical derivatives", {
  t <- 0:39; y <- broken_series()
  for (model in c("segmented", "bent_cable", "prob_bent_logistic")) {
    f <- .regime_objective(t, y, model, 2, 2, 37, 3)
    u <- c(-.63, .27, if (model != "segmented") log(c(1.7, 2.9)))
    numeric <- vapply(seq_along(u), function(i) { d <- replace(0 * u, i, 1e-5); (f$value(u + d) - f$value(u - d)) / 2e-5 }, 0)
    expect_equal(f$gradient(u), numeric, tolerance = 1e-4)
  }
})

test_that("residual variance divides by n - K - 2 and the criteria count every parameter", {
  f <- series_fit_regime(series_fixture(broken_series()), 3, "segmented", breaks = 2, bootstrap = 0, build_plot = FALSE)$fit
  expect_equal(f$sigma2, f$rss / (40 - 2 - 2))
  expect_equal(f$n_par, 7) # four coefficients, two centres and the variance
  M <- .residual_maker(.regime_matrix(f$x, f$taus, f$scales, f$model))
  expect_equal(.ar1_sigma(f$residual, M, f$x, 0)^2, f$sigma2)
})

test_that("the annual grid search finds the exact best arrangement", {
  t <- 0:19; y <- broken_series()[1:20]; g <- .change_grid(t, 2, 3); best <- .change_grid_fit(g, cbind(y, rev(y)), 0:2)
  brute <- function(z) min(unlist(lapply(g$scales, function(s) apply(g$index[[2]], 2, function(i) {
    X <- cbind(1, t, vapply(g$centres[i], function(a) if (s) .h_uniform(t, a, s) else pmax(0, t - a), numeric(20)))
    sum(stats::lm.fit(X, z)$residuals^2)
  }))))
  expect_equal(best[[3]]$rss, c(brute(y), brute(rev(y))), tolerance = 1e-8, ignore_attr = TRUE)
  X <- .change_grid_design(g, 2, best[[3]]$best[1], best[[3]]$scale[1])
  expect_equal(sum(stats::lm.fit(X, y)$residuals^2), best[[3]]$rss[1], ignore_attr = TRUE)
})

test_that("serial correlation is recovered despite strong abrupt changes", {
  t <- 0:39
  rho <- vapply(c(0, .6), function(r) stats::median(vapply(1:12, function(s) .series_ar1(t, broken_series(change = c(8, -8), rho = r, seed = s))$rho, 0)), 0)
  expect_lt(rho[1], .25); expect_gt(rho[2], .35); expect_lt(rho[2], .85)
  fixed <- .series_ar1(t, broken_series(), rho = .3)
  expect_equal(fixed$rho, .3); expect_equal(fixed$rho_upper, .3); expect_false(fixed$estimated)
  free <- .series_ar1(t, broken_series(rho = .4)); expect_gt(free$rho_upper, free$rho)
})

test_that("the detection test finds the number of changes and can drive the selection", {
  two <- series_fit_regime(series_fixture(broken_series()), 3, "auto", criterion = "test", bootstrap = 99, seed = 1, build_plot = FALSE)
  expect_equal(two$detection$supported, 2L); expect_equal(two$breaks, 2L)
  expect_equal(two$detection$table$changes, 0:2)
  expect_true(all(two$change_points$conf_low < 1985 + c(13, 26) & two$change_points$conf_high > 1985 + c(13, 26)))
  expect_true(all(two$change_points$slope_change_low * two$change_points$slope_change_high > 0))
  none <- series_fit_regime(series_fixture(broken_series(change = c(0, 0), seed = 3)), 3, "auto", criterion = "test", bootstrap = 0, build_plot = FALSE)
  expect_equal(none$breaks, 0L); expect_equal(none$model, "linear")
  linear <- series_fit_regime(series_fixture(broken_series()), 3, "linear", criterion = "test", bootstrap = 0, build_plot = FALSE)
  expect_equal(linear$breaks, 0L)
})

test_that("number and nature of the changes are both chosen by default", {
  fit <- function(y, ...) series_fit_regime(series_fixture(y), 3, bootstrap = 0, seed = 1, build_plot = FALSE, ...)
  abrupt <- fit(broken_series()); gradual <- fit(broken_series(scale = 3))
  expect_equal(abrupt$criterion, "test"); expect_equal(c(abrupt$breaks, gradual$breaks), c(2L, 2L))
  expect_equal(abrupt$change_points$nature, rep("abrupt", 2)); expect_equal(gradual$change_points$nature, rep("gradual", 2))
  expect_setequal(abrupt$model_table$model, c("segmented", "bent_cable", "prob_bent_uniform", "prob_bent_logistic"))
  expect_equal(unique(abrupt$model_table$breaks), abrupt$detection$supported)
  # every gradual change has its threshold kernel, and the duration comes from it
  t <- 0:39; set.seed(6); quadratic <- fit(200 + .5 * t + 4 * .h_uniform(t, 20, 6) + rnorm(40, sd = .3), breaks = 1)
  expect_equal(quadratic$model, "bent_cable"); s <- quadratic$change_points$scale
  expect_equal(max(quadratic$kernels$density), 1 / (2 * s)); expect_equal(range(quadratic$kernels$year[quadratic$kernels$density > 0]), quadratic$change_points$estimate + c(-s, s))
  for (f in list(gradual, quadratic)) for (j in seq_len(f$breaks)) {
    k <- f$kernels[f$kernels$transition == j, ]; k <- k[!duplicated(k$cdf), ]
    expect_equal(diff(stats::approx(k$cdf, k$year, c(.1, .9))$y), f$change_points$duration[j], tolerance = .01)
  }
})

test_that("short series are tested only for the changes they can hold", {
  years <- function(n) { t <- seq_len(n) - 1; set.seed(1); 100 + 20 * pmax(0, t - 2) - 40 * pmax(0, t - 5) + (n > 8) * 40 * pmax(0, t - 8) + rnorm(n, sd = .05) }
  for (n in c(8, 11)) {
    f <- series_fit_regime(series_fixture(years(n)), 3, bootstrap = 0, seed = 1, build_plot = FALSE)
    expect_equal(f$breaks, f$detection$supported); expect_lt((f$breaks - 1) * 3, n - 5)
  }
  expect_error(series_fit_regime(series_fixture(years(11)), 3, min_separation = -1), "min_separation")
})

test_that("equivalent overlapping transitions are reported as separate ones", {
  t <- 0:39; set.seed(4); noise <- rnorm(40, sd = .3)
  curve <- function(s, b) as.numeric(.regime_matrix(t, s$taus, s$scales, "bent_cable")[, 3:4] %*% b)
  overlapping <- list(taus = c(16, 24), scales = c(6, 6)); separate <- .separate_transitions(overlapping, "bent_cable")
  expect_equal(separate, list(taus = c(14, 26), scales = c(4, 4))); expect_equal(.overlap_years(separate, "bent_cable"), 0)
  expect_equal(curve(overlapping, c(3, -3)), curve(separate, c(2, -2)))
  for (model in c("bent_cable", "prob_bent_logistic")) {
    f <- .fit_regime_k(t, 200 + curve(separate, c(2, -2)) + noise, model, 2)
    expect_lt(max(abs(f$taus - c(14, 26))), 1); expect_equal(unname(f$coef[3:4]), c(2, -2), tolerance = .1)
  }
  # changes of the same sign that overlap have no separate equivalent and are kept
  same <- .fit_regime_k(t, 200 + curve(list(taus = c(17, 23), scales = c(6, 6)), c(4, 4)) + noise / 10, "bent_cable", 2)
  expect_gt(.overlap_years(same, "bent_cable"), 1)
})

test_that("regimes report coefficients and mean observed rates", {
  f <- series_fit_regime(series_fixture(broken_series(scale = 2)), 3, "prob_bent_logistic", breaks = 2, bootstrap = 40, seed = 1)
  r <- f$regimes; at <- function(year) as.numeric(.regime_design(year, f$fit) %*% f$fit$coef)
  expect_equal(r$mean_rate, (at(r$end) - at(r$start)) / (r$end - r$start))
  expect_equal(r$slope, unname(f$fit$coef[2] + c(0, cumsum(f$fit$coef[3:4]))))
  expect_true(all(r$mean_rate_low <= r$mean_rate & r$mean_rate <= r$mean_rate_high))
  expect_true(all(f$change_points$window_low <= f$change_points$band_low & f$change_points$window_high >= f$change_points$band_high))
  expect_s3_class(ggplot2::ggplot_build(f$rate_plot), "ggplot_built")
})

test_that("fits are reproducible, leave the generator untouched and validate rho", {
  d <- series_fixture(broken_series(rho = .4)); set.seed(9); before <- .Random.seed
  a <- series_fit_regime(d, 3, "segmented", bootstrap = 40, seed = 5, build_plot = FALSE); z <- series_adequacy(a)
  expect_identical(.Random.seed, before)
  expect_equal(a$regimes, series_fit_regime(d, 3, "segmented", bootstrap = 40, seed = 5, build_plot = FALSE)$regimes)
  for (type in c("residual", "block")) expect_equal(nrow(series_fit_regime(d, 3, "segmented", breaks = 1, bootstrap = 25, bootstrap_type = type, seed = 1, build_plot = FALSE)$bootstrap), 25)
  expect_error(series_fit_regime(d, 3, rho = 1), "rho")
})

test_that("the duration is the distance between the chosen threshold quantiles", {
  d <- series_fixture(broken_series(scale = 2))
  fit <- function(...) series_fit_regime(d, 3, "prob_bent_logistic", breaks = 2, bootstrap = 40, seed = 1, build_plot = FALSE, ...)
  a <- fit(); b <- fit(kernel_quantiles = c(.05, .95))
  expect_equal(a$change_points$duration, 2 * stats::qlogis(.9) * a$change_points$scale)
  expect_equal(b$change_points$duration, 2 * stats::qlogis(.95) * b$change_points$scale)
  expect_equal(a$change_points$estimate, b$change_points$estimate)
  expect_equal(b$change_points$duration_low / a$change_points$duration_low, rep(stats::qlogis(.95) / stats::qlogis(.9), 2))
  u <- series_fit_regime(d, 3, "bent_cable", breaks = 2, bootstrap = 0, build_plot = FALSE)$change_points
  expect_equal(u$duration, 1.6 * u$scale)
  abrupt <- series_fit_regime(d, 3, "segmented", breaks = 2, bootstrap = 25, seed = 1, build_plot = FALSE)$change_points
  expect_equal(abrupt$duration, c(0, 0)); expect_equal(abrupt$nature, rep("abrupt", 2))
  expect_error(fit(kernel_quantiles = c(.9, .1)), "kernel_quantiles")
})

test_that("the validity check accepts linear regimes and identifies each kind of departure", {
  t <- 0:39; fit <- function(y, ...) series_fit_regime(series_fixture(y), 3, bootstrap = 99, seed = 1, build_plot = FALSE, ...)
  met <- function(x, criterion) x$criteria$met[x$criteria$criterion == criterion]
  good <- series_adequacy(fit(broken_series(), model = "segmented", breaks = 2))
  expect_equal(good$validity, "valid"); expect_true(all(good$criteria$met)); expect_equal(nrow(good$outliers), 0L)
  expect_output(print(good), "linear_regimes")

  set.seed(2); noise <- rnorm(40)
  curved <- series_adequacy(fit(100 + .15 * (t - 20)^2 + noise, model = "segmented", breaks = 0, rho = 0))
  expect_false(met(curved, "linear_regimes")); expect_equal(curved$validity, "not_valid")

  overlap <- 200 + 4 * .h_uniform(t, 17, 6) + 4 * .h_uniform(t, 23, 6) + noise / 10
  overlap <- series_adequacy(fit(overlap, model = "bent_cable", breaks = 2, rho = 0))
  expect_false(met(overlap, "separate_changes")); expect_lt(overlap$criteria$observed[overlap$criteria$criterion == "separate_changes"], 0)
  expect_equal(overlap$linearity$regime, 1:3)

  y <- broken_series(); y[8] <- y[8] + 12
  outlier <- series_adequacy(fit(y, model = "segmented", breaks = 2, rho = 0), language = "en")
  expect_false(met(outlier, "outliers")); expect_true(1992 %in% outlier$outliers$year); expect_match(outlier$message, "1992")

  spread <- series_adequacy(fit(200 + 4 * pmax(0, t - 20) + noise * ifelse(t < 20, .2, 3), model = "segmented", breaks = 1, rho = 0))
  expect_false(met(spread, "residuals")); expect_lt(spread$residual_tests$p_adjusted[2], .05)

  supported <- series_adequacy(fit(broken_series(), model = "segmented", breaks = 2, rho = .9)); expect_true(met(supported, "autocorrelation"))
  high <- series_adequacy(fit(broken_series(change = c(0, 0), seed = 3), model = "linear", rho = .9))
  expect_false(met(high, "autocorrelation")); expect_equal(high$validity, "not_valid")
  zeros <- series_adequacy(fit(c(rep(0, 28), 1:12 + rnorm(12, sd = .1)), model = "segmented", breaks = 1))
  expect_false(met(zeros, "informative_years"))
  exact <- series_adequacy(fit(2 * t + 5, model = "linear")); expect_equal(nrow(exact$outliers), 0L); expect_true(met(exact, "linear_regimes"))
  few <- series_adequacy(fit(broken_series(), model = "segmented", breaks = 1), language = "en")
  expect_false(met(few, "number_of_changes")); expect_match(few$message, "the test supports 2")
  expect_error(series_adequacy(list()), "series_fit_regime"); expect_error(series_adequacy(fit(broken_series()), simulations = 5), "simulations")
})

test_that("missing years are accepted", {
  d <- series_fixture(broken_series()); d$area[c(5, 20)] <- NA
  f <- series_fit_regime(d, 3, "segmented", breaks = 2, bootstrap = 30, seed = 1, build_plot = FALSE)
  expect_equal(nrow(f$fitted), 38L); expect_equal(nrow(series_adequacy(f)$linearity), 3L)
})

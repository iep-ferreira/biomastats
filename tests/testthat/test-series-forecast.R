# Projection intervals, reliability of the last regime and validation.

forecast_series <- function(y, code = 3, collection = 10, unit = "km2", start = 1985) {
  d <- data.frame(land_class = code, year = start + seq_along(y) - 1, area = y)
  attr(d, "metadata") <- list(collection = collection, area_unit = unit, years = d$year)
  attr(d, "class_dictionary") <- .biomastats_dictionary(10, code)
  d
}
noisy_series <- function(taus, slopes, sd = 1, n = 40, seed = 1) {
  t <- seq_len(n) - 1; set.seed(seed)
  100 + slopes[1] * t + rowSums(vapply(seq_along(taus), function(j) slopes[j + 1] * pmax(0, t - taus[j]), t)) + rnorm(n, 0, sd)
}
fit_quietly <- function(y, ...) series_fit_regime(forecast_series(y), 3, bootstrap = 0, build_plot = FALSE, ...)

test_that("without transitions the interval is the exact linear prediction interval", {
  set.seed(2); y <- 50 + 1.5 * (0:24) + rnorm(25)
  f <- fit_quietly(y, model = "linear"); reference <- lm(y ~ x, data.frame(y = y, x = 0:24))
  for (level in c(.8, .95)) for (effective in c(TRUE, FALSE)) {
    p <- series_forecast(f, 5, level = level, effective_df = effective, build_plot = FALSE)
    expected <- predict(reference, data.frame(x = 25:29), interval = "prediction", level = level)
    expect_equal(as.matrix(p$projection[c("prediction", "lower", "upper")]), expected, ignore_attr = TRUE)
    expect_equal(p$degrees_of_freedom$linear, 2); expect_equal(p$degrees_of_freedom$residual, 23)
  }
  expect_equal(p$last_observed$area, y[25])
})

test_that("effective_df = FALSE is conditional on the fitted transitions", {
  y <- noisy_series(15, c(0, 3)); f <- fit_quietly(y, model = "segmented", breaks = 1)
  tau <- f$fit$taus; d <- data.frame(y = y, x = 0:39, h = pmax(0, 0:39 - tau))
  expected <- predict(lm(y ~ x + h, d), data.frame(x = 40:44, h = 40:44 - tau), interval = "prediction")
  p <- series_forecast(f, effective_df = FALSE, build_plot = FALSE)
  expect_equal(as.matrix(p$projection[c("prediction", "lower", "upper")]), expected, ignore_attr = TRUE)
  expect_true(is.na(p$degrees_of_freedom$effective))
  expect_true(all(is.na(p$projection$expected_coverage)))
})

test_that("effective degrees of freedom include the cost of the transitions", {
  y <- noisy_series(c(12, 24), c(0, 3, -3)); f <- fit_quietly(y, model = "segmented", breaks = 2)
  set.seed(99); state <- .Random.seed
  p <- series_forecast(f, replicates = 100, build_plot = FALSE)
  expect_identical(.Random.seed, state)
  expect_identical(p, series_forecast(f, replicates = 100, build_plot = FALSE))
  g <- p$degrees_of_freedom
  expect_equal(g$linear, 4); expect_equal(g$parameters, 6)
  expect_gt(g$effective, 4); expect_lt(g$effective, 7.5)
  expect_equal(g$residual, 40 - g$effective)
  conditional <- series_forecast(f, effective_df = FALSE, build_plot = FALSE)
  expect_equal(p$projection$prediction, conditional$projection$prediction)
  expect_true(all(p$projection$upper > conditional$projection$upper))
  expect_true(all(p$projection$expected_coverage > .9 & p$projection$expected_coverage < 1))
})

test_that("reliability separates an established last regime from a recent one", {
  good <- fit_quietly(noisy_series(15, c(0, 3)), model = "segmented", breaks = 1)
  expect_silent(p <- series_forecast(good, replicates = 50, build_plot = FALSE))
  expect_equal(p$reliability$level, "no_warning"); expect_true(all(p$reliability$criteria$met))
  expect_equal(p$reliability$criteria$value[1], sum(0:39 > good$fit$taus))
  recent <- fit_quietly(noisy_series(36, c(0, 6)), model = "segmented", breaks = 1)
  expect_message(q <- series_forecast(recent, replicates = 50, build_plot = FALSE), "n\u00e3o confi\u00e1vel")
  expect_equal(q$reliability$level, "unreliable")
  expect_false(any(q$reliability$criteria$met[1:2]))
  expect_message(en <- series_forecast(recent, effective_df = FALSE, language = "en"), "Unreliable projection")
  expect_match(en$plot$labels$caption, "Unreliable projection")
  expect_true(is.na(en$reliability$criteria$met[3]))
  expect_s3_class(ggplot2::ggplot_build(en$plot), "ggplot_built")
})

test_that("the end of a gradual transition counts for the last regime", {
  f <- list(breaks = 1, taus = 30, scales = 5)
  expect_equal(.last_transition_end(c(f, model = "segmented")), 30)
  expect_equal(.last_transition_end(c(f, model = "bent_cable")), 34)
  expect_equal(.last_transition_end(c(f, model = "prob_bent_logistic")), 30 + 5 * qlogis(.9))
})

test_that("retrospective validation uses only the years before each origin", {
  y <- noisy_series(15, c(0, 3)); d <- forecast_series(y); origins <- c(2012, 2016, 2020)
  v <- series_validate(d, 3, origins = origins, model = "segmented", breaks = 1, effective_df = FALSE)
  expect_s3_class(v, "biomastats_series_validation"); expect_equal(v$type, "retrospective")
  k <- v$comparisons
  expect_equal(k$origin, rep(origins, c(5, 5, 4))); expect_equal(k$year, k$origin + k$horizon)
  expect_equal(k$observed, y[k$year - 1984]); expect_equal(k$error, k$prediction - k$observed)
  expect_equal(k$persistence_error, y[k$origin - 1984] - k$observed)
  # Each origin equals a fit and a projection made with the truncated series.
  f <- fit_quietly(y[1:28], model = "segmented", breaks = 1)
  p <- suppressMessages(series_forecast(f, effective_df = FALSE, build_plot = FALSE))
  expect_equal(k[k$origin == 2012, c("prediction", "lower", "upper")], p$projection[c("prediction", "lower", "upper")],
               ignore_attr = TRUE)
  changed <- d; changed$area[changed$year > 2012] <- 0
  w <- series_validate(changed, 3, origins = 2012, model = "segmented", breaks = 1, effective_df = FALSE, build_plot = FALSE)
  expect_equal(w$comparisons$prediction, k$prediction[k$origin == 2012])
  expect_equal(v$overall$mae, mean(abs(k$error))); expect_equal(v$overall$coverage, mean(k$covered))
  expect_equal(v$overall$relative_mae, mean(abs(k$error)) / mean(abs(k$persistence_error)))
  expect_equal(sum(v$by_horizon$comparisons), nrow(k)); expect_equal(sum(v$by_reliability$comparisons), nrow(k))
  for (plot in v$plots) expect_s3_class(ggplot2::ggplot_build(plot), "ggplot_built")
})

test_that("prospective validation compares a saved projection with new maps", {
  y <- noisy_series(15, c(0, 3), n = 43)
  f <- fit_quietly(y[1:40], model = "segmented", breaks = 1); p <- series_forecast(f, replicates = 50, build_plot = FALSE)
  v <- series_validate(p, new_data = forecast_series(y), language = "en")
  expect_equal(v$type, "prospective"); expect_equal(v$comparisons$year, 2025:2027)
  expect_equal(v$comparisons$prediction, p$projection$prediction[1:3])
  expect_equal(v$comparisons$observed, y[41:43]); expect_equal(v$comparisons$persistence_error, y[40] - y[41:43])
  expect_equal(v$plots$error$labels$x, "Years ahead")
  only_new <- forecast_series(y[41:43], start = 2025)
  expect_equal(series_validate(p, new_data = only_new, build_plot = FALSE)$overall, v$overall)
  expect_warning(series_validate(p, new_data = forecast_series(y, collection = 11), build_plot = FALSE), "outra cole")
  expect_error(series_validate(p, new_data = forecast_series(y, unit = "ha")), "unidade")
  expect_error(series_validate(p, new_data = forecast_series(y[1:40])), "anos da proje")
  expect_error(series_validate(p), "new_data")
})

test_that("invalid arguments are rejected", {
  y <- noisy_series(15, c(0, 3)); d <- forecast_series(y); f <- fit_quietly(y, model = "linear")
  expect_error(series_forecast(f, level = 1), "level"); expect_error(series_forecast(f, effective_df = NA), "effective_df")
  expect_error(series_forecast(f, replicates = 5), "replicates")
  expect_error(series_validate(d), "series"); expect_error(series_validate(d, 3, horizon = 0), "horizon")
  expect_error(series_validate(d, 3, origins = 2024), "origins"); expect_error(series_validate(d, 3, origins = 1990), "10 observa")
  expect_error(series_validate(d, 3, new_data = d), "new_data")
  expect_error(series_validate(forecast_series(y[1:15]), 3), "21 observa")
})

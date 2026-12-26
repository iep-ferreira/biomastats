#' Forecast one selected land-cover regime model
#'
#' Extends the last fitted regime and tells whether the series supports that
#' projection. The interval uses Student's t distribution and the residual
#' variance `RSS / (n - df)`.
#'
#' **Degrees of freedom.** Given the transitions, the model is linear and has
#' `breaks + 2` coefficients. Centres and scales are also estimated, but their
#' cost is not necessarily one degree of freedom each. With `effective_df = TRUE`,
#' `df` is the covariance definition of Ye (1998), `sum(cov(y, fitted)) / sigma^2`,
#' estimated by refitting the model to `replicates` series simulated from it, with
#' independent normal errors. With `effective_df = FALSE`, `df = breaks + 2`: the
#' interval is conditional on the transitions, as if they were known.
#'
#' **Reliability.** `reliability` gathers up to three criteria:
#' * `last_regime_years`: years observed after the last transition (at least 8);
#' * `recent_conformity`: share of the last five observations inside the interval
#'   projected by the same model refitted without them (at least 0.8);
#' * `expected_coverage`: coverage of the interval in the last projected year when
#'   the fitted model is true, in the simulated series (at least `level - 0.05`;
#'   only with `effective_df = TRUE`). It falls when the last regime is poorly
#'   identified.
#'
#' The level is `"no_warning"` (all criteria met), `"caution"` (one not met) or
#' `"unreliable"` (two or more not met). `"no_warning"` does not guarantee the
#' projection: no criterion can anticipate a new transition. Use
#' [series_validate()] to measure the actual errors.
#' @param fit A fitted model returned by [series_fit_regime()].
#' @param horizon Number of annual observations to project.
#' @param level Nominal coverage of the prediction interval.
#' @param language Plot labels, `"pt"` or `"en"`; defaults to the fit language.
#' @param build_plot Return an editable ggplot.
#' @param effective_df Use effective degrees of freedom (default) or, if `FALSE`,
#'   only the linear coefficients.
#' @param replicates Number of simulated series for the effective degrees of
#'   freedom.
#' @param seed Seed of the simulation. The state of the random number generator
#'   of the session is restored; `NULL` uses that state.
#' @return A `biomastats_series_forecast` object with `projection` (year,
#' prediction, interval, negative-value flag and expected coverage),
#' `degrees_of_freedom`, `reliability` (`level`, `label`, `message` and the table
#' `criteria`), `last_observed` and `plot`. The projection remains conditional on
#' the selected model and does not reselect it. Negative predictions are flagged,
#' never clipped.
#' @references Ye, J. (1998). On measuring and correcting the effects of data
#'   mining and model selection. *Journal of the American Statistical
#'   Association*, 93(441), 120-131. \doi{10.1080/01621459.1998.10474094}
#' @seealso [series_validate()]
#' @export
series_forecast <- function(fit, horizon = 5L, level = .95, language = NULL, build_plot = TRUE,
                            effective_df = TRUE, replicates = 200L, seed = 1L) {
  if (!inherits(fit, "biomastats_series_fit")) stop("fit deve ser retornado por series_fit_regime().")
  if (!is.numeric(horizon) || length(horizon) != 1L || horizon < 0) stop("horizon deve ser inteiro n\u00e3o negativo.")
  .check_interval_arguments(level, effective_df, replicates)
  language <- language %||% fit$language %||% "pt"
  yrs <- if (horizon) max(fit$fitted$year) + seq_len(as.integer(horizon)) else numeric()
  core <- .regime_forecast(fit$fit, yrs, level, effective_df, replicates, seed, language)
  last <- fit$fitted[which.max(fit$fitted$year), ]
  out <- list(series = fit$series, model = fit$model, breaks = fit$breaks, level = level,
    projection = core$projection, degrees_of_freedom = core$degrees_of_freedom, reliability = core$reliability,
    last_observed = data.frame(year = last$year, area = last$observed),
    class_dictionary = fit$class_dictionary, metadata = fit$metadata, plot = NULL)
  class(out) <- "biomastats_series_forecast"
  if (horizon && out$reliability$level != "no_warning") message(out$reliability$message)
  if (isTRUE(build_plot)) out$plot <- .series_forecast_plot(fit, out, language)
  out
}

.check_interval_arguments <- function(level, effective_df, replicates) {
  if (!is.numeric(level) || length(level) != 1L || is.na(level) || level <= 0 || level >= 1)
    stop("level deve estar entre zero e um.")
  if (!is.logical(effective_df) || length(effective_df) != 1L || is.na(effective_df))
    stop("effective_df deve ser TRUE ou FALSE.")
  if (effective_df && (!is.numeric(replicates) || length(replicates) != 1L || is.na(replicates) || replicates < 20))
    stop("replicates deve ser pelo menos 20.")
}

# ---- Projection of one fitted regime ----------------------------------------

.regime_forecast <- function(f, years, level, effective_df, replicates, seed, language = "pt") {
  n <- length(f$y); linear <- length(f$coef)
  sim <- if (effective_df && f$breaks) .with_seed(seed, .regime_simulate(f, years, level, as.integer(replicates)))
  if (effective_df && f$breaks && is.null(sim)) warning("Graus de liberdade efetivos n\u00e3o estimados; ",
    "usados os coeficientes lineares.", call. = FALSE)
  df <- sim$df %||% linear
  p <- .regime_interval(f, years, level, df)
  expected <- if (!is.null(sim)) sim$coverage else
    rep(if (f$breaks) NA_real_ else level, length(years))
  list(
    projection = data.frame(year = years, prediction = p$fit, lower = p$fit - p$half, upper = p$fit + p$half,
                            negative = p$fit < 0, expected_coverage = expected),
    degrees_of_freedom = data.frame(linear = linear, effective = if (!is.null(sim) || (effective_df && !f$breaks)) df else NA_real_,
      parameters = f$n_par - 1, residual = n - df, standard_error = sim$standard_error %||% NA_real_,
      replicates = sim$replicates %||% 0L),
    reliability = .regime_reliability(f, level, utils::tail(expected, 1), language))
}

# Prediction interval with Student's t; df is spent by the fitted mean function.
.regime_interval <- function(f, years, level, df) {
  if (!length(years)) return(list(fit = numeric(), half = numeric()))
  n <- length(f$y); X <- .regime_design(years, f)
  inverse <- solve(crossprod(.regime_matrix(f$x, f$taus, f$scales, f$model)))
  list(fit = as.numeric(X %*% f$coef),
       half = stats::qt((1 + level) / 2, n - df) * sqrt(f$rss / (n - df) * (1 + rowSums((X %*% inverse) * X))))
}

# Refits the model to series simulated from it. The part of the covariance due to
# the linear coefficients is known (their number), so only the excess is averaged.
# Coverage integrates the future error analytically.
.regime_simulate <- function(f, years, level, replicates) {
  n <- length(f$y); linear <- length(f$coef); s <- sqrt(f$rss / (n - linear))
  if (s <= sqrt(.Machine$double.eps) * max(abs(f$y))) return(NULL)
  X <- .regime_matrix(f$x, f$taus, f$scales, f$model); hat <- X %*% solve(crossprod(X), t(X))
  start <- list(taus = f$taus, scales = f$scales); mean0 <- as.numeric(.regime_design(years, f) %*% f$coef)
  runs <- lapply(seq_len(replicates), function(b) {
    e <- stats::rnorm(n, 0, s)
    z <- tryCatch(.fit_regime_k(f$x, f$fitted + e, f$model, f$breaks, start = start,
                                min_sep = f$min_separation %||% 3), error = function(err) NULL)
    if (is.null(z)) return(NULL)
    z$origin <- f$origin; z$excess <- sum(e * (z$fitted - f$fitted) - e * (hat %*% e)) / s^2
    z
  })
  runs <- runs[!vapply(runs, is.null, logical(1))]
  if (length(runs) < 20) return(NULL)
  excess <- vapply(runs, `[[`, numeric(1), "excess")
  df <- min(max(linear, linear + mean(excess)), n - 2)
  covered <- vapply(runs, function(z) {
    p <- .regime_interval(z, years, level, df)
    stats::pnorm((p$fit + p$half - mean0) / s) - stats::pnorm((p$fit - p$half - mean0) / s)
  }, numeric(length(years)))
  list(df = df, standard_error = stats::sd(excess) / sqrt(length(excess)), replicates = length(runs),
       coverage = rowMeans(matrix(covered, nrow = length(years))))
}

# Evaluates code with a seed and restores the generator of the session.
.with_seed <- function(seed, code) {
  if (is.null(seed)) return(code)
  env <- globalenv(); old <- env[[".Random.seed"]]
  on.exit(if (is.null(old)) rm(".Random.seed", envir = env) else assign(".Random.seed", old, envir = env))
  set.seed(seed)
  code
}

# ---- Reliability of the last regime -----------------------------------------

.reliability_rules <- list(years = 8, held_out = 5L, conformity = .8, coverage_margin = .05)

# End of the last transition (90 percent quantile of the threshold), in model time.
.last_transition_end <- function(f) {
  if (!f$breaks) return(-Inf)
  if (.regime_has_scale(f$model)) .threshold_quantile(.9, f$taus[f$breaks], f$scales[f$breaks], f$model) else f$taus[f$breaks]
}

# Refits the same model without the last observations and checks whether they fall
# inside the interval projected from the earlier ones.
.recent_conformity <- function(f, level, held_out = .reliability_rules$held_out) {
  keep <- seq_along(f$y) <= length(f$y) - held_out
  if (sum(keep) < f$n_par + 2) return(NA_real_)
  t <- f$x[keep]; sep <- f$min_separation %||% 3
  start <- if (f$breaks && max(f$taus) < max(t) - 2) list(taus = f$taus, scales = f$scales)
  z <- tryCatch(.fit_regime_k(t, f$y[keep], f$model, f$breaks, start = start, min_sep = sep), error = function(e) NULL)
  if (is.null(z)) return(NA_real_)
  z$origin <- f$origin
  p <- .regime_interval(z, f$x[!keep] + f$origin, level, length(z$coef))
  mean(abs(f$y[!keep] - p$fit) <= p$half)
}

.regime_reliability <- function(f, level, expected, language = "pt") {
  rules <- .reliability_rules; if (!length(expected)) expected <- NA_real_
  value <- c(sum(f$x > .last_transition_end(f)), .recent_conformity(f, level), expected)
  threshold <- c(rules$years, rules$conformity, level - rules$coverage_margin)
  met <- value >= threshold
  met[2] <- isTRUE(met[2])   # too few observations to check counts as not met
  failed <- which(!met); n_failed <- length(failed)
  state <- c("no_warning", "caution", "unreliable")[min(n_failed, 2) + 1]
  label <- switch(state,
    no_warning = .tr(language, "Proje\u00e7\u00e3o sem sinais de alerta", "Projection with no warning signs"),
    caution = .tr(language, "Proje\u00e7\u00e3o a usar com cautela", "Projection to be used with caution"),
    unreliable = .tr(language, "Proje\u00e7\u00e3o n\u00e3o confi\u00e1vel", "Unreliable projection"))
  reasons <- c(
    sprintf(.tr(language, "%d ano(s) observado(s) no \u00faltimo regime (m\u00ednimo: %d)",
                "%d year(s) observed in the last regime (minimum: %d)"), as.integer(value[1]), as.integer(rules$years)),
    if (is.na(value[2])) .tr(language, "s\u00e9rie curta demais para conferir os \u00faltimos anos",
                             "series too short to check the last years") else
      sprintf(.tr(language, "o modelo ajustado sem os \u00faltimos %d anos acertou %d deles",
                  "the model fitted without the last %d years covered %d of them"),
              rules$held_out, as.integer(round(value[2] * rules$held_out))),
    sprintf(.tr(language, "cobertura esperada de %.0f%%, para %.0f%% nominais",
                "expected coverage of %.0f%%, for a nominal %.0f%%"), 100 * value[3], 100 * level))
  list(level = state, label = label,
       message = paste0(label, if (n_failed) paste0(": ", paste(reasons[failed], collapse = "; ")), "."),
       criteria = data.frame(criterion = c("last_regime_years", "recent_conformity", "expected_coverage"),
                             value = value, threshold = threshold, met = met))
}

# ---- Plot ---------------------------------------------------------------------

.series_forecast_plot <- function(fit, out, language = "pt") {
  if (!nrow(out$projection)) return(.series_fit_plot(fit, language))
  last <- max(fit$fitted$year); end <- max(out$projection$year)
  p <- .series_fit_plot(fit, language, xlim = c(min(fit$fitted$year), end))
  colour <- .series_identity(fit)$colour
  curve <- .series_curve(fit$fit, end); curve <- curve[curve$year >= last, ]
  p + ggplot2::annotate("rect", xmin = last, xmax = end, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = .07) +
    ggplot2::geom_ribbon(data = out$projection, ggplot2::aes(year, ymin = lower, ymax = upper),
                         fill = colour, alpha = .22) +
    ggplot2::geom_line(data = curve, ggplot2::aes(year, fitted), colour = colour, linetype = "42", linewidth = 1.1) +
    ggplot2::geom_point(data = out$projection, ggplot2::aes(year, prediction), colour = colour, size = 1.8) +
    ggplot2::labs(caption = paste(strwrap(c(.tr(language,
      paste0("\u00c1rea sombreada: proje\u00e7\u00e3o. Faixa: intervalo preditivo condicional de ", 100 * out$level,
             "%; n\u00e3o inclui a incerteza das transi\u00e7\u00f5es nem da escolha do modelo."),
      paste0("Shaded area: projection. Ribbon: ", 100 * out$level,
             "% conditional prediction interval; excludes transition and model-selection uncertainty.")),
      out$reliability$message), 95), collapse = "\n"))
}

#' Check the validity of a fitted regime model
#'
#' Reviews a fitted regime model before its change points, durations and slopes
#' are interpreted. The model describes the series as linear regimes joined by
#' transitions, so its results are meaningful only when the regimes are close to
#' linear, the transitions are separate and the residuals behave well.
#' @param fit A `biomastats_series_fit` object from [series_fit_regime()].
#' @param alpha Significance level of the tests.
#' @param simulations Number of simulated series for the reference distribution
#'   of the tests.
#' @param min_years Smallest number of years inside a regime for testing its
#'   linearity.
#' @param max_rho Residual correlation above which a series without supported
#'   changes is considered inconclusive.
#' @param seed Reproducibility seed; the session generator is not changed.
#' @param language Language of the message; defaults to the fit language.
#' @details Criteria:
#'
#' - `linear_regimes`: no regime shows curvature. A parabola confined to each
#'   regime is added to the model and its F statistic is tested (Holm-adjusted);
#' - `separate_changes`: the transition bands neither overlap nor exceed the
#'   series. `observed` is the shortest interval, in years, between neighbouring
#'   bands or between a band and the ends of the series; it is negative when they
#'   overlap. For abrupt changes the band is the change point itself;
#' - `residuals`: once the first-order correlation is removed, the residuals show
#'   neither remaining correlation (Ljung-Box) nor a variance that changes with
#'   time or with the fitted area (Holm-adjusted);
#' - `autocorrelation`: the estimated correlation does not exceed `max_rho`, or the
#'   detection test supports the changes even so. Otherwise changes and errors
#'   cannot be told apart, and the absence of changes is not a finding;
#' - `outliers`: no year departs from the others. The largest residual, in robust
#'   standard deviations, is compared with its simulated distribution;
#' - `informative_years`: the most frequent value (usually zero) covers at most
#'   half of the years;
#' - `number_of_changes`: the model has the number of transitions supported by the
#'   detection test of [series_fit_regime()];
#' - `distinct_changes`: the bootstrap interval of every slope change excludes
#'   zero.
#'
#' The reference distributions are simulated with the estimated first-order
#' correlation. Correlated residuals are therefore modelled and are not, by
#' themselves, a reason to reject a fit: adding transitions until the residuals
#' look independent would create changes that do not exist.
#'
#' The fit is `"not_valid"` when `linear_regimes`, `autocorrelation` or
#' `informative_years` fails, `"caution"` when another criterion fails and
#' `"valid"` otherwise. Short regimes have little power and are reported as not
#' tested.
#' @return A `biomastats_series_adequacy` list with `validity`, `message`,
#' `criteria`, `linearity` (test per regime), `residual_tests`, `outliers` (years
#' and standardised residuals), `series`, dictionary and metadata.
#' @seealso [series_diagnostics()] for residual plots.
#' @export
series_adequacy <- function(fit, alpha = .05, simulations = 999L, min_years = 6L, max_rho = .8, seed = 1L, language = NULL) {
  if (!inherits(fit, "biomastats_series_fit")) stop("fit deve ser retornado por series_fit_regime().")
  if (!is.numeric(alpha) || length(alpha) != 1L || alpha <= 0 || alpha >= 1) stop("alpha deve estar entre zero e um.")
  if (!is.numeric(simulations) || length(simulations) != 1L || simulations < 99) stop("simulations deve ser pelo menos 99.")
  language <- language %||% fit$language %||% "pt"
  f <- fit$fit; t <- f$x; y <- f$y; serial <- fit$autocorrelation; cp <- fit$change_points
  tests <- .with_seed(seed, .validity_tests(f, serial$rho, as.integer(simulations), min_years, alpha))
  detection <- fit$detection %||% .with_seed(seed, .detect_changes(t, y, max(3L, f$breaks), f$min_separation %||% 3, alpha, 499L,
                                                                  serial$rho_upper))
  linear <- tests$linearity$p_adjusted; linear <- linear[!is.na(linear)]
  gap <- if (f$breaks) min(c(cp$band_low, max(fit$fitted$year)) - c(min(fit$fitted$year), cp$band_high)) else NA
  known <- f$breaks > 0 && !anyNA(cp$slope_change_low)
  distinct <- if (known) sum(cp$slope_change_low > 0 | cp$slope_change_high < 0) else NA
  repeated <- max(table(y)) / length(y)
  criteria <- data.frame(
    criterion = c("linear_regimes", "separate_changes", "residuals", "autocorrelation", "outliers", "informative_years",
                  "number_of_changes", "distinct_changes"),
    observed = c(if (length(linear)) min(linear) else NA, gap, min(tests$residual$p_adjusted), serial$rho, nrow(tests$outliers),
                 1 - repeated, f$breaks, distinct),
    reference = c(alpha, 0, alpha, max_rho, 0, .5, detection$supported, f$breaks),
    met = c(if (length(linear)) all(linear > alpha) else NA, if (f$breaks) gap > 0 else TRUE, all(tests$residual$p_adjusted > alpha),
            serial$rho <= max_rho || (f$breaks > 0 && detection$supported >= f$breaks), !nrow(tests$outliers), repeated <= .5, f$breaks == detection$supported,
            if (!f$breaks) TRUE else if (known) distinct == f$breaks else NA))
  failed <- criteria$criterion[!is.na(criteria$met) & !criteria$met]
  validity <- if (!length(failed)) "valid" else if (any(c("linear_regimes", "autocorrelation", "informative_years") %in% failed)) "not_valid" else "caution"
  structure(list(validity = validity,
    message = .adequacy_message(validity, failed, f$breaks, detection$supported, tests, language),
    criteria = criteria, linearity = tests$linearity, residual_tests = tests$residual, outliers = tests$outliers, series = fit$series,
    class_dictionary = fit$class_dictionary, metadata = fit$metadata), class = "biomastats_series_adequacy")
}

#' @method print biomastats_series_adequacy
#' @export
print.biomastats_series_adequacy <- function(x, ...) {
  cat(x$message, "\n\n"); print(x$criteria, row.names = FALSE, digits = 3); invisible(x)
}

# Derivatives of the mean function with respect to centres and scales, so that a
# departure is not credited to a slightly displaced transition.
.regime_tangent <- function(f) {
  if (!f$breaks) return(NULL)
  d <- 1e-4
  step <- function(taus, scales) .regime_matrix(f$x, taus, scales, f$model)[, -(1:2), drop = FALSE]
  base <- step(f$taus, f$scales)
  out <- if (f$model == "segmented") outer(f$x, f$taus, function(a, b) as.numeric(a > b)) else
    cbind(step(f$taus + d, f$scales) - base, step(f$taus, f$scales + d) - base) / d
  matrix(out, nrow = length(f$x))
}

# Residuals with the first-order correlation removed, all with the same variance.
.whitened <- function(t, E, rho) {
  r <- rho^diff(t)
  rbind(E[1, ], (E[-1, , drop = FALSE] - r * E[-nrow(E), , drop = FALSE]) / sqrt(1 - r^2))
}

# Every statistic of the series is compared with the same statistic of series
# simulated with correlated errors and projected in the same way.
.validity_tests <- function(f, rho, simulations, min_years, alpha) {
  t <- f$x; n <- length(t); K <- f$breaks; limits <- c(min(t), f$taus, max(t))
  M <- .residual_maker(cbind(.regime_matrix(t, f$taus, f$scales, f$model), .regime_tangent(f)))
  E <- M %*% cbind(f$y, .ar1_draws(t, simulations, rho, 1))
  # an exact fit leaves only rounding errors, which are not residuals to be tested
  exact <- sum(E[, 1]^2) <= 1e-16 * sum((f$y - mean(f$y))^2)
  p_value <- function(v) if (exact) 1 else (1 + sum(v[-1] >= v[1] * (1 - 1e-9))) / (simulations + 1)
  inside <- lapply(seq_len(K + 1), function(j) t >= limits[j] & t <= limits[j + 1]); df <- sum(diag(M)) - 1
  p <- vapply(seq_len(K + 1), function(j) {
    i <- inside[[j]]
    if (sum(i) < min_years || df < 3) return(NA_real_)
    q <- as.numeric(M %*% (i * (t - limits[j]) * (limits[j + 1] - t))); size <- sum(q^2)
    if (size < 1e-8) return(NA_real_)
    g <- colSums(q * E)^2 / size
    p_value(g / ((colSums(E^2) - g) / df))
  }, 0)
  linearity <- data.frame(regime = seq_len(K + 1), start = f$origin + limits[-(K + 2)], end = f$origin + limits[-1],
                          years = vapply(inside, sum, 0L), p_value = p, p_adjusted = stats::p.adjust(p, "holm"), tested = !is.na(p))
  Z <- .whitened(t, E, rho); C <- sweep(Z, 2, colMeans(Z)); total <- colSums(C^2)
  lags <- seq_len(min(10L, floor(n / 4)))
  Q <- rowSums(vapply(lags, function(k) (colSums(C[-seq_len(k), , drop = FALSE] * C[seq_len(n - k), , drop = FALSE]) / total)^2 / (n - k),
                      numeric(ncol(Z)))) * n * (n + 2)
  fitted <- if (stats::sd(f$fitted) > 0) f$fitted else t
  spread <- apply(abs(stats::cor(abs(Z), cbind(t, fitted))), 1, max)
  p <- c(p_value(Q), p_value(spread))
  residual <- data.frame(test = c("remaining_correlation", "changing_variance"), statistic = c(Q[1], spread[1]), p_value = p,
                         p_adjusted = stats::p.adjust(p, "holm"))
  R <- abs(Z) / rep(apply(Z, 2, stats::mad), each = n); largest <- apply(R, 2, max)
  limit <- stats::quantile(largest[-1], 1 - alpha, names = FALSE); far <- if (exact) integer() else which(R[, 1] > limit)
  list(linearity = linearity, residual = residual,
       outliers = data.frame(year = f$origin + t[far], standardised = (Z[, 1] / stats::mad(Z[, 1]))[far], limit = rep(limit, length(far))))
}

.adequacy_message <- function(validity, failed, breaks, supported, tests, language) {
  years <- paste(tests$outliers$year, collapse = ", ")
  why <- c(
    linear_regimes = .tr(language, "h\u00e1 regime com curvatura", "a regime is curved"),
    separate_changes = .tr(language, "h\u00e1 transi\u00e7\u00f5es sobrepostas ou incompletas na s\u00e9rie", "transitions overlap or are incomplete within the series"),
    residuals = .tr(language, "os res\u00edduos t\u00eam depend\u00eancia remanescente ou vari\u00e2ncia n\u00e3o constante", "the residuals keep some dependence or have non-constant variance"),
    autocorrelation = .tr(language, "a autocorrela\u00e7\u00e3o \u00e9 alta demais para separar mudan\u00e7as e erros", "the serial correlation is too high to tell changes and errors apart"),
    outliers = paste0(.tr(language, "h\u00e1 valores discrepantes (", "there are outliers ("), years, ")"),
    informative_years = .tr(language, "um mesmo valor ocupa mais da metade dos anos", "a single value covers more than half of the years"),
    number_of_changes = sprintf(.tr(language, "o modelo tem %d transi\u00e7\u00e3o(\u00f5es) e o teste sustenta %d",
                                    "the model has %d transition(s) and the test supports %d"), breaks, supported),
    distinct_changes = .tr(language, "h\u00e1 mudan\u00e7a de inclina\u00e7\u00e3o indistingu\u00edvel de zero", "a slope change is indistinguishable from zero"))[failed]
  head <- switch(validity, valid = .tr(language, "Ajuste v\u00e1lido", "Valid fit"), caution = .tr(language, "Ajuste a interpretar com cautela", "Interpret the fit with caution"),
                 not_valid = .tr(language, "Ajuste n\u00e3o v\u00e1lido", "Fit not valid"))
  short <- if (any(!tests$linearity$tested)) .tr(language, " Regimes curtos n\u00e3o foram testados quanto \u00e0 linearidade.", " Short regimes were not tested for linearity.")
  paste0(head, if (length(failed)) paste0(": ", paste(why, collapse = "; ")), ".", short)
}

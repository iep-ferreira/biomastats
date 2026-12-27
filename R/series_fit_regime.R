#' Fit a continuous land-cover regime model with one or more transitions
#'
#' Fits one selected series at a time. `segmented` is a continuous broken-stick;
#' `bent_cable` is the quadratic bent-cable of Chiu and Lockhart;
#' `prob_bent_uniform` and `prob_bent_logistic` are expected bent-cables with
#' uniform (U-BC) and logistic (L-BC) random thresholds (Ferreira and Zocchi,
#' 2020). The quadratic bent-cable and U-BC are the same model: both report
#' the uniform kernel, constant between `tau - scale` and `tau + scale`.
#'
#' By default two questions are answered in sequence. First, how many changes the
#' series has, by a test that allows for serial correlation (`criterion`). Then,
#' with that number, whether the changes are abrupt or gradual, by comparing the
#' models with AICc (`model = "auto"`).
#' @param object A prepared `biomastats_time_series` object or native input.
#' @param series A single class code.
#' @param model Nature of the changes: `"auto"` (default) compares abrupt
#'   (`"segmented"`) and gradual models with the same number of transitions; naming
#'   one model fixes it.
#' @param breaks Number of transitions. `NULL` (default) selects 0 to
#'   `max_breaks` by `criterion`; zero is the linear trend. A fixed number is not
#'   replaced by the test, which is only reported.
#' @param max_breaks Largest number of transitions considered when `breaks = NULL`.
#' @param criterion How the number of transitions is chosen. `"test"` (default)
#'   uses the number supported by the detection test, which allows for serial
#'   correlation; the nature is then chosen by AICc. `"AICc"`, `"AIC"` and `"BIC"`
#'   choose number and nature together, but assume independent errors and tend to
#'   add transitions to autocorrelated series.
#' @param min_separation Minimum distance in years between transition centres.
#' @param bootstrap Number of bootstrap refits for the intervals of the change
#'   points and rates, and of simulated series for the detection test. Zero skips
#'   both.
#' @param bootstrap_type `"ar1"` (default and recommended for annual series:
#'   residual innovations with first-order serial correlation), `"residual"`
#'   (independent residuals) or `"block"` (moving blocks of residuals). The last two
#'   are kept for comparison and give narrower intervals than their nominal level
#'   when the series is autocorrelated.
#' @param rho First-order correlation of the errors, between 0 and 1. `NULL`
#'   (default) estimates it from the series; a value allows sensitivity analysis.
#' @param level Confidence level of the intervals.
#' @param kernel_quantiles Two quantiles of the random threshold that delimit a
#'   gradual transition, such as `c(.05, .95)` (default) or `c(.10, .90)`. Their
#'   distance is its duration.
#' @param seed Optional reproducibility seed.
#' @param language Plot labels, `"pt"` or `"en"`.
#' @param build_plot Return editable ggplots.
#' @return A `biomastats_series_fit` object with `model_table` (all candidates),
#' `coefficients`, `fitted`, `curve` (model evaluated on a dense interior grid,
#' without creating observations), `change_points` (centre, scale, start
#' and end of the transition as threshold quantiles, their distance `duration`,
#' `nature`, slopes before and after and slope change, with intervals; the nature
#' is `"abrupt"` when the duration is shorter than two years, which annual maps do
#' not resolve),
#' `regimes` (slope and mean rate of the fitted curve in each regime, with intervals),
#' `detection` (test of k against more changes, allowing for serial correlation),
#' `autocorrelation` (estimated correlation, its upper 80 percent limit and the
#' error standard deviation; the limit is used in the detection test and in the
#' bootstrap, which would otherwise be too optimistic),
#' `kernels` (recovered threshold density and CDF per transition),
#' `transition_bands`, `bootstrap` and `bootstrap_regimes` (replicates), dictionary, metadata, `plot`,
#' `interval_plot` and `rate_plot`. Transition bands are threshold quantiles, not
#' confidence intervals. Information criteria count coefficients, centres, scales
#' and variance. The residual variance divides by n - K - 2, the degrees of
#' freedom of the linear model for given transitions; the uncertainty of the
#' transitions enters through their re-estimation in every bootstrap series.
#' Bootstrap intervals are conditional on the model and number of transitions.
#' When transitions overlap, the slope between two centres is a coefficient and
#' not an observed rate: use `mean_rate`, the mean rate of the fitted curve.
#' Two overlapping changes of opposite sign can draw the same curve as two shorter
#' and separate ones; the separate version is then reported.
#' @export
series_fit_regime <- function(object, series,
                              model = c("auto", "segmented", "linear", "bent_cable", "prob_bent_uniform",
                                        "prob_bent_logistic"),
                              breaks = NULL, max_breaks = 3L, criterion = c("test", "AICc", "AIC", "BIC"),
                              min_separation = 3, bootstrap = 200L,
                              bootstrap_type = c("ar1", "residual", "block"), rho = NULL, level = .95,
                              kernel_quantiles = c(.05, .95), seed = NULL,
                              language = c("pt", "en"), build_plot = TRUE) {
  model <- match.arg(model); criterion <- match.arg(criterion)
  bootstrap_type <- match.arg(bootstrap_type); language <- match.arg(language)
  if (!is.numeric(bootstrap) || length(bootstrap) != 1L || bootstrap < 0) stop("bootstrap deve ser inteiro n\u00e3o negativo.")
  if (!is.numeric(level) || length(level) != 1L || level <= 0 || level >= 1) stop("level deve estar entre zero e um.")
  if (!is.numeric(kernel_quantiles) || length(kernel_quantiles) != 2L || anyNA(kernel_quantiles) || kernel_quantiles[1] <= 0 ||
      kernel_quantiles[2] >= 1 || diff(kernel_quantiles) <= 0) stop("kernel_quantiles deve conter dois quantis crescentes entre zero e um.")
  if (!is.null(rho) && (!is.numeric(rho) || length(rho) != 1L || !is.finite(rho) || rho < 0 || rho >= 1)) stop("rho deve ser NULL ou um n\u00famero de 0 a menos de 1.")
  if (!is.null(breaks) && (!is.numeric(breaks) || length(breaks) != 1L || breaks < 0)) stop("breaks deve ser NULL ou inteiro n\u00e3o negativo.")
  if (!is.numeric(max_breaks) || length(max_breaks) != 1L || max_breaks < 0) stop("max_breaks deve ser inteiro n\u00e3o negativo.")
  if (!is.numeric(min_separation) || length(min_separation) != 1L || !is.finite(min_separation) || min_separation < 0) stop("min_separation deve ser um n\u00famero n\u00e3o negativo.")
  obj <- .as_series_object(object)
  d <- .series_one(obj, series); d <- d[is.finite(d$area), ]
  if (nrow(d) < 6) stop("A s\u00e9rie precisa de pelo menos seis observa\u00e7\u00f5es completas.")
  if (stats::var(d$area) == 0) stop("A s\u00e9rie \u00e9 constante; n\u00e3o h\u00e1 modelo de mudan\u00e7a para ajustar.")

  origin <- min(d$year); t <- d$year - origin
  models <- if (model == "auto") c("segmented", "bent_cable", "prob_bent_uniform", "prob_bent_logistic") else model
  ks <- if (!is.null(breaks)) as.integer(breaks) else 0:as.integer(max_breaks)
  serial <- .series_ar1(t, d$area, rho)
  detection <- if (bootstrap > 0 || criterion == "test") .with_seed(seed, .detect_changes(t, d$area,
    as.integer(max(max_breaks, breaks)), min_separation, 1 - level, max(199L, as.integer(bootstrap)), serial$rho_upper))
  if (criterion == "test" && is.null(breaks)) ks <- if (model == "linear") 0L else detection$supported
  choice <- .select_regime(t, d$area, models, ks, if (criterion == "test") "AICc" else criterion, min_separation)
  tab <- choice$table; selected <- choice$fit; selected$origin <- origin; selected$kernel_quantiles <- kernel_quantiles

  boots <- .with_seed(seed, .bootstrap_change(t, d$area, selected, as.integer(bootstrap), bootstrap_type,
                                              min_separation, serial$rho_upper))
  out <- list(series = as.numeric(series), model = selected$model, breaks = selected$breaks,
    criterion = criterion, model_table = tab,
    coefficients = data.frame(term = names(selected$coef), estimate = as.numeric(selected$coef)),
    fitted = data.frame(year = d$year, observed = d$area, fitted = selected$fitted, residual = selected$residual),
    change_points = NULL, regimes = NULL, detection = detection, autocorrelation = serial,
    bootstrap = boots$changes, bootstrap_regimes = boots$regimes, bootstrap_type = bootstrap_type, level = level,
    class_dictionary = obj$class_dictionary, metadata = obj$metadata, fit = selected,
    language = language, plot = NULL, interval_plot = NULL, rate_plot = NULL)
  out$change_points <- .change_table(selected, boots, level)
  out$regimes <- .regime_table(selected, boots, level)
  class(out) <- "biomastats_series_fit"
  out <- .series_enrich_fit(out)
  if (isTRUE(build_plot)) {
    out$plot <- .series_fit_plot(out, language)
    out$interval_plot <- .series_interval_plot(out, language)
    out$rate_plot <- .series_rate_plot(out, language)
  }
  out
}


# ---- Continuous regime models ----------------------------------------------

# Fits every candidate and keeps the best one by the information criterion.
.select_regime <- function(t, y, models, ks, criterion, min_separation) {
  fits <- list()
  for (m in models) for (k in ks) {
    if (m == "linear" && k > 0) next
    # the quadratic bent-cable and U-BC share the mean function: fitted once
    twin <- if (m == "prob_bent_uniform" && k > 0) Filter(function(f) f$model == "bent_cable" && f$breaks == k, fits)
    f <- if (length(twin)) utils::modifyList(twin[[1]], list(model = m)) else
      .fit_regime_k(t, y, if (k == 0) "linear" else m, k, min_sep = min_separation)
    if (!is.null(f)) { f$family <- m; fits[[length(fits) + 1L]] <- f }
  }
  fits <- fits[!duplicated(vapply(fits, function(f) paste(f$model, f$breaks), ""))]
  if (!length(fits)) stop("Nenhum modelo de regime convergiu.")
  tab <- do.call(rbind, lapply(fits, function(f) data.frame(model = f$model, breaks = f$breaks,
    parameters = f$n_par, rss = f$rss, rmse = f$rmse, r_squared = f$r_squared,
    AIC = f$aic, AICc = f$aicc, BIC = f$bic, converged = f$converged)))
  best <- which.min(tab[[criterion]]); tab$selected <- seq_len(nrow(tab)) == best
  fit <- fits[[best]]; fit$min_separation <- min_separation
  list(table = tab, fit = fit)
}

.h_uniform <- function(x, tau, scale) ifelse(x < tau - scale, 0, ifelse(x > tau + scale, x - tau, (x - tau + scale)^2 / (4 * scale)))
.softplus <- function(z) ifelse(z > 30, z, log1p(exp(z)))
.h_logistic <- function(x, tau, scale) scale * .softplus((x - tau) / scale)
.regime_has_scale <- function(model) model %in% c("bent_cable", "prob_bent_uniform", "prob_bent_logistic")

.regime_matrix <- function(t, taus, scales, model) {
  X <- cbind(1, t)
  for (j in seq_along(taus)) X <- cbind(X, switch(model,
    segmented = pmax(0, t - taus[j]),
    prob_bent_logistic = .h_logistic(t, taus[j], scales[j]),
    .h_uniform(t, taus[j], scales[j])))
  colnames(X) <- c("(Intercept)", "year", if (length(taus)) paste0("change", seq_along(taus)))
  X
}

# Evaluates the model at calendar years.
.regime_design <- function(year, fit) .regime_matrix(year - fit$origin, fit$taus, fit$scales, fit$model)

# Ordered centres from unconstrained u, keeping min_sep between neighbours.
.taus_from_u <- function(u, lo, hi, sep) {
  K <- length(u); taus <- numeric(K); a <- lo
  for (j in seq_len(K)) {
    b <- hi - (K - j) * sep
    if (b <= a) return(NULL)
    taus[j] <- a + (b - a) * stats::plogis(u[j]); a <- taus[j] + sep
  }
  taus
}

.u_from_taus <- function(taus, lo, hi, sep) {
  K <- length(taus); u <- numeric(K); a <- lo
  for (j in seq_len(K)) {
    b <- hi - (K - j) * sep
    p <- min(max((taus[j] - a) / (b - a), 1e-4), 1 - 1e-4)
    u[j] <- stats::qlogis(p); a <- taus[j] + sep
  }
  u
}

.regime_finalize <- function(t, y, model, taus, scales, converged) {
  X <- .regime_matrix(t, taus, scales, model)
  z <- stats::lm.fit(X, y)
  if (z$rank < ncol(X)) return(NULL)
  # from the QR factor: crossprod(X) can be numerically singular when it is not
  XtX_inv <- chol2inv(z$qr$qr[seq_len(ncol(X)), seq_len(ncol(X)), drop = FALSE]); dimnames(XtX_inv) <- list(colnames(X), colnames(X))
  n <- length(y); K <- length(taus); rss <- sum(z$residuals^2)
  p <- ncol(X) + K + if (.regime_has_scale(model)) K else 0L
  p <- p + 1L # residual variance
  s2 <- rss / n; aic <- n * log(s2) + 2 * p
  list(model = model, breaks = K, x = t, y = y, taus = taus,
       scales = if (.regime_has_scale(model)) scales else rep(NA_real_, K),
       coef = z$coefficients, fitted = as.numeric(X %*% z$coefficients), residual = as.numeric(z$residuals),
       rss = rss, rmse = sqrt(s2), r_squared = 1 - rss / sum((y - mean(y))^2), n_par = p,
       aic = aic, aicc = if (n > p + 1) aic + 2 * p * (p + 1) / (n - p - 1) else Inf,
       bic = n * log(s2) + log(n) * p, sigma2 = rss / max(1, n - ncol(X)),
       sigma = sqrt(rss / max(1, n - ncol(X))), vcov = rss / max(1, n - ncol(X)) * XtX_inv,
       converged = converged)
}

# Profiled least squares: linear coefficients are exact given centres and scales,
# which are refined by bounded quasi-Newton with exact derivatives. The objective
# is n log(RSS / TSS), the profile likelihood, so the fit does not depend on the
# area unit.
.fit_regime_k <- function(t, y, model, K, start = NULL, min_sep = 3, edge = 2, n_starts = 30L) {
  if (model == "linear" || K == 0) return(.regime_finalize(t, y, "linear", numeric(), numeric(), TRUE))
  lo <- min(t) + edge; hi <- max(t) - edge
  if (hi - lo <= (K - 1) * min_sep) return(NULL)
  has_scale <- .regime_has_scale(model)
  srange <- c(.25, max(1, diff(range(t)) / 4))
  starts <- if (is.null(start)) .regime_starts(t, y, model, K, min_sep, lo, hi, n_starts) else list(start)
  if (!length(starts)) return(NULL)
  objective <- .regime_objective(t, y, model, K, lo, hi, min_sep)
  lower <- c(rep(-8, K), if (has_scale) rep(log(srange[1]), K))
  upper <- c(rep(8, K), if (has_scale) rep(log(srange[2]), K))
  refine <- function(s) {
    u0 <- c(.u_from_taus(s$taus, lo, hi, min_sep),
            if (has_scale) log(pmin(pmax(s$scales, srange[1]), srange[2])))
    op <- tryCatch(stats::optim(u0, objective$value, objective$gradient, method = "L-BFGS-B",
      lower = lower, upper = upper, control = list(maxit = 300)), error = function(e) NULL)
    if (is.null(op) || op$value >= 1e5) return(NULL)
    list(value = op$value, converged = op$convergence == 0, taus = .taus_from_u(op$par[seq_len(K)], lo, hi, min_sep),
         scales = if (has_scale) exp(op$par[K + seq_len(K)]) else rep(NA_real_, K))
  }
  found <- Filter(Negate(is.null), lapply(starts, refine))
  if (!length(found)) return(NULL)
  best <- found[[which.min(vapply(found, `[[`, 0, "value"))]]
  if (has_scale && K > 1 && is.null(start) && .overlap_years(best, model) > 0) {
    found <- c(found, Filter(Negate(is.null), list(refine(.separate_transitions(best, model)))))
    value <- vapply(found, `[[`, 0, "value"); overlap <- round(vapply(found, .overlap_years, 0, model))
    same <- which(value <= min(value) + 2); best <- found[[same[order(overlap[same], value[same])[1]]]]
  }
  .regime_finalize(t, y, model, best$taus, best$scales, best$converged)
}

# Two gradual changes of opposite sign that overlap draw the same curve as two
# shorter and separate ones: where both act, their curvatures cancel out. This is
# exact for the quadratic kernel and approximate for the logistic one. Only the
# separate version has slopes that are rates of the series, so it is preferred
# among fits with equivalent likelihood (deviance within 2 of the smallest).
# Overlapping transitions are kept whenever they describe the series better.
.transition_edges <- function(s, model) {
  half <- s$scales * if (model == "prob_bent_logistic") stats::qlogis(.9) else 1
  list(from = s$taus - half, to = s$taus + half, unit = half / s$scales)
}

.overlap_years <- function(s, model) {
  e <- .transition_edges(s, model); K <- length(s$taus)
  sum(pmax(0, e$to[-K] - e$from[-1]))
}

.separate_transitions <- function(s, model) {
  e <- .transition_edges(s, model)
  for (j in seq_len(length(s$taus) - 1L)) if (e$to[j] > e$from[j + 1]) {
    inner <- c(e$to[j], e$from[j + 1]); e$to[j] <- max(inner[2], e$from[j] + .5); e$from[j + 1] <- min(inner[1], e$to[j + 1] - .5)
  }
  list(taus = (e$from + e$to) / 2, scales = pmax((e$to - e$from) / 2 / e$unit, .25))
}

# Starting points: residual sum of squares of every arrangement of centres on an
# annual grid, with independent scales, keeping the best one of each region.
.regime_starts <- function(t, y, model, K, min_sep, lo, hi, n_starts, scale_grid = c(.5, 2, 5), max_sets = 2e5) {
  if (!.regime_has_scale(model)) scale_grid <- NA_real_
  n_scale <- length(scale_grid); step <- 1
  repeat {
    g <- seq(lo, hi, by = step)
    if (choose(length(g), K) * n_scale^K <= max_sets || length(g) <= K + 3) break
    step <- step * 1.2
  }
  sets <- if (K == 1) matrix(seq_along(g), 1) else utils::combn(length(g), K)
  for (j in seq_len(K - 1)) sets <- sets[, g[sets[j + 1, ]] - g[sets[j, ]] >= min_sep - 1e-9, drop = FALSE]
  if (!ncol(sets)) return(list())
  scales <- t(as.matrix(expand.grid(rep(list(seq_len(n_scale)), K))))
  Q <- qr(cbind(1, t)); ry <- qr.resid(Q, y); N <- ncol(sets)
  B <- do.call(cbind, lapply(scale_grid, function(s)
    qr.resid(Q, vapply(g, function(a) .regime_matrix(t, a, s, model)[, 3], numeric(length(t))))))
  G <- crossprod(B); h <- as.numeric(crossprod(B, ry)); d <- diag(G)
  C <- E <- NULL; value <- numeric()
  for (q in seq_len(ncol(scales))) {
    I <- sets + (scales[, q] - 1L) * length(g); dim(I) <- dim(sets)
    # Gaussian elimination of the K x K normal equations, all arrangements at once
    A <- array(0, c(N, K, K)); b <- matrix(0, N, K); reduction <- numeric(N)
    for (i in seq_len(K)) {
      b[, i] <- h[I[i, ]]
      for (j in i:K) A[, j, i] <- G[cbind(I[j, ], I[i, ])]
    }
    for (i in seq_len(K)) {
      p <- A[, i, i]; p[p <= 1e-8 * d[I[i, ]]] <- NA; reduction <- reduction + b[, i]^2 / p
      if (i < K) for (j in (i + 1):K) {
        f <- A[, j, i] / p; b[, j] <- b[, j] - f * b[, i]
        for (l in (i + 1):j) A[, j, l] <- A[, j, l] - f * A[, l, i]
      }
    }
    v <- sum(ry^2) - reduction; k <- utils::head(order(v, na.last = NA), 600)
    value <- c(value, v[k]); C <- cbind(C, sets[, k, drop = FALSE]); E <- cbind(E, matrix(scales[, q], K, length(k)))
  }
  o <- utils::head(order(value), 3000); chosen <- integer()
  while (length(o) && length(chosen) < n_starts) {
    k <- o[1]; chosen <- c(chosen, k)
    o <- o[colSums(abs(matrix(g[C[, o]], K) - g[C[, k]]) > 1.5) > 0]
  }
  lapply(chosen, function(k) list(taus = g[C[, k]], scales = scale_grid[E[, k]]))
}

# Objective and exact gradient in the unconstrained parameters. By the envelope
# property only the derivatives of the transition columns are needed.
.regime_objective <- function(t, y, model, K, lo, hi, min_sep) {
  has_scale <- .regime_has_scale(model); n <- length(y); total <- sum((y - mean(y))^2)
  last <- NULL; value <- 0; gradient <- 0
  update <- function(u) {
    if (identical(u, last)) return(invisible())
    last <<- u
    p <- stats::plogis(u[seq_len(K)]); taus <- numeric(K); D <- matrix(0, K, K); a <- lo
    for (j in seq_len(K)) {
      w <- hi - (K - j) * min_sep - a; taus[j] <- a + w * p[j]
      if (j > 1) D[j, ] <- (1 - p[j]) * D[j - 1, ]
      D[j, j] <- w * p[j] * (1 - p[j]); a <- taus[j] + min_sep
    }
    s <- if (has_scale) exp(u[K + seq_len(K)]) else rep(NA_real_, K)
    z <- stats::lm.fit(X <- .regime_matrix(t, taus, s, model), y)
    if (z$rank < ncol(X)) { value <<- 1e6; gradient <<- numeric(length(u)); return(invisible()) }
    e <- z$residuals; rss <- sum(e^2); g_tau <- g_scale <- numeric(K)
    for (j in seq_len(K)) {
      x <- t - taus[j]
      if (model == "segmented") d_tau <- -(x > 0) else if (model == "prob_bent_logistic") {
        v <- x / s[j]; P <- stats::plogis(v); d_tau <- -P; d_scale <- .softplus(v) - v * P
      } else {
        inside <- abs(x) <= s[j]; v <- x + s[j]
        d_tau <- ifelse(inside, -v / (2 * s[j]), -(x > 0))
        d_scale <- ifelse(inside, v / (2 * s[j]) - v^2 / (4 * s[j]^2), 0)
      }
      b <- z$coefficients[2 + j]; g_tau[j] <- -2 * b * sum(e * d_tau)
      if (has_scale) g_scale[j] <- -2 * b * sum(e * d_scale) * s[j]
    }
    exact <- rss / total <= 1e-15; k <- if (exact) 0 else n / rss
    value <<- n * log(max(rss / total, 1e-15))
    gradient <<- c(k * as.numeric(crossprod(D, g_tau)), if (has_scale) k * g_scale)
    invisible()
  }
  list(value = function(u) { update(u); value }, gradient = function(u) { update(u); gradient })
}

# ---- Bootstrap inference ---------------------------------------------------

# Slope coefficient and mean rate of the fitted curve in each regime.
.regime_rates <- function(fit) {
  limits <- c(min(fit$x), fit$taus, max(fit$x)); K <- fit$breaks
  f <- as.numeric(.regime_matrix(limits, fit$taus, fit$scales, fit$model) %*% fit$coef)
  data.frame(regime = seq_len(K + 1), start = limits[-(K + 2)], end = limits[-1],
             slope = unname(fit$coef[2] + c(0, cumsum(fit$coef[-(1:2)]))), mean_rate = diff(f) / diff(limits))
}

# Fits saved by releases without `kernel_quantiles` carry 10%-90% bands.
.transition_band <- function(fit) {
  if (!.regime_has_scale(fit$model)) return(cbind(fit$taus, fit$taus))
  model <- if (fit$model == "bent_cable") "prob_bent_uniform" else fit$model; q <- fit$kernel_quantiles %||% c(.1, .9)
  cbind(.threshold_quantile(q[1], fit$taus, fit$scales, model), .threshold_quantile(q[2], fit$taus, fit$scales, model))
}

.bootstrap_change <- function(t, y, fit, B, type, min_sep, rho = 0) {
  empty <- list(changes = data.frame(replicate = integer(), transition = integer(), year = numeric(), scale = numeric(),
                                     band_low = numeric(), band_high = numeric(), slope_change = numeric()),
                regimes = data.frame(replicate = integer(), regime = integer(), slope = numeric(), mean_rate = numeric()))
  if (!B) return(empty)
  n <- length(y); K <- fit$breaks
  M <- .residual_maker(.regime_matrix(t, fit$taus, fit$scales, fit$model)); e <- fit$residual - mean(fit$residual)
  errors <- if (type == "ar1") {
    s <- .ar1_sigma(fit$residual, M, t, rho)
    .ar1_draws(t, B, rho, s, fit$residual[-1] - rho * fit$residual[-n])
  } else {
    e <- e * sqrt(n / (n - K - 2)); block <- if (type == "residual") 1L else max(2L, round(n^(1 / 3)))
    replicate(B, unlist(lapply(sample.int(n - block + 1L, ceiling(n / block), replace = TRUE),
                               function(s) e[s:(s + block - 1L)]))[seq_len(n)])
  }
  start <- list(taus = fit$taus, scales = fit$scales)
  rows <- lapply(seq_len(B), function(b) {
    z <- tryCatch(.fit_regime_k(t, fit$fitted + errors[, b], fit$model, K, start = if (K) start, min_sep = min_sep),
                  error = function(err) NULL)
    if (is.null(z)) return(NULL)
    z$kernel_quantiles <- fit$kernel_quantiles; r <- .regime_rates(z); band <- .transition_band(z)
    list(changes = if (K) data.frame(replicate = b, transition = seq_len(K), year = fit$origin + z$taus, scale = z$scales,
           band_low = fit$origin + band[, 1], band_high = fit$origin + band[, 2], slope_change = unname(z$coef[-(1:2)])),
         regimes = data.frame(replicate = b, r[c("regime", "slope", "mean_rate")]))
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty)
  list(changes = if (K) do.call(rbind, lapply(rows, `[[`, "changes")) else empty$changes,
       regimes = do.call(rbind, lapply(rows, `[[`, "regimes")))
}

# Annual maps do not resolve a transition shorter than two intervals.
.shortest_transition <- 2

.threshold_quantile <- function(p, tau, scale, model) {
  if (model == "prob_bent_logistic") stats::qlogis(p, tau, scale) else tau + (2 * p - 1) * scale
}

.percentile_interval <- function(v, level, probs = c((1 - level) / 2, .5, (1 + level) / 2))
  if (sum(is.finite(v)) >= 20) stats::quantile(v, probs, na.rm = TRUE, names = FALSE) else rep(NA_real_, 3)

.change_table <- function(fit, boots, level) {
  K <- fit$breaks
  if (!K) return(data.frame())
  slopes <- .regime_rates(fit)$slope; band <- fit$origin + .transition_band(fit)
  do.call(rbind, lapply(seq_len(K), function(j) {
    b <- boots$changes[boots$changes$transition == j, ]
    q <- function(v) .percentile_interval(b[[v]], level)
    tq <- q("year"); sq <- q("scale"); lo <- q("band_low"); hi <- q("band_high"); dq <- q("slope_change")
    b$duration <- b$band_high - b$band_low; uq <- q("duration"); duration <- band[j, 2] - band[j, 1]
    data.frame(transition = j, estimate = fit$origin + fit$taus[j], conf_low = tq[1], conf_median = tq[2], conf_high = tq[3],
               scale = fit$scales[j], scale_low = sq[1], scale_high = sq[3],
               band_low = band[j, 1], band_high = band[j, 2], window_low = lo[1], window_high = hi[3],
               duration = duration, duration_low = uq[1], duration_high = uq[3], nature = if (duration < .shortest_transition) "abrupt" else "gradual",
               slope_before = slopes[j], slope_after = slopes[j + 1], slope_change = slopes[j + 1] - slopes[j],
               slope_change_low = dq[1], slope_change_high = dq[3], level = level, bootstrap_n = sum(is.finite(b$year)))
  }))
}

.regime_table <- function(fit, boots, level) {
  r <- .regime_rates(fit); r$start <- fit$origin + r$start; r$end <- fit$origin + r$end
  ci <- t(vapply(r$regime, function(j) {
    b <- boots$regimes[boots$regimes$regime == j, ]
    c(.percentile_interval(b$slope, level)[-2], .percentile_interval(b$mean_rate, level)[-2])
  }, numeric(4)))
  data.frame(r[c("regime", "start", "end", "slope")], slope_low = ci[, 1], slope_high = ci[, 2],
             mean_rate = r$mean_rate, mean_rate_low = ci[, 3], mean_rate_high = ci[, 4],
             direction = ifelse(is.na(ci[, 3]), NA_character_, ifelse(ci[, 3] > 0, "increase", ifelse(ci[, 4] < 0, "decrease", "not_significant"))),
             level = level)
}

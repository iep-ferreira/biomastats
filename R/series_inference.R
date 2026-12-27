# Shared inference helpers for the time-series module: first-order serial
# correlation, simulated errors and the test for the number of changes.

# Runs code with a fixed seed and leaves the session generator untouched.
.with_seed <- function(seed, code) {
  if (is.null(seed)) return(code)
  old <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  code
}

# ---- Serial correlation ----------------------------------------------------

# Correlation and standard deviation of first-order autoregressive errors. The
# pilot trend is the best continuous trend with up to `k_max` changes, abrupt or
# gradual: a kernel smooth or differences of the series turn a strong abrupt
# change into correlation. Residuals of a fitted trend are less correlated than
# the errors, so series are simulated from the pilot with each rho and refitted;
# the estimate is the rho whose median residual correlation equals the observed
# one. Only positive correlation is modelled. `rho_upper` is the one-sided 80%
# limit, the rho whose 20% quantile equals the observed correlation: the detection
# test uses it because an underestimated rho turns correlated errors into changes.
.series_ar1 <- function(t, y, rho = NULL, grid = .change_grid(t, 3L, 3), replicates = 100L) {
  estimated <- is.null(rho); fixed <- function(sigma) list(rho = rho %||% 0, rho_upper = rho %||% 0, sigma = sigma, residual_acf1 = NA_real_, estimated = estimated)
  if (!grid$k_max) return(fixed(stats::sd(stats::resid(stats::lm(y ~ t)))))
  pilot <- .pilot_residuals(grid, y); trend <- y - pilot$residual[, 1]; s0 <- sqrt(mean(pilot$residual^2))
  if (s0 <= 1e-10 * stats::sd(y)) return(fixed(0))
  rhos <- c(0, .2, .4, .6, .8, .95)
  table <- .with_seed(1L, do.call(rbind, lapply(rhos, function(r) {
    s <- .pilot_residuals(grid, trend + s0 * .ar1_draws(t, replicates, r, 1)); q <- stats::quantile(s$r1, c(.5, .2), names = FALSE)
    data.frame(rho = r, r1 = q[1], r1_low = q[2], ms = stats::median(s$ms) / s0^2)
  })))
  match <- function(r1) stats::approx(cummax(r1), rhos, pilot$r1, rule = 2, ties = "ordered")$y
  value <- if (estimated) match(table$r1) else rho
  list(rho = value, rho_upper = if (estimated) max(value, match(table$r1_low)) else rho,
       sigma = sqrt(pilot$ms / stats::approx(rhos, table$ms, value, rule = 2)$y), residual_acf1 = pilot$r1, estimated = estimated)
}

# Residuals of the pilot trend of each column of Y, with their lag-1 correlation
# and mean square.
.pilot_residuals <- function(grid, Y) {
  Y <- as.matrix(Y); f <- .change_grid_fit(grid, Y, grid$k_max)[[1]]
  R <- vapply(seq_len(ncol(Y)), function(j) qr.resid(qr(.change_grid_design(grid, grid$k_max, f$best[j], f$scale[j])), Y[, j]), numeric(nrow(Y)))
  i <- which(diff(grid$t) == 1); ms <- colMeans(R^2)
  list(residual = R, ms = ms, r1 = colMeans(R[i, , drop = FALSE] * R[i + 1, , drop = FALSE]) / ms)
}

# Error standard deviation from the residuals of a linear model with residual
# matrix M and errors with correlation rho; for rho = 0 it is RSS / (n - p).
.ar1_sigma <- function(residual, M, t, rho) sqrt(sum(residual^2) / sum(M * .ar1_matrix(t, rho)))

.ar1_matrix <- function(t, rho) rho^abs(outer(t, t, "-"))

# Residual-maker matrix of a design; rank-deficient columns are dropped.
.residual_maker <- function(X) { q <- qr(X); Q <- qr.Q(q)[, seq_len(q$rank), drop = FALSE]; diag(nrow(X)) - tcrossprod(Q) }

# Errors with first-order correlation rho at the years t, one series per column.
# `innovations` are resampled when given (centred and rescaled), else Gaussian.
.ar1_draws <- function(t, B, rho, sigma, innovations = NULL) {
  burn <- if (rho > 0) 50L else 0L; years <- diff(range(t)) + 1L; m <- (years + burn) * B
  v <- if (is.null(innovations)) NULL else innovations - mean(innovations)
  u <- if (is.null(v) || !any(v != 0)) stats::rnorm(m) else sample(v / sqrt(mean(v^2)), m, replace = TRUE)
  u <- matrix(u, years + burn, B)
  if (rho > 0) {
    u[-1, ] <- u[-1, ] * sqrt(1 - rho^2)
    u <- matrix(apply(u, 2, function(z) as.numeric(stats::filter(z, rho, "recursive"))), ncol = B)
  }
  sigma * u[burn + t - min(t) + 1, , drop = FALSE]
}

# ---- Number of changes -----------------------------------------------------

# Every arrangement of k continuous changes of slope on the annual grid, all
# abrupt or all gradual with the same half-width, as orthonormal combinations of
# the detrended transition columns: the residual sum of squares of all
# arrangements is then one matrix product per series.
.change_grid <- function(t, k_max, min_sep, edge = 2, scales = c(0, 2, 5)) {
  Q <- qr(cbind(1, t)); g <- seq(min(t) + edge, max(t) - edge, by = 1)
  index <- lapply(seq_len(k_max), function(k) {
    # same limit as .fit_regime_k(): a supported number of changes can always be fitted
    if (length(g) < k || length(t) < k + 5 || diff(range(t)) - 2 * edge <= (k - 1) * min_sep) return(NULL)
    I <- if (k == 1) matrix(seq_along(g), 1) else utils::combn(length(g), k)
    for (j in seq_len(k - 1)) I <- I[, g[I[j + 1, ]] - g[I[j, ]] >= min_sep - 1e-9, drop = FALSE]
    if (ncol(I)) I
  })
  index <- index[!vapply(index, is.null, NA)]
  shapes <- lapply(scales, function(s) {
    H <- qr.resid(Q, vapply(g, function(a) if (s > 0) .h_uniform(t, a, s) else pmax(0, t - a), numeric(length(t)))); G <- crossprod(H)
    list(H = H, coef = lapply(index, .orthonormal_sets, G = G))
  })
  list(t = t, qr = Q, centres = g, scales = scales, index = index, shapes = shapes, k_max = length(index))
}

# Gram-Schmidt coefficients of each set of columns, from their cross-products.
.orthonormal_sets <- function(I, G) {
  k <- nrow(I); L <- array(0, c(ncol(I), k, k))
  for (j in seq_len(k)) {
    a <- matrix(0, ncol(I), k); a[, j] <- 1
    for (i in seq_len(j - 1)) {
      p <- 0; for (m in seq_len(i)) p <- p + L[, i, m] * G[cbind(I[m, ], I[j, ])]
      a <- a - p * matrix(L[, i, ], ncol(I))
    }
    s <- 0; for (m in seq_len(j)) for (l in seq_len(j)) s <- s + a[, m] * a[, l] * G[cbind(I[m, ], I[l, ])]
    L[, j, ] <- a * ifelse(s > 1e-8 * G[cbind(I[j, ], I[j, ])], 1 / sqrt(pmax(s, 1e-300)), 0)
  }
  L
}

# Smallest residual sum of squares, with its arrangement and scale, for each k.
# Series are processed in blocks, which keeps the matrices small and is faster.
.change_grid_fit <- function(grid, Y, ks, block = 20L) {
  Y <- as.matrix(Y)
  if (ncol(Y) > block) {
    parts <- lapply(split(seq_len(ncol(Y)), (seq_len(ncol(Y)) - 1L) %/% block), function(j) .change_grid_fit(grid, Y[, j, drop = FALSE], ks, block))
    return(lapply(seq_along(ks), function(i) do.call(Map, c(list(f = c), lapply(unname(parts), `[[`, i)))))
  }
  R <- qr.resid(grid$qr, as.matrix(Y)); total <- colSums(R^2); h <- lapply(grid$shapes, function(s) crossprod(s$H, R))
  lapply(ks, function(k) {
    out <- list(rss = total, best = rep(NA_integer_, ncol(R)), scale = rep(1L, ncol(R)))
    if (k) for (q in seq_along(grid$shapes)) {
      L <- grid$shapes[[q]]$coef[[k]]; reduction <- 0
      for (j in seq_len(k)) {
        z <- 0; for (m in seq_len(j)) z <- z + L[, j, m] * h[[q]][grid$index[[k]][m, ], , drop = FALSE]
        reduction <- reduction + z^2
      }
      reduction <- t(matrix(reduction, ncol = ncol(R))); b <- max.col(reduction, ties.method = "first")
      rss <- pmax(total - reduction[cbind(seq_along(b), b)], 0); better <- is.na(out$best) | rss < out$rss
      out$rss[better] <- rss[better]; out$best[better] <- b[better]; out$scale[better] <- q
    }
    out
  })
}

.change_grid_design <- function(grid, k, best, scale = 1L) {
  X <- cbind(1, grid$t); s <- grid$scales[scale]
  if (k) for (g in grid$centres[grid$index[[k]][, best]]) X <- cbind(X, if (s > 0) .h_uniform(grid$t, g, s) else pmax(0, grid$t - g))
  X
}

# Tests k changes of slope, abrupt or gradual, against k + 1, ..., k_max. The
# position of the additional changes exists only under the alternative (Davies
# problem), so the null distribution comes from series simulated from the fit
# with k changes and errors with the estimated serial correlation, in which the
# best fit over all annual positions is searched again. The smallest p-value over
# the alternatives is calibrated in the same simulations. The number supported is
# the first k that is not rejected.
.detect_changes <- function(t, y, k_max = 3L, min_sep = 3, alpha = .05, replicates = 499L, rho = 0) {
  grid <- .change_grid(t, k_max, min_sep); K <- grid$k_max
  if (!K) return(list(table = data.frame(), supported = 0L, alpha = alpha, replicates = replicates))
  obs <- .change_grid_fit(grid, y, 0:K); rss <- vapply(obs, `[[`, 0, "rss")
  design <- function(k) .change_grid_design(grid, k, obs[[k + 1]]$best, obs[[k + 1]]$scale)
  M <- .residual_maker(design(K)); sigma <- .ar1_sigma(as.numeric(M %*% y), M, t, rho)
  tab <- NULL; supported <- K
  for (k in seq_len(K) - 1L) {
    more <- (k + 1L):K
    trend <- as.numeric(y - .residual_maker(design(k)) %*% y)
    sim <- .change_grid_fit(grid, trend + .ar1_draws(t, replicates, rho, sigma), c(k, more))
    ratio <- rbind(rss[k + 1] / pmax(rss[more + 1], 1e-15 * rss[1]),
                   vapply(sim[-1], function(z) sim[[1]]$rss / pmax(z$rss, 1e-300), numeric(replicates)))
    p <- apply(ratio, 2, function(v) rank(-v, ties.method = "max")) / (replicates + 1)
    p_min <- apply(p, 1, min); p_value <- mean(p_min <= p_min[1])
    tab <- rbind(tab, data.frame(changes = k, against = if (length(more) > 1) paste0(k + 1, "-", K) else as.character(K),
                                 best_alternative = more[which.min(p[1, ])], p_value = p_value, rejected = p_value <= alpha))
    if (p_value > alpha) { supported <- k; break }
  }
  list(table = tab, supported = supported, alpha = alpha, replicates = replicates)
}

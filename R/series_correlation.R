#' Association between land-cover series
#'
#' Measures the association between two chosen classes, or between all pairs of
#' a set of classes, with significance. With several pairs, the p-values are
#' adjusted for multiple testing. Detailed analyses can start from the returned
#' `data` table.
#'
#' With one code in `series_x` and one in `series_y`, a single pair is tested
#' and nothing is adjusted. Several pairs are tested, as one family, when:
#' * both are `NULL`: all pairs of the classes in `object`;
#' * `series_x` has two or more codes and `series_y` is `NULL`: all pairs among
#'   them;
#' * either has several codes: each `series_x` against each `series_y`, without
#'   repeated pairs.
#'
#' The adjustment only covers the pairs tested in the same call, so choose the
#' family before looking at the results. Pairs share classes, and class areas
#' sum to a constant, so the tests are dependent, often negatively. Only
#' adjustments valid under any dependence are accepted: `"holm"` (Holm, 1979)
#' controls the probability of any false positive, and `"BY"` (Benjamini and
#' Yekutieli, 2001) controls the false discovery rate. `"BH"` is not accepted
#' because it requires independent or positively dependent tests;
#' `"bonferroni"` is valid, but never more powerful than `"holm"`.
#'
#' The adjustment assumes that each p-value is valid. For Spearman and Kendall
#' it uses `p_value`, which ignores the autocorrelation of the series; prefer
#' Pearson, adjusted from `p_serial`, for inference. No adjustment removes the
#' negative association induced by class areas that sum to a constant, so the
#' coefficients remain descriptive.
#' @param object A prepared `biomastats_time_series` object or native input.
#' @param series_x,series_y Class codes: one each for a single pair, or several
#'   (or `NULL`) for a family of pairs. See Details.
#' @param transformation Association between observed `"level"`s, annual
#'   `"difference"`s, or `"detrended"` residuals of separate linear trends.
#' @param method `"pearson"`, `"spearman"` or `"kendall"`.
#' @param language Plot labels, `"pt"` or `"en"`.
#' @param build_plot Return editable ggplots.
#' @param p_adjust Adjustment for multiple testing, applied to several pairs:
#'   `"holm"` (default) or `"BY"`. See Details and [stats::p.adjust()].
#' @return A `biomastats_series_correlation` object with `data` (year and both
#'   areas), `paired` (values used in the association), `association` (one row:
#'   coefficient, `p_value`, and for Pearson `n_effective` and `p_serial`),
#'   dictionary, metadata and `plots` (`series`, `association`). `p_value`
#'   assumes independent years; `p_serial` uses the approximate AR(1) effective
#'   sample size n(1 - r_x r_y)/(1 + r_x r_y), capped at n.
#'
#'   With several pairs, `data` and `paired` have one column per class
#'   (`area_<code>`), `association` has one row per pair and the extra column
#'   `p_adjusted`, and `plots` has the coefficient `matrix`. `multiplicity`
#'   records the `method`, the adjusted column (`p_column`: `p_serial` for
#'   Pearson, `p_value` otherwise), the number of `pairs` and the number of
#'   valid tests (`n_tests`). Pairs with a constant series have no test (`NA`)
#'   and do not count.
#' @references Holm, S. (1979). A simple sequentially rejective multiple test
#'   procedure. Scandinavian Journal of Statistics, 6(2), 65-70.
#'
#'   Benjamini, Y. and Yekutieli, D. (2001). The control of the false discovery
#'   rate in multiple testing under dependency. Annals of Statistics, 29(4),
#'   1165-1188.
#' @examples
#' areas <- data.frame(year = rep(1985:2004, 3), code = rep(c(3, 15, 39), each = 20),
#'                     area = c(50 + sin(1:20), 80 - 1:20 + cos(1:20), 20 + 1:20))
#' series <- land_time_series(areas, build_plot = FALSE)
#' series_correlation(series, 39, 15, build_plot = FALSE)$association
#' all_pairs <- series_correlation(series, transformation = "difference",
#'                                 p_adjust = "BY", build_plot = FALSE)
#' all_pairs$association
#' @export
series_correlation <- function(object, series_x = NULL, series_y = NULL,
                               transformation = c("level", "difference", "detrended"),
                               method = c("pearson", "spearman", "kendall"),
                               language = c("pt", "en"), build_plot = TRUE,
                               p_adjust = c("holm", "BY")) {
  transformation <- match.arg(transformation); method <- match.arg(method)
  language <- match.arg(language)
  adjust_requested <- !missing(p_adjust)
  if (adjust_requested && !(is.character(p_adjust) && length(p_adjust) == 1L && p_adjust %in% c("holm", "BY")))
    stop("p_adjust deve ser \"holm\" ou \"BY\", v\u00e1lidos para testes dependentes, como pares que compartilham classes.")
  p_adjust <- p_adjust[1]
  obj <- .as_series_object(object)
  if (length(series_x) != 1 || length(series_y) != 1)
    return(.series_correlation_family(obj, series_x, series_y, transformation, method,
                                      language, build_plot, p_adjust))
  if (adjust_requested)
    warning("p_adjust ignorado: h\u00e1 um \u00fanico par. Informe todas as classes comparadas na mesma chamada.")
  if (identical(as.character(series_x), as.character(series_y))) stop("series_x e series_y devem ser classes distintas.")
  data <- merge(.series_one(obj, series_x), .series_one(obj, series_y), by = "year", suffixes = c("_x", "_y"))
  paired <- .series_transform(data, transformation)
  out <- list(data = data, paired = paired,
    association = cbind(data.frame(series_x = as.numeric(series_x), series_y = as.numeric(series_y),
                                   transformation = transformation),
                        .series_assoc(paired$area_x, paired$area_y, method)),
    class_dictionary = obj$class_dictionary, metadata = obj$metadata, plots = NULL)
  class(out) <- "biomastats_series_correlation"
  if (isTRUE(build_plot)) out$plots <- .series_correlation_plots(out, language)
  out
}

# Checks a table with `year` and one column per series, and transforms the series.
.series_transform <- function(data, transformation) {
  if (any(!is.finite(as.matrix(data))) || any(diff(data$year) != 1))
    stop("As s\u00e9ries devem ter anos consecutivos e completos.")
  if (nrow(data) < 6) stop("S\u00e3o necess\u00e1rios pelo menos seis pares anuais.")
  areas <- setdiff(names(data), "year")
  switch(transformation,
    level = data,
    difference = data.frame(year = data$year[-1], lapply(data[areas], diff)),
    detrended = {
      data[areas] <- lapply(data[areas], function(v) as.numeric(stats::residuals(stats::lm(v ~ data$year))))
      data
    })
}

# Pairs of a family, one row each, without self-pairs or repeated pairs.
.series_pairs <- function(available, series_x, series_y) {
  if (is.null(series_x) && is.null(series_y)) series_x <- available
  if (is.null(series_x) || (is.null(series_y) && length(series_x) < 2))
    stop("Informe series_x e series_y, duas ou mais classes em series_x, ou nenhuma das duas.")
  series_x <- unique(as.numeric(series_x)); series_y <- unique(as.numeric(series_y))
  absent <- setdiff(c(series_x, series_y), available)
  if (length(absent)) stop("S\u00e9rie n\u00e3o encontrada no objeto: ", paste(absent, collapse = ", "), ".")
  pairs <- if (!length(series_y)) {
    if (length(series_x) < 2) stop("S\u00e3o necess\u00e1rias pelo menos duas classes distintas.")
    as.data.frame(t(utils::combn(series_x, 2)))
  } else expand.grid(series_x, series_y)
  names(pairs) <- c("series_x", "series_y")
  pairs <- pairs[pairs$series_x != pairs$series_y, ]
  key <- paste(pmin(pairs$series_x, pairs$series_y), pmax(pairs$series_x, pairs$series_y))
  pairs <- pairs[!duplicated(key), ]
  if (!nrow(pairs)) stop("series_x e series_y devem ser classes distintas.")
  rownames(pairs) <- NULL
  pairs
}

# Several pairs tested as one family, with adjusted p-values.
.series_correlation_family <- function(obj, series_x, series_y, transformation, method,
                                       language, build_plot, p_adjust) {
  pairs <- .series_pairs(sort(unique(obj$data$code)), series_x, series_y)
  codes <- unique(c(pairs$series_x, pairs$series_y))
  one <- lapply(codes, function(k) .series_one(obj, k))
  data <- data.frame(one[[1]]$year, lapply(one, `[[`, "area"))
  names(data) <- c("year", paste0("area_", codes))
  paired <- .series_transform(data, transformation)
  association <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i)
    .series_assoc(paired[[paste0("area_", pairs$series_x[i])]],
                  paired[[paste0("area_", pairs$series_y[i])]], method)))
  association <- cbind(pairs, transformation = transformation, association)
  p_column <- if (method == "pearson") "p_serial" else "p_value"
  p <- association[[p_column]]
  association$p_adjusted <- stats::p.adjust(p, method = p_adjust)
  out <- list(data = data, paired = paired, association = association,
    multiplicity = list(method = p_adjust, p_column = p_column, pairs = nrow(pairs), n_tests = sum(!is.na(p))),
    class_dictionary = obj$class_dictionary, metadata = obj$metadata, plots = NULL)
  class(out) <- "biomastats_series_correlation"
  if (isTRUE(build_plot)) out$plots <- list(matrix = .series_correlation_matrix(out, language))
  out
}

# Coefficient, conventional test and, for Pearson, the AR(1) serial adjustment.
.series_assoc <- function(x, y, method) {
  n <- length(x)
  ct <- if (stats::sd(x) > 0 && stats::sd(y) > 0) suppressWarnings(stats::cor.test(x, y, method = method, exact = FALSE)) else NULL
  r <- if (is.null(ct)) NA_real_ else unname(ct$estimate)
  acf1 <- function(v) as.numeric(stats::acf(v, lag.max = 1, plot = FALSE)$acf[2])
  product <- if (method == "pearson" && is.finite(r)) acf1(x) * acf1(y) else NA_real_
  neff <- if (is.finite(product)) max(3, min(n, n * (1 - product) / (1 + product))) else NA_real_
  p_serial <- if (is.finite(neff))
    2 * stats::pt(-abs(r * sqrt((neff - 2) / max(1 - r^2, .Machine$double.eps))), df = neff - 2) else NA_real_
  data.frame(method = method, n = n, estimate = r, p_value = if (is.null(ct)) NA_real_ else ct$p.value,
             n_effective = neff, p_serial = p_serial)
}

.series_correlation_plots <- function(out, language = "pt") {
  a <- out$association
  keys <- as.character(c(a$series_x, a$series_y))
  ids <- .series_identity(out, keys, language)
  lab <- stats::setNames(ids$label, keys)
  long <- data.frame(year = rep(out$data$year, 2), area = c(out$data$area_x, out$data$area_y),
                     code = factor(rep(keys, each = nrow(out$data)), levels = keys))
  series <- ggplot2::ggplot(long, ggplot2::aes(year, area, colour = code)) +
    ggplot2::geom_line(linewidth = .9) +
    ggplot2::geom_point(shape = 21, fill = "white", size = 1.8, stroke = .8) +
    ggplot2::facet_wrap(~code, ncol = 1, scales = "free_y", labeller = ggplot2::as_labeller(lab)) +
    ggplot2::scale_colour_manual(values = stats::setNames(.series_ink(ids$colour), keys), labels = lab,
                                 name = .tr(language, "Classe", "Class")) +
    .series_theme() +
    ggplot2::labs(x = .tr(language, "Ano", "Year"), y = .series_area_label(out$metadata, language))

  coef <- .series_coef_symbol(a$method)
  tr <- .series_transformation_label(a$transformation, language)
  stat <- sprintf("%s %s = %.2f \u00b7 p = %.3g", tools::toTitleCase(a$method), coef, a$estimate, a$p_value)
  if (is.finite(a$p_serial)) stat <- paste0(stat, sprintf(.tr(language,
    " \u00b7 p serial = %.3g (n efetivo = %.1f)", " \u00b7 serial p = %.3g (effective n = %.1f)"), a$p_serial, a$n_effective))
  p <- out$paired
  association <- ggplot2::ggplot(p, ggplot2::aes(area_x, area_y)) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = "grey30", fill = "grey85",
                         linewidth = .7, linetype = "22") +
    ggplot2::geom_point(ggplot2::aes(fill = year), shape = 21, colour = "grey15", size = 2.8, stroke = .5) +
    ggplot2::scale_fill_viridis_c(name = .tr(language, "Ano", "Year")) +
    .series_theme() + ggplot2::theme(legend.key.width = ggplot2::unit(3, "lines")) +
    ggplot2::labs(x = lab[[1]], y = lab[[2]],
      subtitle = paste0(.tr(language, "Associa\u00e7\u00e3o entre ", "Association between "), tr, "\n", stat),
      caption = .tr(language,
        "p assume anos independentes; p serial corrige a autocorrela\u00e7\u00e3o AR(1) (Pearson). Reta apenas descritiva.",
        "p assumes independent years; serial p corrects AR(1) autocorrelation (Pearson). Line is descriptive only."))
  list(series = series, association = association)
}

.series_coef_symbol <- function(method) unname(c(pearson = "r", spearman = "\u03c1", kendall = "\u03c4")[method])

.series_transformation_label <- function(transformation, language) {
  switch(transformation,
    level = .tr(language, "n\u00edveis", "levels"),
    difference = .tr(language, "primeiras diferen\u00e7as", "first differences"),
    detrended = .tr(language, "res\u00edduos sem tend\u00eancia linear", "linearly detrended residuals"))
}

# Coefficients of a family; asterisks mark adjusted p < 0.05.
.series_correlation_matrix <- function(out, language = "pt") {
  a <- out$association; m <- out$multiplicity
  x <- unique(a$series_x); y <- unique(a$series_y)
  a$x <- factor(a$series_x, levels = x)
  a$y <- factor(a$series_y, levels = rev(y))
  a$label <- ifelse(is.na(a$estimate), "\u2013",
                    paste0(sprintf("%.2f", a$estimate), ifelse(!is.na(a$p_adjusted) & a$p_adjusted < .05, "*", "")))
  a$dark <- !is.na(a$estimate) & abs(a$estimate) > .6
  adjusted <- if (m$method == "holm") "Holm" else "Benjamini-Yekutieli"
  ggplot2::ggplot(a, ggplot2::aes(x, y, fill = estimate)) +
    ggplot2::geom_tile(colour = "white", linewidth = .6) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = dark), size = 3, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
    ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "grey96", high = "#2166AC", limits = c(-1, 1),
                                  na.value = "grey85", name = .series_coef_symbol(a$method[1])) +
    ggplot2::scale_y_discrete(labels = stats::setNames(.series_identity(out, y, language)$label, y)) +
    ggplot2::coord_equal() + .series_theme() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(), legend.key.width = ggplot2::unit(2.5, "lines")) +
    ggplot2::labs(x = .tr(language, "Classe (c\u00f3digo)", "Class (code)"), y = NULL,
      subtitle = paste0(.tr(language, "Associa\u00e7\u00e3o entre ", "Association between "),
                        .series_transformation_label(a$transformation[1], language)),
      caption = sprintf(.tr(language, "* p < 0,05 (%s; %d testes).", "* p < 0.05 (%s; %d tests)."),
                        adjusted, m$n_tests))
}

#' Validate the projection of land-cover regimes
#'
#' Compares projections with areas that did not take part in the fit.
#'
#' **Retrospective.** With a time series, the model is selected and fitted again
#' with the data up to each year in `origins`, and the projection is compared with
#' the following years, already observed. A single origin splits the series into a
#' fitting and an independent period.
#'
#' **Prospective.** With a projection saved from [series_forecast()] and
#' `new_data`, the projection is compared with maps published afterwards, without
#' any refit.
#'
#' The reference is persistence, that is, repeating the last observed area. A
#' `relative_mae` above 1 means that the model erred more than this reference.
#' Projections from consecutive origins share data and are not independent.
#' @param object A prepared `biomastats_time_series` object or native input
#'   (retrospective), or a `biomastats_series_forecast` object (prospective).
#' @param series A single class code (retrospective only).
#' @param new_data Areas observed after the projection, in the formats accepted by
#'   [land_time_series()] (prospective only).
#' @param origins Last years used in each fit. By default, up to the 15 most recent
#'   years with at least 20 observations.
#' @param horizon Number of years projected from each origin.
#' @param model,breaks,max_breaks,criterion,min_separation Model selection at each
#'   origin, as in [series_fit_regime()]. The default compares all models.
#' @param level,effective_df,replicates,seed Interval, as in [series_forecast()].
#' @param language Plot labels, `"pt"` or `"en"`.
#' @param build_plot Return editable ggplots.
#' @return A `biomastats_series_validation` object with `type`, `comparisons` (one
#' row per origin and year: observed and projected area, interval, `covered`,
#' `error`, `persistence_error` and `reliability`), `overall`, `by_horizon`,
#' `by_reliability`, dictionary, metadata and `plots` (`series` and `error`).
#' @seealso [series_forecast()]
#' @export
series_validate <- function(object, series = NULL, new_data = NULL, origins = NULL, horizon = 5L,
                            model = c("auto", "segmented", "linear", "bent_cable", "prob_bent_uniform",
                                      "prob_bent_logistic"),
                            breaks = NULL, max_breaks = 3L, criterion = c("AICc", "AIC", "BIC"),
                            min_separation = 3, level = .95, effective_df = TRUE, replicates = 100L,
                            seed = 1L, language = c("pt", "en"), build_plot = TRUE) {
  model <- match.arg(model); criterion <- match.arg(criterion); language <- match.arg(language)
  prospective <- inherits(object, "biomastats_series_forecast")
  if (prospective) {
    if (is.null(new_data)) stop("Informe new_data com as \u00e1reas observadas depois da proje\u00e7\u00e3o.")
    v <- .validate_prospective(object, new_data)
  } else {
    if (!is.null(new_data)) stop("new_data s\u00f3 se aplica a uma proje\u00e7\u00e3o de series_forecast().")
    if (is.null(series) || length(series) != 1L) stop("series deve ser um \u00fanico c\u00f3digo de classe.")
    if (!is.numeric(horizon) || length(horizon) != 1L || is.na(horizon) || horizon < 1)
      stop("horizon deve ser inteiro positivo.")
    .check_interval_arguments(level, effective_df, replicates)
    # The uniform bent-cable has the same mean function as the quadratic one.
    models <- if (model == "auto") c("segmented", "bent_cable", "prob_bent_logistic") else model
    ks <- if (is.null(breaks)) 0:as.integer(max_breaks) else as.integer(breaks)
    v <- .validate_retrospective(.as_series_object(object), series, origins, as.integer(horizon), models, ks, criterion,
                                 min_separation, level, effective_df, replicates, seed)
  }
  d <- v$comparisons
  by <- function(group, values, name) {
    rows <- lapply(values, function(g) if (any(group == g)) cbind(stats::setNames(data.frame(g), name), .validation_summary(d[group == g, ])))
    do.call(rbind, rows)
  }
  out <- list(type = if (prospective) "prospective" else "retrospective", series = v$series, level = v$level,
    comparisons = d, overall = .validation_summary(d), by_horizon = by(d$horizon, sort(unique(d$horizon)), "horizon"),
    by_reliability = by(d$reliability, c("no_warning", "caution", "unreliable"), "reliability"),
    observed = v$observed, class_dictionary = v$class_dictionary, metadata = v$metadata, plots = NULL)
  class(out) <- "biomastats_series_validation"
  if (isTRUE(build_plot)) out$plots <- .series_validation_plots(out, language)
  out
}

.validation_rows <- function(origin, p, observed, last, model, breaks, reliability) {
  data.frame(origin = origin, year = p$year, horizon = p$year - origin, model = model, breaks = breaks,
    observed = observed, prediction = p$prediction, lower = p$lower, upper = p$upper,
    covered = observed >= p$lower & observed <= p$upper, error = p$prediction - observed,
    persistence_error = last - observed, reliability = reliability)
}

.validation_summary <- function(d) {
  mae <- mean(abs(d$error)); reference <- mean(abs(d$persistence_error))
  data.frame(origins = length(unique(d$origin)), comparisons = nrow(d), mae = mae, rmse = sqrt(mean(d$error^2)),
             bias = mean(d$error), persistence_mae = reference,
             relative_mae = if (reference > 0) mae / reference else NA_real_, coverage = mean(d$covered))
}

.validate_retrospective <- function(obj, series, origins, horizon, models, ks, criterion, min_separation, level,
                                    effective_df, replicates, seed) {
  d <- .series_one(obj, series); d <- d[is.finite(d$area), ]; n <- nrow(d)
  if (is.null(origins)) {
    if (n < 21) stop("A s\u00e9rie precisa de pelo menos 21 observa\u00e7\u00f5es, ou informe origins.")
    origins <- utils::tail(d$year[20:(n - 1)], 15)
  }
  origins <- sort(unique(as.integer(origins)))
  if (!all(origins %in% d$year) || any(origins >= max(d$year)))
    stop("origins deve conter anos da s\u00e9rie, anteriores ao \u00faltimo.")
  if (sum(d$year <= origins[1]) < 10) stop("Cada origem precisa de pelo menos 10 observa\u00e7\u00f5es.")
  first <- min(d$year)
  rows <- lapply(origins, function(o) {
    past <- d[d$year <= o, ]; future <- d[d$year > o & d$year <= o + horizon, ]
    if (!nrow(future)) return(NULL)
    if (stats::var(past$area) == 0) return(NULL)
    f <- .select_regime(past$year - first, past$area, models, ks, criterion, min_separation)$fit
    f$origin <- first
    z <- .regime_forecast(f, future$year, level, effective_df, replicates, seed)
    .validation_rows(o, z$projection, future$area, utils::tail(past$area, 1), f$model, f$breaks, z$reliability$level)
  })
  comparisons <- do.call(rbind, rows)
  if (is.null(comparisons)) stop("Nenhuma origem p\u00f4de ser avaliada: s\u00e9rie constante ou sem anos seguintes.")
  list(comparisons = comparisons, observed = d, series = as.numeric(series), level = level,
       class_dictionary = obj$class_dictionary, metadata = obj$metadata)
}

.validate_prospective <- function(forecast, new_data) {
  if (is.null(forecast$last_observed)) stop("Proje\u00e7\u00e3o gerada por uma vers\u00e3o anterior; refa\u00e7a series_forecast().")
  obj <- .as_series_object(new_data)
  if (!identical(obj$metadata$area_unit, forecast$metadata$area_unit)) stop("new_data deve usar a mesma unidade de \u00e1rea da proje\u00e7\u00e3o.")
  if (!identical(as.numeric(obj$metadata$collection), as.numeric(forecast$metadata$collection)))
    warning("new_data vem de outra cole\u00e7\u00e3o; parte da diferen\u00e7a pode ser do reprocessamento dos mapas.", call. = FALSE)
  d <- .series_one(obj, forecast$series); d <- d[is.finite(d$area), ]
  p <- forecast$projection[forecast$projection$year %in% d$year, ]
  if (!nrow(p)) stop("new_data n\u00e3o cont\u00e9m anos da proje\u00e7\u00e3o.")
  list(comparisons = .validation_rows(forecast$last_observed$year, p, d$area[match(p$year, d$year)],
         forecast$last_observed$area, forecast$model, forecast$breaks, forecast$reliability$level),
       observed = d, series = forecast$series, level = forecast$level,
       class_dictionary = forecast$class_dictionary, metadata = forecast$metadata)
}

.series_validation_plots <- function(out, language = "pt") {
  id <- .series_identity(out, language = language); area <- .series_area_label(out$metadata, language)
  keys <- c(no_warning = .tr(language, "Sem alerta", "No warning"), caution = .tr(language, "Cautela", "Caution"),
            unreliable = .tr(language, "N\u00e3o confi\u00e1vel", "Unreliable"))
  colours <- c(no_warning = "#346675", caution = "#C98A1B", unreliable = "#9C3026")
  lines <- c(no_warning = "solid", caution = "42", unreliable = "12")
  title <- .tr(language, "Proje\u00e7\u00e3o", "Projection")
  s <- out$overall
  error <- rbind(data.frame(horizon = out$by_horizon$horizon, mae = out$by_horizon$mae, reference = "model"),
                 data.frame(horizon = out$by_horizon$horizon, mae = out$by_horizon$persistence_mae, reference = "persistence"))
  names_error <- c(model = .tr(language, "Modelo", "Model"),
                   persistence = .tr(language, "Repetir a \u00faltima \u00e1rea", "Repeat the last area"))
  list(
    series = ggplot2::ggplot(out$comparisons, ggplot2::aes(year, prediction)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, group = origin, fill = reliability), alpha = .07) +
      ggplot2::geom_line(data = out$observed, ggplot2::aes(year, area), colour = "grey55", linewidth = .5) +
      ggplot2::geom_point(data = out$observed, ggplot2::aes(year, area), shape = 21, fill = "white", colour = "grey15", size = 1.9) +
      ggplot2::geom_line(ggplot2::aes(group = origin, colour = reliability, linetype = reliability), linewidth = .8) +
      ggplot2::geom_point(ggplot2::aes(colour = reliability), size = 1) +
      ggplot2::scale_colour_manual(values = colours, labels = keys, breaks = names(keys), name = title) +
      ggplot2::scale_fill_manual(values = colours, labels = keys, breaks = names(keys), name = title) +
      ggplot2::scale_linetype_manual(values = lines, labels = keys, breaks = names(keys), name = title) +
      .series_theme() + ggplot2::labs(x = .tr(language, "Ano", "Year"), y = area,
        subtitle = sprintf(.tr(language, "%s \u00b7 %d origem(ns), %d compara\u00e7\u00f5es \u00b7 cobertura de %.0f%% (nominal: %.0f%%)",
          "%s \u00b7 %d origin(s), %d comparisons \u00b7 coverage of %.0f%% (nominal: %.0f%%)"),
          id$label, s$origins, s$comparisons, 100 * s$coverage, 100 * out$level),
        caption = .tr(language, "Pontos brancos: \u00e1rea observada. Linhas: proje\u00e7\u00f5es feitas s\u00f3 com os anos anteriores. Faixas: intervalos preditivos.",
          "White dots: observed area. Lines: projections made only with the previous years. Ribbons: prediction intervals.")),
    error = ggplot2::ggplot(error, ggplot2::aes(horizon, mae, colour = reference, linetype = reference)) +
      ggplot2::geom_line(linewidth = .9) + ggplot2::geom_point(size = 2.2) +
      ggplot2::scale_colour_manual(values = c(model = .series_ink(id$colour), persistence = "grey40"), labels = names_error, name = NULL) +
      ggplot2::scale_linetype_manual(values = c(model = "solid", persistence = "42"), labels = names_error, name = NULL) +
      ggplot2::scale_x_continuous(breaks = unique(error$horizon)) + ggplot2::expand_limits(y = 0) +
      .series_theme() + ggplot2::labs(x = .tr(language, "Anos \u00e0 frente", "Years ahead"),
        y = paste(.tr(language, "Erro absoluto m\u00e9dio \u2014", "Mean absolute error \u2014"), area), subtitle = id$label))
}

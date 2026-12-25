#' Analise de intensidade das mudancas de uso e cobertura
#'
#' Implementa a analise de intensidade de Aldwaik e Pontius (2012) sobre o
#' objeto de [load_rasters()], [load_local_rasters()] ou [load_lulc()]. Em tres
#' niveis, compara a intensidade anual observada com a que haveria se a mudanca
#' fosse uniforme: quando a paisagem mudou mais depressa (intervalo), quais
#' classes ganharam ou perderam mais do que o seu tamanho faria esperar
#' (categoria) e quais conversoes foram preferenciais ou evitadas (transicao).
#'
#' @param data Objeto de mapas com raster, time_range e collection.
#' @param years Dois ou mais anos distintos; os intervalos sao os pares de anos
#'   consecutivos e podem ter duracoes diferentes. NULL (padrao) usa todos os
#'   anos do objeto. O nivel de intervalo e a estacionariedade exigem tres anos.
#' @param gain_class,loss_class Codigos das classes em destaque no grafico
#'   `plots$focus`: de onde vieram os ganhos de `gain_class` e para onde foram
#'   as perdas de `loss_class`. NULL usa as de maior ganho e maior perda.
#' @param language Idioma dos graficos e das colunas de leitura das tabelas
#'   (`label`, `from_label`, `to_label`, `process_label`, `behaviour_label`), "pt"
#'   (padrao) ou "en". Nomes de colunas e codigos (`behaviour == "targeted"`) nao
#'   mudam com o idioma, e os nomes das classes constam sempre nos dois.
#' @param build_plot Construir os graficos ggplot2 (padrao TRUE).
#'
#' @return Lista de classe biomastats_land_intensity contendo:
#' \itemize{
#'   \item interval_level: por intervalo, area alterada, intensidade anual
#'     (`intensity`, S), referencia uniforme (`uniform`, U) e `behaviour`
#'     ("fast", "slow" ou "uniform").
#'   \item category_level: por intervalo, classe e processo ("gain" ou "loss"),
#'     area de base, intensidade, referencia (S do intervalo) e `behaviour`
#'     ("active", "dormant" ou "uniform").
#'   \item transition_level: por intervalo e par de classes, intensidade e
#'     referencia do ponto de vista do ganho do destino (`process = "gain"`) e
#'     da perda da origem (`process = "loss"`), com `behaviour` ("targeted",
#'     "avoided" ou "uniform").
#'   \item stationarity: se cada classe ou transicao ficou sempre do mesmo lado
#'     da referencia, com o numero de intervalos acima e abaixo dela.
#'   \item matrices, coverage, class_dictionary, years e metadata: matrizes de
#'     transicao de cada intervalo, cobertura da mascara comum, dicionario e
#'     proveniencia, como em [land_change()].
#'   \item plots: lista de ggplots (veja Graficos).
#' }
#' @details Intensidades em % por ano. Com \eqn{c_{ij}} a area que passou da
#'   classe i para a classe j em um intervalo de duracao d, \eqn{a_i} e
#'   \eqn{b_j} as areas inicial e final das classes, A a area total, e
#'   \eqn{G_j} e \eqn{L_i} o ganho e a perda brutos:
#'   \itemize{
#'     \item intervalo: \eqn{S = \sum_{i \ne j} c_{ij} / (A d)}, comparada com U,
#'       a media de S ponderada pela duracao dos intervalos;
#'     \item categoria: \eqn{g_j = G_j / (b_j d)} e \eqn{l_i = L_i / (a_i d)},
#'       comparadas com S;
#'     \item transicao, dado o ganho de j: \eqn{r_{ij} = c_{ij} / (a_i d)},
#'       comparada com \eqn{w_j = G_j / ((A - a_j) d)};
#'     \item transicao, dada a perda de i: \eqn{q_{ij} = c_{ij} / (b_j d)},
#'       comparada com \eqn{v_i = L_i / ((A - b_i) d)}.
#'   }
#'   `ratio` e intensidade/referencia. `uniform_ha` e a area que a referencia
#'   uniforme atribuiria a linha e `deviation_ha` e a diferenca entre a area
#'   observada e essa; os desvios somam zero em cada conjunto comparado.
#'
#'   Nas tres tabelas, `tolerated_error_percent` e a menor porcentagem de area mal
#'   classificada que bastaria para anular o desvio (Aldwaik e Pontius 2013):
#'   quanto maior, mais forte a evidencia. Com u a referencia, o erro minimo e
#'   \eqn{E = |desvio| / (1 - u d / 100)}. Acima da referencia, trata-se de
#'   inclusao indevida, em % da area mapeada da classe; abaixo dela, de omissao, em
#'   % da area que a classe teria com o erro corrigido. A classe e a da base da
#'   intensidade: na categoria, a que ganha (mapa final) ou a que perde (mapa
#'   inicial); na transicao dado o ganho, a de origem (mapa inicial); dada a perda,
#'   a de destino (mapa final). No intervalo, e a mudanca indevida ou omitida, em %
#'   da area total; se maior que a area sem mudanca, nenhuma omissao o explicaria.
#'
#'   A referencia uniforme e um termo de comparacao, nao uma previsao nem um
#'   teste estatistico: "targeted" descreve um padrao observado, nao uma causa.
#'   O erro tolerado e hipotetico: a funcao nao estima o erro real dos mapas nem
#'   adota um limiar. Interprete-o com os erros de inclusao e de omissao da classe
#'   em questao, e nao com a acuracia global do mapa, e considere o numero de
#'   celulas envolvido. A intensidade de ganho e limitada a 100/d % por ano, valor
#'   de toda classe ausente no inicio do intervalo.
#'
#'   Conversoes possiveis que nao ocorreram entram com area zero e sao evitadas.
#'   Uma conversao so e avaliada quando a classe que ganha (ou perde) teve ganho
#'   (ou perda) no intervalo e a outra classe tinha area; do contrario,
#'   `behaviour` e NA. A estacionariedade exige avaliacao em todos os intervalos.
#'
#'   Areas, mascara comum e verificacoes de grade sao as de [land_change()], que
#'   oferece a leitura complementar em quantidade e alocacao (Pontius e Millones
#'   2011) e as trajetorias.
#' @section Graficos:
#' \itemize{
#'   \item `interval`: linha do tempo em que a largura do retangulo e a duracao,
#'     a altura e a intensidade e a area do retangulo e a parcela alterada.
#'   \item `stationarity`: classes ao longo do tempo, coloridas pela razao entre
#'     intensidade e referencia; pontos marcam as classes estacionarias.
#'   \item `category`: intensidades de perda e ganho, espelhadas, por classe.
#'   \item `mosaic`: tamanho x intensidade; a largura e a area da classe e a area
#'     do retangulo e a mudanca anual em hectares.
#'   \item `transition`: matriz de todas as conversoes, com a area em hectares e
#'     a razao entre a intensidade e a referencia dada pelo ganho do destino. O
#'     contorno marca as conversoes preferenciais tambem pela perda da origem.
#'   \item `focus`: area observada e area sob a referencia uniforme, para os
#'     ganhos de `gain_class` e as perdas de `loss_class`.
#' }
#' Os quatro ultimos sao facetados por intervalo e ficam NULL com mais de seis
#' intervalos; os dois primeiros servem tambem a series anuais completas.
#' @references
#' Aldwaik SZ, Pontius RG (2012). Intensity analysis to unify measurements of
#' size and stationarity of land changes by interval, category, and transition.
#' Landscape and Urban Planning 106:103-114.
#' \doi{10.1016/j.landurbplan.2012.02.010}.
#'
#' Aldwaik SZ, Pontius RG (2013). Map errors that could account for deviations
#' from a uniform intensity of land change. International Journal of
#' Geographical Information Science 27:1717-1739.
#' \doi{10.1080/13658816.2013.787618}.
#'
#' Exavier R, Zeilhofer P (2020). OpenLand: Software for Quantitative Analysis
#' and Visualization of Land Use and Cover Change. The R Journal 12:359-371.
#' \doi{10.32614/RJ-2021-021}. O pacote OpenLand e a referencia usada para
#' conferir os resultados desta funcao; nenhum codigo dele foi incorporado.
#' @seealso [land_change()] para trajetorias, saldos, quantidade e alocacao.
#' @md
#' @examples
#' \dontrun{
#' intensidade <- land_intensity(mapas, years = c(1985, 2004, 2024))
#' intensidade$interval_level
#' subset(intensidade$stationarity, stationary)
#' intensidade$plots$mosaic
#' intensidade$plots$transition
#'
#' # Serie anual completa: em que anos a paisagem mudou mais depressa?
#' land_intensity(mapas)$plots$interval
#' }
#' @export
land_intensity <- function(data, years = NULL, gain_class = NULL, loss_class = NULL,
                           language = c("pt", "en"), build_plot = TRUE) {
  language <- match.arg(language)
  if (!is.logical(build_plot) || length(build_plot) != 1L || is.na(build_plot)) {
    stop("build_plot deve ser logico escalar.")
  }
  cells <- .land_change_cells(data, years, function(years, tr) {
    if (is.null(years)) years <- seq.int(tr[1], tr[2])
    if (length(years) < 2L) stop("years deve selecionar pelo menos dois anos.")
    years
  })
  years <- cells$years
  dictionary <- cells$dictionary
  for (code in list(gain_class, loss_class)) {
    if (!is.null(code) && (length(code) != 1L || !code %in% dictionary$code)) {
      stop("gain_class e loss_class devem ser o codigo de uma classe presente nos mapas.")
    }
  }
  paths <- as.data.frame(cells$values)
  names(paths) <- paste0("code_", years)
  paths$pixels <- 1
  paths$area_ha <- cells$area
  n <- length(years)
  matrices <- lapply(seq_len(n - 1L), function(i) {
    .land_change_interval(paths, years[i], years[i + 1L], dictionary, sum(cells$area), language)$matrices
  })
  names(matrices) <- paste(years[-n], years[-1], sep = "_")
  levels <- .intensity_levels(lapply(matrices, `[[`, "area_ha"), years)
  stationarity <- .intensity_stationarity(levels)
  levels <- lapply(levels, .intensity_describe, dictionary, language)
  stationarity <- .intensity_describe(stationarity, dictionary, language)
  template <- cells$template
  out <- list(years = years, class_dictionary = dictionary,
    metadata = list(schema_version = "1.0",
      package_version = as.character(utils::packageVersion("biomastats")),
      collection = cells$collection, years = years, language = language,
      crs_wkt = sf::st_crs(template)$wkt, resolution = raster::res(template),
      area_unit = "ha", intensity_unit = "% per year",
      area_method = "terra::cellSize(unit = \"ha\", mask = FALSE), as in get_area()",
      mask = "complete cases across all selected years; NA excluded; zero is a class",
      method = "Intensity Analysis, Aldwaik and Pontius (2012), doi:10.1016/j.landurbplan.2012.02.010"),
    interval_level = levels$interval, category_level = levels$category,
    transition_level = levels$transition, stationarity = stationarity,
    matrices = matrices, coverage = cells$coverage)
  out$plots <- if (build_plot) .intensity_plots(out, gain_class, loss_class, language)
  structure(out, class = c("biomastats_land_intensity", "list"))
}

# The three levels from square transition matrices (rows = initial class,
# columns = final class, same codes everywhere), one per interval of `years`.
# Everything downstream of the matrices lives here, so the equations can be
# checked against published tables without rasters.
.intensity_levels <- function(matrices, years) {
  codes <- as.numeric(rownames(matrices[[1]]))
  k <- length(codes)
  start <- years[-length(years)]; end <- years[-1]; d <- end - start
  total <- vapply(matrices, sum, numeric(1))
  change <- vapply(matrices, function(m) sum(m) - sum(diag(m)), numeric(1))
  s <- 100 * change / total / d
  u <- sum(s * d) / sum(d)
  rows <- function(area, base, uniform, d) {
    uniform <- rep_len(uniform, length(area))  # one reference per interval at the category level
    intensity <- ifelse(base > 0, 100 * area / base / d, NA_real_)
    expected <- uniform * base * d / 100
    data.frame(base_ha = base, area_ha = area, annual_area_ha = area / d, intensity = intensity,
      uniform = uniform, ratio = ifelse(uniform > 0, intensity / uniform, NA_real_),
      uniform_ha = expected, deviation_ha = area - expected)
  }
  side <- function(x, above, below, at = "uniform") {
    # Cell areas carry ~1e-8 of relative noise: equality is judged at 1e-6.
    ifelse(is.na(x$ratio), NA_character_,
      ifelse(abs(x$ratio - 1) <= 1e-6, at, ifelse(x$ratio > 1, above, below)))
  }
  # Smallest error that would bring the line to the reference (Aldwaik and Pontius
  # 2013): commission, in % of the mapped class, or omission, in % of the true one.
  tolerated <- function(x) {
    error <- abs(x$deviation_ha) / (1 - x$uniform * (x$end_year - x$start_year) / 100)
    percent <- 100 * error / (x$base_ha + ifelse(x$deviation_ha < 0, error, 0))
    ifelse(is.na(x$behaviour), NA_real_, ifelse(x$behaviour == "uniform", 0, percent))
  }
  interval <- data.frame(start_year = start, end_year = end, duration_years = d, total_ha = total,
    change_ha = change, change_percent = 100 * change / total, annual_change_ha = change / d,
    intensity = s, uniform = u, ratio = if (u > 0) s / u else NA_real_)
  interval$behaviour <- if (length(d) > 1L) side(interval, "fast", "slow") else NA_character_
  interval$tolerated_error_percent <- ifelse(is.na(interval$behaviour), NA_real_, abs(s - u) * d)
  category <- lapply(seq_along(matrices), function(t) {
    m <- matrices[[t]]
    initial <- rowSums(m); final <- colSums(m)
    one <- function(process, base) data.frame(start_year = start[t], end_year = end[t], process = process,
      code = codes, rows(unname(base - diag(m)), unname(base), s[t], d[t]))
    rbind(one("gain", final), one("loss", initial))
  })
  pair <- expand.grid(i = seq_len(k), j = seq_len(k))
  pair <- pair[pair$i != pair$j, ]
  transition <- lapply(seq_along(matrices), function(t) {
    m <- matrices[[t]]
    initial <- unname(rowSums(m)); final <- unname(colSums(m)); stay <- unname(diag(m))
    # A class covering the whole landscape leaves nothing to be converted.
    others <- function(x) ifelse(total[t] - x > 1e-9 * total[t], total[t] - x, NA_real_)
    w <- 100 * (final - stay) / others(initial) / d[t]
    v <- 100 * (initial - stay) / others(final) / d[t]
    area <- m[cbind(pair$i, pair$j)]
    one <- function(process, base, uniform) data.frame(start_year = rep(start[t], length(area)),
      end_year = rep(end[t], length(area)), process = rep(process, length(area)), from = codes[pair$i], to = codes[pair$j],
      rows(area, base, uniform, d[t]))
    rbind(one("gain", initial[pair$i], w[pair$j]), one("loss", final[pair$j], v[pair$i]))
  })
  category <- do.call(rbind, category)
  transition <- do.call(rbind, transition)
  category$behaviour <- side(category, "active", "dormant")
  transition$behaviour <- side(transition, "targeted", "avoided")
  category$tolerated_error_percent <- tolerated(category)
  transition$tolerated_error_percent <- tolerated(transition)
  rownames(interval) <- rownames(category) <- rownames(transition) <- NULL
  list(interval = interval, category = category, transition = transition)
}

# Terms of the method, shared by the tables and the plot legends.
.intensity_terms <- function(language) {
  if (language == "pt") c(gain = "ganho", loss = "perda", fast = "r\u00e1pida", slow = "lenta", active = "ativa",
    dormant = "inativa", targeted = "preferencial", avoided = "evitada", uniform = "igual \u00e0 refer\u00eancia",
    category = "categoria", transition = "transi\u00e7\u00e3o")
  else c(gain = "gain", loss = "loss", fast = "fast", slow = "slow", active = "active", dormant = "dormant",
    targeted = "targeted", avoided = "avoided", uniform = "equal to the reference",
    category = "category", transition = "transition")
}

# Readable columns next to each code, in the chosen language; codes and column
# names do not change with it. Identification first, values afterwards.
.intensity_describe <- function(d, dictionary, language) {
  out <- list()
  for (column in names(d)) {
    out[[column]] <- d[[column]]
    if (column %in% c("code", "from", "to")) {
      i <- match(d[[column]], dictionary$code)
      prefix <- if (column == "code") "" else paste0(column, "_")
      out[[paste0(prefix, "label")]] <- dictionary[[if (language == "pt") "classe" else "class"]][i]
      for (field in c("classe", "class", "color")) out[[paste0(prefix, field)]] <- dictionary[[field]][i]
    }
    if (column %in% c("level", "process", "behaviour", "pattern")) {
      out[[paste0(column, "_label")]] <- unname(.intensity_terms(language)[as.character(d[[column]])])
    }
  }
  as.data.frame(out)
}

.intensity_stationarity <- function(levels) {
  n <- nrow(levels$interval)
  one <- function(d, level, above, below) {
    key <- if (level == "category") d$code else paste(d$from, d$to)
    groups <- split(d, list(factor(key, unique(key)), factor(d$process, c("gain", "loss"))))
    do.call(rbind, lapply(groups, function(g) {
      up <- sum(g$behaviour == above, na.rm = TRUE); down <- sum(g$behaviour == below, na.rm = TRUE)
      data.frame(level = level, process = g$process[1],
        code = if (level == "category") g$code[1] else NA_real_,
        from = if (level == "category") NA_real_ else g$from[1],
        to = if (level == "category") NA_real_ else g$to[1],
        intervals = n, evaluated = sum(!is.na(g$behaviour)), above = up, below = down,
        stationary = if (n > 1L) max(up, down) == n else NA,
        pattern = if (n > 1L && up == n) above else if (n > 1L && down == n) below else NA_character_)
    }))
  }
  out <- rbind(one(levels$category, "category", "active", "dormant"),
               one(levels$transition, "transition", "targeted", "avoided"))
  rownames(out) <- NULL
  out
}

# ---- Plots -------------------------------------------------------------------

.intensity_colours <- c(above = "#9C3026", below = "#2A7F8A", at = "#8A8F86")

# log2(intensity / uniform), limited to +-3 (eight times above or below);
# conversions that did not happen sit at the lower limit.
.intensity_ratio_scale <- function(language) {
  ggplot2::scale_fill_gradient2(low = "#1F6670", mid = "#EFE6CF", high = "#9C3026", midpoint = 0,
    limits = c(-3, 3), breaks = -3:3, na.value = "transparent",
    labels = c("\u2264 1/8", "1/4", "1/2", "1", "2", "4", "\u2265 8"),
    name = .tr(language, "Intensidade / refer\u00eancia uniforme", "Intensity / uniform reference"),
    guide = ggplot2::guide_colourbar(barwidth = ggplot2::unit(14, "lines"),
      barheight = ggplot2::unit(.6, "lines"), title.position = "top"))
}

# Legend entries: the terms of the tables, capitalised; `side` adds which side of
# the reference the first (above) and the second (below) stand for.
.intensity_keys <- function(codes, language, side = FALSE) {
  text <- .intensity_terms(language)[codes]
  text <- paste0(toupper(substr(text, 1, 1)), substring(text, 2))
  if (side) text[1:2] <- paste0(text[1:2], c(.tr(language, " (acima da refer\u00eancia)", " (above the reference)"),
                                              .tr(language, " (abaixo da refer\u00eancia)", " (below the reference)")))
  stats::setNames(text, codes)
}

.intensity_plots <- function(out, gain_class, loss_class, language) {
  few <- nrow(out$interval_level) <= 6L
  list(interval = .intensity_interval_plot(out, language),
    stationarity = .intensity_stationarity_plot(out, language),
    category = if (few) .intensity_category_plot(out, language),
    mosaic = if (few) .intensity_mosaic_plot(out, language),
    transition = if (few) .intensity_transition_plot(out, language),
    focus = if (few) .intensity_focus_plot(out, gain_class, loss_class, language))
}

.intensity_labels <- function(out, language, width = 28) {
  d <- out$class_dictionary
  text <- paste(d$code, if (language == "pt") d$classe else d$class)
  stats::setNames(vapply(text, function(x) paste(strwrap(x, width), collapse = "\n"), character(1)),
                  as.character(d$code))
}

.intensity_period <- function(d) {
  label <- paste(d$start_year, d$end_year, sep = "\u2013")
  factor(label, levels = unique(label[order(d$start_year)]))
}

.intensity_unit <- function(language, pt = "% da \u00e1rea da classe por ano", en = "% of the class area per year") {
  paste0(.tr(language, "Intensidade (", "Intensity ("), .tr(language, pt, en), ")")
}

.intensity_interval_plot <- function(out, language) {
  d <- out$interval_level
  keys <- .intensity_keys(c("fast", "slow", "uniform"), language, side = TRUE)
  d$key <- factor(ifelse(is.na(d$behaviour), "uniform", d$behaviour), levels = names(keys))
  p <- ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = start_year, xmax = end_year, ymin = 0, ymax = intensity, fill = key),
                       colour = "white", linewidth = .4) +
    ggplot2::geom_hline(yintercept = d$uniform[1], linetype = "22", colour = "grey20", linewidth = .5) +
    ggplot2::scale_fill_manual(values = stats::setNames(unname(.intensity_colours), names(keys)),
                               labels = keys, name = NULL) +
    ggplot2::scale_x_continuous(breaks = if (nrow(d) <= 12L) out$years else scales::pretty_breaks(8)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .12))) +
    .series_theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank()) +
    ggplot2::labs(x = .tr(language, "Ano", "Year"),
      y = .intensity_unit(language, "% da paisagem por ano", "% of the landscape per year"),
      subtitle = paste0(.tr(language, "Linha tracejada: refer\u00eancia uniforme, ", "Dashed line: uniform reference, "),
                        .intensity_number(d$uniform[1], 2, language), .tr(language, "% por ano", "% per year")),
      caption = .tr(language, "A \u00e1rea de cada ret\u00e2ngulo \u00e9 a parcela da paisagem que mudou no intervalo.",
                    "The area of each rectangle is the share of the landscape that changed in the interval."))
  if (nrow(d) > 12L) return(p)
  d$text <- paste0(.intensity_number(d$change_ha, .intensity_digits(out), language), " ha")
  p + ggplot2::geom_text(data = d, ggplot2::aes(x = (start_year + end_year) / 2, y = intensity, label = text),
                         vjust = -.5, size = 3.4, colour = "grey20")
}

.intensity_number <- function(x, digits, language) {
  formatC(x, format = "f", digits = digits, decimal.mark = if (language == "pt") "," else ".",
          big.mark = if (language == "pt") "." else ",")
}

# Whole hectares, with decimals only for study areas under 100 ha.
.intensity_digits <- function(out) max(0, 2 - floor(log10(out$interval_level$total_ha[1])))

.intensity_process <- function(process, language) {
  factor(process, levels = c("loss", "gain"),
         labels = c(.tr(language, "Perdas", "Losses"), .tr(language, "Ganhos", "Gains")))
}

.intensity_clip <- function(ratio) pmin(pmax(log2(ratio), -3), 3)

.intensity_stationarity_plot <- function(out, language) {
  d <- out$category_level
  labels <- .intensity_labels(out, language)
  d$row <- match(d$code, rev(out$class_dictionary$code))
  d$panel <- .intensity_process(d$process, language)
  d$fill <- .intensity_clip(d$ratio)
  p <- ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = start_year, xmax = end_year, ymin = row - .45, ymax = row + .45, fill = fill),
                       colour = "white", linewidth = if (nrow(out$interval_level) > 12L) .15 else .5) +
    .intensity_ratio_scale(language)
  s <- out$stationarity
  s <- s[s$level == "category" & s$stationary %in% TRUE, , drop = FALSE]
  if (nrow(s)) {
    s$row <- match(s$code, rev(out$class_dictionary$code))
    s$panel <- .intensity_process(s$process, language)
    s$x <- max(out$years) + diff(range(out$years)) * .04
    p <- p + ggplot2::geom_point(data = s, ggplot2::aes(x = x, y = row, colour = pattern), size = 2.6) +
      ggplot2::scale_colour_manual(values = c(active = .intensity_colours[["above"]], dormant = .intensity_colours[["below"]]),
        labels = c(active = .tr(language, "sempre ativa", "always active"),
                   dormant = .tr(language, "sempre inativa", "always dormant")),
        name = .tr(language, "Estacion\u00e1ria", "Stationary"))
  }
  p + ggplot2::facet_wrap(~panel) +
    ggplot2::scale_y_continuous(breaks = seq_along(labels), labels = rev(unname(labels)),
                                expand = ggplot2::expansion(add = .2)) +
    ggplot2::scale_x_continuous(breaks = if (length(out$years) <= 7L) out$years else scales::pretty_breaks(5)) +
    .series_theme() + ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(), legend.box = "vertical") +
    ggplot2::labs(x = .tr(language, "Ano", "Year"), y = NULL,
      subtitle = .tr(language, "Vermelho: classe ativa no intervalo; azul-petr\u00f3leo: inativa; em branco: sem avalia\u00e7\u00e3o",
                     "Red: active class in the interval; teal: dormant; blank: not evaluated"))
}

.intensity_class_fill <- function(out) {
  d <- out$class_dictionary
  ggplot2::scale_fill_manual(values = stats::setNames(d$color, as.character(d$code)), guide = "none")
}

.intensity_category_plot <- function(out, language) {
  d <- out$category_level
  d <- d[!is.na(d$intensity), , drop = FALSE]
  labels <- .intensity_labels(out, language)
  d$period <- .intensity_period(d)
  d$sign <- ifelse(d$process == "gain", 1, -1)
  d$class_id <- factor(as.character(d$code), levels = rev(names(labels)))
  d$ink <- .series_ink(d$color)
  d$strength <- ifelse(d$behaviour %in% "active", "active", "dormant")
  uniform <- unique(d[c("period", "uniform", "sign")])
  sides <- data.frame(period = d$period[1], sign = c(-1, 1),
    text = c(.tr(language, "Perdas", "Losses"), .tr(language, "Ganhos", "Gains")))
  ggplot2::ggplot(d, ggplot2::aes(y = class_id)) +
    ggplot2::geom_col(ggplot2::aes(x = sign * intensity, fill = as.character(code), alpha = strength, colour = ink),
                      width = .72, linewidth = .35, orientation = "y") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey30", linewidth = .4) +
    ggplot2::geom_vline(data = uniform, ggplot2::aes(xintercept = sign * uniform), linetype = "22", colour = "grey15") +
    ggplot2::geom_text(data = sides, ggplot2::aes(x = 0, y = Inf, label = text, hjust = ifelse(sign > 0, -.15, 1.15)),
                       vjust = 1.3, size = 3.2, colour = "grey30") +
    .intensity_class_fill(out) + ggplot2::scale_colour_identity() +
    ggplot2::scale_alpha_manual(values = c(active = 1, dormant = .3), name = NULL, limits = c("active", "dormant"),
      labels = .intensity_keys(c("active", "dormant"), language, side = TRUE)) +
    ggplot2::guides(alpha = ggplot2::guide_legend(override.aes = list(fill = "grey30", colour = "grey30"))) +
    ggplot2::scale_x_continuous(labels = function(x) .intensity_axis(abs(x), language)) +
    ggplot2::scale_y_discrete(labels = labels, expand = ggplot2::expansion(add = c(.6, 1.4))) +
    ggplot2::facet_wrap(~period) + .series_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank()) +
    ggplot2::labs(x = .intensity_unit(language), y = NULL,
      subtitle = .tr(language, "Linhas tracejadas: refer\u00eancia uniforme (intensidade da paisagem no intervalo)",
                     "Dashed lines: uniform reference (landscape intensity in the interval)"))
}

.intensity_axis <- function(x, language) {
  format(x, decimal.mark = if (language == "pt") "," else ".", big.mark = if (language == "pt") "." else ",",
         scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}

.intensity_mosaic_plot <- function(out, language) {
  d <- out$category_level
  d <- d[d$base_ha > 0, , drop = FALSE]
  d$period <- .intensity_period(d)
  d$panel <- .intensity_process(d$process, language)
  # Largest classes first, in the same order in every panel.
  size <- tapply(d$base_ha, d$code, sum)
  d <- d[order(d$panel, d$start_year, -size[as.character(d$code)]), , drop = FALSE]
  group <- interaction(d$panel, d$start_year, drop = TRUE)
  d$right <- stats::ave(d$base_ha, group, FUN = cumsum)
  d$left <- d$right - d$base_ha
  d$ink <- .series_ink(d$color)
  total <- out$interval_level$total_ha[1]
  # Only the rectangles wide enough to hold their code are labelled.
  labelled <- d[d$base_ha > .035 * total, , drop = FALSE]
  # A code that would sit on the dashed line goes just above it.
  near <- labelled$uniform - labelled$intensity
  labelled$y <- ifelse(near >= 0 & near < .08 * max(d$intensity), labelled$uniform, labelled$intensity)
  uniform <- unique(d[c("period", "panel", "uniform")])
  keys <- .intensity_labels(out, language)
  dic <- out$class_dictionary
  ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = left, xmax = right, ymin = 0, ymax = intensity,
      fill = factor(code, levels = dic$code), colour = ink), linewidth = .25) +
    ggplot2::geom_hline(data = uniform, ggplot2::aes(yintercept = uniform), linetype = "22", colour = "grey15") +
    ggplot2::geom_text(data = labelled, ggplot2::aes(x = (left + right) / 2, y = y, label = code),
                       vjust = -.4, size = 3, colour = "grey20") +
    ggplot2::scale_fill_manual(values = stats::setNames(dic$color, as.character(dic$code)), labels = keys,
                               name = .tr(language, "Classe", "Class")) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = .01), breaks = scales::pretty_breaks(4),
                                labels = function(x) .intensity_axis(x, language)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .14)),
                                labels = function(x) .intensity_axis(x, language)) +
    ggplot2::facet_grid(panel ~ period) + .series_theme() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(), legend.position = "right",
                   legend.key.width = ggplot2::unit(1, "lines"), panel.spacing = ggplot2::unit(1.2, "lines"), legend.text = ggplot2::element_text(size = 8.5)) +
    ggplot2::labs(x = .tr(language, "\u00c1rea acumulada das classes (ha): inicial nas perdas, final nos ganhos",
                          "Cumulative class area (ha): initial for losses, final for gains"),
      y = .intensity_unit(language),
      subtitle = .tr(language, "Largura: tamanho da classe; altura: intensidade; \u00e1rea do ret\u00e2ngulo: mudan\u00e7a anual (ha)",
                     "Width: class size; height: intensity; rectangle area: annual change (ha)"),
      caption = .tr(language, "Linha tracejada: refer\u00eancia uniforme. Sob ela, todas as classes mudariam na mesma propor\u00e7\u00e3o.",
                    "Dashed line: uniform reference, under which every class would change in the same proportion."))
}

.intensity_transition_plot <- function(out, language) {
  key <- c("start_year", "end_year", "from", "to")
  d <- out$transition_level
  loss <- d[d$process == "loss", c(key, "behaviour")]
  d <- d[d$process == "gain" & !is.na(d$behaviour), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  both <- merge(d[c(key, "behaviour")], loss, by = key)
  both <- both[both$behaviour.x == "targeted" & both$behaviour.y %in% "targeted", , drop = FALSE]
  labels <- .intensity_labels(out, language)
  place <- function(x) {
    x$period <- .intensity_period(x)
    x$row <- factor(as.character(x$from), levels = rev(names(labels)))
    x$column <- factor(as.character(x$to), levels = names(labels))
    x
  }
  d <- place(d)
  d$fill <- ifelse(d$area_ha > 0, .intensity_clip(d$ratio), NA_real_)
  # Text: 0 for conversions that did not occur, "<1" (or "<0.1"...) for traces;
  # thousands of hectares once the numbers would no longer fit in the cells.
  thousand <- max(d$area_ha) >= 1e5
  digits <- if (thousand) 0 else .intensity_digits(out)
  area <- if (thousand) d$area_ha / 1000 else d$area_ha
  d$text <- ifelse(d$area_ha == 0, "0", ifelse(area < 10^-digits,
    paste0("<", .intensity_number(10^-digits, digits, language)), .intensity_number(area, digits, language)))
  d$ink <- ifelse(d$area_ha == 0, "grey65", ifelse(abs(d$fill) > 1.8, "white", "grey15"))
  unit <- if (thousand) .tr(language, "mil ha", "thousand ha") else "ha"
  p <- ggplot2::ggplot(d, ggplot2::aes(x = column, y = row)) +
    ggplot2::geom_tile(data = d[d$area_ha == 0, ], fill = NA, colour = "grey88", linewidth = .3, width = .94, height = .94) +
    ggplot2::geom_tile(data = d[d$area_ha > 0, ], ggplot2::aes(fill = fill), colour = "white", linewidth = .5)
  if (nrow(both)) {
    both <- place(both)
    both$period <- factor(as.character(both$period), levels = levels(d$period))
    p <- p + ggplot2::geom_tile(data = both, fill = NA, colour = "grey10", linewidth = .7, width = .9, height = .9)
  }
  p + ggplot2::geom_text(ggplot2::aes(label = text, colour = ink), size = 3) +
    ggplot2::scale_colour_identity() + .intensity_ratio_scale(language) +
    # Explicit limits: layers with part of the data would reorder the classes.
    ggplot2::scale_x_discrete(limits = names(labels)[names(labels) %in% d$to]) +
    ggplot2::scale_y_discrete(limits = rev(names(labels)[names(labels) %in% d$from]), labels = labels) +
    ggplot2::facet_wrap(~period) + .series_theme() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(), axis.line = ggplot2::element_blank()) +
    ggplot2::labs(x = .tr(language, "Classe de destino (c\u00f3digo)", "Final class (code)"),
      y = .tr(language, "Classe de origem", "Initial class"),
      subtitle = paste0(.tr(language, "Vermelho: convers\u00e3o preferencial; azul-petr\u00f3leo: evitada; n\u00fameros: \u00e1rea convertida (",
                            "Red: targeted conversion; teal: avoided; numbers: converted area ("), unit,
                        .tr(language, "); 0: n\u00e3o ocorreu", "); 0: did not occur")),
      caption = .tr(language, "Refer\u00eancia dada pelo ganho do destino. Contorno: preferencial tamb\u00e9m pela perda da origem.",
                    "Reference given the gain of the final class. Outline: also targeted given the loss of the initial class."))
}

.intensity_focus_plot <- function(out, gain_class, loss_class, language) {
  largest <- function(process) {
    d <- out$category_level[out$category_level$process == process, ]
    total <- tapply(d$area_ha, d$code, sum)
    if (max(total) > 0) as.numeric(names(total)[which.max(total)])
  }
  gain_class <- gain_class %||% largest("gain")
  loss_class <- loss_class %||% largest("loss")
  if (is.null(gain_class) || is.null(loss_class)) return(NULL)
  d <- out$transition_level
  d <- d[(d$process == "gain" & d$to == gain_class) | (d$process == "loss" & d$from == loss_class), , drop = FALSE]
  d$other <- ifelse(d$process == "gain", d$from, d$to)
  # Pairs that would round to zero hectares in every interval only add noise.
  keep <- stats::ave(pmax(d$area_ha, d$uniform_ha), d$process, d$other, FUN = function(x) max(x, 0, na.rm = TRUE))
  d <- d[!is.na(d$behaviour) & keep >= .001 * out$interval_level$total_ha[1], , drop = FALSE]
  if (!nrow(d)) return(NULL)
  labels <- .intensity_labels(out, language)
  name <- function(code) {
    out$class_dictionary[[if (language == "pt") "classe" else "class"]][match(code, out$class_dictionary$code)]
  }
  d$period <- .intensity_period(d)
  d$panel <- factor(d$process, levels = c("gain", "loss"), labels = c(
    paste0(.tr(language, "Origem dos ganhos: ", "Origin of gains: "), name(gain_class)),
    paste0(.tr(language, "Destino das perdas: ", "Destination of losses: "), name(loss_class))))
  d$class_id <- factor(as.character(d$other), levels = rev(names(labels)))
  keys <- .intensity_keys(c("targeted", "avoided", "uniform"), language)
  ggplot2::ggplot(d, ggplot2::aes(y = class_id)) +
    ggplot2::geom_segment(ggplot2::aes(x = uniform_ha, xend = area_ha, yend = class_id, colour = behaviour), linewidth = 1.1) +
    ggplot2::geom_point(ggplot2::aes(x = uniform_ha, shape = "uniform"), fill = "white", colour = "grey35", size = 2.6, stroke = .8) +
    ggplot2::geom_point(ggplot2::aes(x = area_ha, shape = "observed", colour = behaviour), size = 3) +
    ggplot2::scale_shape_manual(values = c(observed = 16, uniform = 21), name = NULL,
      labels = c(observed = .tr(language, "\u00c1rea observada", "Observed area"),
                 uniform = .tr(language, "\u00c1rea sob a refer\u00eancia uniforme", "Area under the uniform reference"))) +
    ggplot2::scale_colour_manual(values = stats::setNames(unname(.intensity_colours), names(keys)), labels = keys, name = NULL) +
    ggplot2::scale_y_discrete(labels = labels) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(4), labels = function(x) .intensity_axis(x, language)) +
    ggplot2::facet_grid(panel ~ period, scales = "free_y", space = "free_y",
                        labeller = ggplot2::labeller(panel = ggplot2::label_wrap_gen(30))) +
    .series_theme() + ggplot2::theme(legend.box = "vertical", legend.spacing.y = ggplot2::unit(0, "pt")) +
    ggplot2::labs(x = .tr(language, "\u00c1rea convertida (ha)", "Converted area (ha)"), y = NULL)
}

utils::globalVariables(c("start_year", "end_year", "intensity", "key", "fill", "pattern", "class_id", "strength",
  "ink", "text", "left", "right", "column", "uniform", "uniform_ha", "area_ha", "behaviour"))

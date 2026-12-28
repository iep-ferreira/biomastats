#!/usr/bin/env Rscript
# Valores de referencia para test-land-intensity.R, calculados com o OpenLand
# (Exavier e Zeilhofer 2020) sobre os mapas de exemplo do biomastats.
#
# Uso (na raiz do pacote): Rscript development/gerar_referencia_openland.R
# Requer OpenLand, dplyr e pkgload. O OpenLand so e necessario aqui: os testes
# leem o CSV gerado.
#
# A tabulacao cruzada tambem e do OpenLand (contingencyTable), a partir dos
# rasters; a comparacao cobre, portanto, as matrizes e as tres equacoes.

suppressPackageStartupMessages(library(OpenLand))
pkgload::load_all(".", quiet = TRUE)
e <- new.env()
load("inst/examples/mapa_exemplo.Rdata", envir = e)
years <- c(1985, 2004, 2024)
maps <- e$mapas$raster[years - e$mapas$time_range[1] + 1]
stack <- raster::stack(maps)
names(stack) <- paste0("lulc_", years)
input <- contingencyTable(input_raster = stack, pixelresolution = 30)
steps <- input$lulc_Multistep
# A legenda automatica do OpenLand 1.0.5 so lista classes que aparecem como
# origem; as que surgem na ultima data (aqui, 4, 24 e 48) ficam sem nome, e suas
# transicoes saem das somas sem aviso. A legenda abaixo tem todas as classes.
codes <- sort(unique(c(steps$From, steps$To)))
input$tb_legend <- dplyr::tibble(categoryValue = codes, categoryName = factor(as.character(codes)),
                                 color = "#000000")
gaining <- unique(steps$To[steps$From != steps$To])
losing <- unique(steps$From[steps$From != steps$To])
run <- function(n, m) suppressMessages(suppressWarnings(
  intensityAnalysis(input, category_n = as.character(n), category_m = as.character(m), area_km2 = FALSE)))
year <- function(period) as.numeric(substr(as.character(period), 1, 4))
num <- function(x) as.numeric(as.character(x))
base <- run(gaining[1], losing[1])
i <- base$interval_lvl@intervalData
g <- base$category_lvlGain@categoryData
l <- base$category_lvlLoss@categoryData
line <- function(level, start, process, from, to, intensity, uniform)
  data.frame(level = level, start_year = start, process = process, from = from, to = to,
             intensity = intensity, uniform = uniform)
ref <- rbind(
  line("interval", year(i$Period), NA, NA, NA, i$St, i$U),
  line("category", year(g$Period), "gain", num(g$To), NA, g$Gtj, g$St),
  line("category", year(l$Period), "loss", num(l$From), NA, l$Lti, l$St),
  do.call(rbind, lapply(gaining, function(n) {
    t <- run(n, losing[1])$transition_lvlGain_n@transitionData
    line("transition", year(t$Period), "gain", num(t$From), n, t$Rtin, t$Wtn)
  })),
  do.call(rbind, lapply(losing, function(m) {
    t <- run(gaining[1], m)$transition_lvlLoss_m@transitionData
    line("transition", year(t$Period), "loss", m, num(t$To), t$Qtmj, t$Vtm)
  })))
ref <- ref[order(ref$level, ref$process, ref$start_year, ref$from, ref$to), ]
dir.create("tests/testthat/fixtures", showWarnings = FALSE)
utils::write.csv(format(ref, digits = 15, trim = TRUE), "tests/testthat/fixtures/openland-reference.csv",
                 row.names = FALSE, quote = FALSE)
message(nrow(ref), " valores; OpenLand ", utils::packageVersion("OpenLand"))

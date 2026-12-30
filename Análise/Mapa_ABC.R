# Setores de coleta seletiva e Centro de Tratamento de Resíduos de Santo André,
# para a tela Mapa do app
#
# O que faz: lê os arquivos do SIGA Santo André (pasta mapa/), simplifica os
# contornos e salva em mapa_abc.rds, na pasta do projeto. Também confere se cada
# unidade do sinisa.rds cai dentro do seu município.
#
# Como rodar: rode antes Análise/Analise_Dados_SINISA.R; depois clique em Source.

# install.packages(c("sf", "jsonlite"))
library(sf)

if (basename(getwd()) == "Análise") setwd("..")

pasta_temp <- file.path(tempdir(), "siga")
unzip("mapa/SIGA_SEM_SETOR_COL_RED_SECOS.zip", exdir = pasta_temp)
setores <- st_read(list.files(pasta_temp, "[.]shp$", full.names = TRUE), quiet = TRUE,
                   options = "ENCODING=ISO-8859-1")

setores <- st_make_valid(setores) |>
  st_simplify(dTolerance = 10, preserveTopology = TRUE) |>  # 10 m
  st_transform(4326)
setores <- setores[order(setores$SETOR), c("SETOR", "DIA", "HORARIO", "BAIRROS")]
names(setores)[1:4] <- c("setor", "dia", "horario", "bairros")

# Contorno do Centro de Tratamento de Resíduos: aterro, cooperativas e entulho.
# O SIGA exporta o JSON dentro de um texto; coordenadas em SIRGAS 2000 / UTM 23S.
arquivo <- list.files("mapa", "CENTRO_TRAT.*json$", recursive = TRUE, full.names = TRUE)
stopifnot(length(arquivo) == 1)
temp <- tempfile(fileext = ".geojson")
writeLines(jsonlite::fromJSON(paste(readLines(arquivo, encoding = "UTF-8", warn = FALSE),
                                    collapse = "")), temp, useBytes = TRUE)
centro <- st_geometry(st_read(temp, quiet = TRUE))
centro <- st_transform(suppressWarnings(st_set_crs(centro, 31983)), 4326)
centro_sa <- st_sf(nome = "Centro de Tratamento de Resíduos de Santo André",
                   geometry = centro)

# Conferência: unidade dentro do município
abc <- readRDS("abc.rds")
unidades <- readRDS("sinisa.rds")$unidades_ABC
pontos <- st_as_sf(unidades, coords = c("lon", "lat"), crs = 4326)
dentro <- mapply(function(i, m) {
  lengths(st_intersects(pontos[i, ], abc[abc$name_muni == m, ])) > 0
}, seq_len(nrow(pontos)), unidades$municipio)
if (!all(dentro)) {
  warning("Fora do município: ", paste(unidades$nome[!dentro], collapse = "; "))
}

saveRDS(list(setores = setores, centro_sa = centro_sa), "mapa_abc.rds")
cat(nrow(setores), "setores salvos em mapa_abc.rds;", sum(dentro), "de",
    length(dentro), "unidades dentro do município\n")

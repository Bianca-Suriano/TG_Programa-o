# Contornos dos estados e das regiões do Brasil para o mapa da tela
# "Gestão do RSU no Brasil". Fonte: IBGE, malha de 2020, pelo pacote geobr.
# Só precisa rodar de novo se o mapa mudar. Salva dados_app/brasil.rds.

# install.packages(c("geobr", "sf"))
library(geobr)
library(sf)

# Funciona a partir da pasta do projeto ou da pasta Análise
if (basename(getwd()) == "Análise") setwd("..")
if (!file.exists("app.R")) stop("Use setwd() para ir à pasta TG_Programação.")

# Simplifica o contorno (tolerância de 5 km) para o mapa carregar rápido.
# EPSG:5880 é a projeção policônica do Brasil, em metros.
simplificar <- function(malha) {
  malha |>
    st_transform(5880) |>
    st_simplify(dTolerance = 5000, preserveTopology = TRUE) |>
    st_make_valid() |>
    st_transform(4326)
}

estados <- simplificar(read_state(year = 2020, simplified = TRUE, showProgress = FALSE))
regioes <- simplificar(read_region(year = 2020, simplified = TRUE, showProgress = FALSE))
stopifnot(nrow(estados) == 27, nrow(regioes) == 5)

print(st_drop_geometry(estados))
print(st_drop_geometry(regioes))

brasil_mapa <- list(
  estados = estados[, c("abbrev_state", "name_state")],
  regioes = regioes["name_region"]
)
saveRDS(brasil_mapa, "dados_app/brasil.rds")
cat("brasil.rds:", round(file.size("dados_app/brasil.rds") / 1024), "KB\n")

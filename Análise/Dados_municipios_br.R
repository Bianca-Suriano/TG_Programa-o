#Biblioteca
# install.packages("pacman")   # só na primeira vez
pacman::p_load(sidrar, dplyr, tidyr, stringr, readr)

# Municípios Brasil e população
pop <- get_sidra(x = 4714, period = "2022", geo = "City", variable = "93")

#total de pop brasil
sum(pop$Valor)

#vazios
anyNA(pop$valor)


#salvar
if (basename(getwd()) == "Análise") setwd("..")

saveRDS(pop, file = "Dados/populacao_municipios_IBGE_2022.rds")

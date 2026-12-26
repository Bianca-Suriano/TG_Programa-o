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
setwd(r"(C:\Users\bianc\OneDrive - Universidade Federal do ABC\TG_Programação\Análise\resultados_Dados_municipios_br)")

saveRDS(pop,file ="População_por_municipios_IBGE_2022")

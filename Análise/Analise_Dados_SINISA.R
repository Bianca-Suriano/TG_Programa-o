# Análise dos dados do SINISA 2024 (resíduos sólidos)
# TG: Gerenciamento de Resíduos Sólidos Urbanos no Brasil e Potencial Teórico de
# Recuperação Energética: estudo de caso no ABC Paulista
#
# O que faz: lê as planilhas do SINISA, corrige um erro de preenchimento, calcula
# os indicadores do Brasil, das cinco regiões e dos quatro municípios, estima o
# potencial energético dos quatro municípios e salva as tabelas em
# Análise/resultados/. O sinisa.rds, que o app lê, fica na pasta dados_app/.
#
# Como rodar: abra no RStudio e clique em Source. As colunas são chamadas pelo
# código oficial do SINISA, por exemplo GTR1028 (massa de RSU coletada).

# 1. Pacotes e configuração ----------------------------------------------
# install.packages(c("readxl", "dplyr", "tidyr", "jsonlite", "sf"))
library(readxl)
library(dplyr)
library(tidyr)

# Funciona a partir da pasta do projeto ou da pasta Análise
if (basename(getwd()) == "Análise") setwd("..")
arquivo_zip <- "Dados/SINISA_RESIDUOS_planilhas_2024.zip"
if (!file.exists(arquivo_zip)) {
  stop("Não achei ", arquivo_zip, ". Use setwd() para ir à pasta TG_Programação.")
}
pasta_saida <- "Análise/resultados"
dir.create(pasta_saida, showWarnings = FALSE)

# Código do IBGE dos municípios estudados
municipios_abc <- c("3547809" = "Santo André",
                    "3548708" = "São Bernardo do Campo",
                    "3548807" = "São Caetano do Sul",
                    "3529401" = "Mauá")
regioes <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
ordem <- c("Brasil", "ABC (4 municípios)", unname(municipios_abc))

# O SINISA calcula os indicadores diários com 365 dias, embora 2024 seja bissexto
dias_ano <- 365


# 2. Leitura --------------------------------------------------------------
pasta_temp <- file.path(tempdir(), "sinisa")
unzip(arquivo_zip, exdir = pasta_temp, junkpaths = TRUE)

# Lê uma aba. Os códigos das variáveis ficam na linha 13 dos formulários e na
# linha 11 da planilha de indicadores.
ler_sinisa <- function(arquivo, aba, linha_codigos = 13, so_respondentes = TRUE) {
  dados <- read_excel(file.path(pasta_temp, arquivo), sheet = aba,
                      skip = linha_codigos - 1,
                      col_types = "text", na = c("", "null"),
                      .name_repair = "minimal")
  # tira asteriscos e espaços (inclusive o "invisível", \u00a0) dos códigos
  names(dados) <- gsub("[*[:space:]\u00a0]", "", names(dados))
  names(dados)[1:3] <- c("respondeu", "Cod_IBGE", "Nom_Mun")
  dados <- dados[, names(dados) != "" & !duplicated(names(dados))]
  dados |>
    filter(grepl("^[0-9]{7}$", Cod_IBGE), respondeu %in% c("Sim", if (!so_respondentes) "Não"))
}

todos <- ler_sinisa("SINISA_RESIDUOS_Informacoes_Formulario_Cobertura_2024.xlsx",
                    "Cobertura", so_respondentes = FALSE)  # os 5.570 municípios
cobertura <- filter(todos, respondeu == "Sim")
arquivo_manejo <- "SINISA_RESIDUOS_Informacoes_Formulario_Manejo_2024.xlsx"
manejo <- ler_sinisa(arquivo_manejo, "Manejo_Resíduos_Sólidos_Urbanos")
rotas  <- ler_sinisa(arquivo_manejo, "Manejo_Coleta_e_Destinação")
oficial <- ler_sinisa("SINISA_RESIDUOS_Indicadores_2024.xlsx",
                      "Planilha_Indicadores_municipais", linha_codigos = 11)


# 3. Base por município ---------------------------------------------------
base <- manejo |>
  transmute(
    ibge            = Cod_IBGE,
    municipio       = Nom_Mun,
    uf              = UF,
    regiao          = Nom_Região,
    populacao       = as.numeric(DFE0001),
    massa_domic     = as.numeric(GTR1025),  # t/ano
    massa_limpeza   = as.numeric(GTR1027),  # t/ano
    massa_rsu       = as.numeric(GTR1028),  # t/ano: domiciliar + limpeza urbana
    massa_recuperada = as.numeric(GTR1029), # t/ano: secos e orgânicos
    cooperativas    = as.numeric(GTR1309),
    catadores       = as.numeric(GTR1310)   # organizados em cooperativas
  ) |>
  left_join(
    cobertura |>
      transmute(ibge         = Cod_IBGE,
                pop_coleta   = as.numeric(GTR0201),  # coleta convencional
                pop_seletiva = as.numeric(GTR0205)), # coleta seletiva
    by = "ibge"
  )

# Correção: São José dos Campos (SP) perdeu a vírgula decimal. As massas somadas
# pelo SINISA são exatamente 10 vezes as obtidas das rotas do município
# (3.288.519 t em vez de 328.851,9 t).
sjc <- base$ibge == "3549904"
stopifnot(sum(sjc) == 1, base$massa_rsu[sjc] == 3288519)  # avisa se a fonte mudar
massas <- c("massa_domic", "massa_limpeza", "massa_rsu", "massa_recuperada")
nota_sjc <- data.frame(declarada_t        = base$massa_rsu[sjc],
                       total_declarado_t  = sum(base$massa_rsu, na.rm = TRUE))
base[sjc, massas] <- base[sjc, massas] / 10
nota_sjc$corrigida_t       <- base$massa_rsu[sjc]
nota_sjc$total_corrigido_t <- sum(base$massa_rsu, na.rm = TRUE)

# Outros municípios com total muito acima da soma das rotas: só listados, sem
# correção, porque o efeito no total do Brasil é desprezível.
suspeitos <- rotas |>
  group_by(ibge = Cod_IBGE) |>
  summarise(massa_rotas = sum(as.numeric(GTR1008), na.rm = TRUE)) |>
  inner_join(base, by = "ibge") |>
  mutate(razao = massa_rsu / massa_rotas) |>
  filter(massa_rotas > 0, razao > 5) |>
  select(ibge, municipio, massa_rsu, massa_rotas, razao)
nota_suspeitos <- data.frame(
  n = nrow(suspeitos),
  pct_brasil = 100 * sum(suspeitos$massa_rsu) / sum(base$massa_rsu, na.rm = TRUE)
)


# 4. Indicadores ----------------------------------------------------------
# Brasil = soma dos municípios que responderam, não estimativa para o país.
# ABC = soma dos quatro municípios. Percentuais são calculados sobre os totais,
# e não pela média dos percentuais municipais.
base_abc <- filter(base, ibge %in% names(municipios_abc))
stopifnot(nrow(base_abc) == 4)

base_recortes <- bind_rows(
  mutate(base, recorte = "Brasil"),
  mutate(base_abc, recorte = "ABC (4 municípios)"),
  mutate(base_abc, recorte = unname(municipios_abc[ibge]))
) |>
  mutate(recorte = factor(recorte, levels = ordem))

soma <- function(x) sum(x, na.rm = TRUE)

# Usada para o Brasil e o ABC e, na seção 6, para as regiões
calcular_indicadores <- function(tabela) {
  tabela |>
    group_by(recorte) |>
    summarise(
      n_municipios         = n(),
      populacao            = soma(populacao),
      massa_rsu_t_ano      = soma(massa_rsu),
      massa_kg_hab_dia     = massa_rsu_t_ano * 1000 / populacao / dias_ano,
      coleta_pct           = 100 * soma(pop_coleta) / populacao,
      seletiva_pct         = 100 * soma(pop_seletiva) / populacao,
      recuperada_t_ano     = soma(massa_recuperada),
      recuperacao_pct      = 100 * recuperada_t_ano / massa_rsu_t_ano,
      cooperativas         = soma(cooperativas),
      catadores            = soma(catadores),
      catadores_100mil_hab = 1e5 * catadores / populacao
    )
}
indicadores <- calcular_indicadores(base_recortes)


# 5. Destino da massa coletada -------------------------------------------
# Primeiro destino declarado em cada rota de coleta. O que vai para transbordo
# segue depois para outra unidade, que esta aba não informa.
agrupar_destino <- function(tipo) {
  case_when(
    tipo == "Aterro sanitário"                    ~ "Aterro sanitário",
    tipo == "Aterro controlado"                   ~ "Aterro controlado",
    tipo == "Lixão ou vazadouro"                  ~ "Lixão ou vazadouro",
    tipo == "Unidade de Transbordo"               ~ "Transbordo",
    grepl("^Unidade de triagem|compostagem", tipo) ~ "Triagem e compostagem",
    is.na(tipo)                                   ~ "Não informado",
    TRUE                                          ~ "Outros"  # entulho, podas etc.
  )
}

rotas_limpas <- rotas |>
  transmute(ibge    = Cod_IBGE,
            uf      = UF,
            regiao  = Nom_Região,
            massa   = as.numeric(GTR1008),
            destino = agrupar_destino(GTR1011))
rotas_abc <- filter(rotas_limpas, ibge %in% names(municipios_abc))

destino <- bind_rows(
  mutate(rotas_limpas, recorte = "Brasil"),
  mutate(rotas_abc, recorte = "ABC (4 municípios)"),
  mutate(rotas_abc, recorte = unname(municipios_abc[ibge]))
) |>
  mutate(recorte = factor(recorte, levels = ordem)) |>
  group_by(recorte, destino) |>
  summarise(massa_t_ano = soma(massa), .groups = "drop_last") |>
  mutate(pct = 100 * massa_t_ano / sum(massa_t_ano)) |>
  ungroup() |>
  filter(massa_t_ano > 0)

# Só disposição final (aterros e lixões): indicador da tela inicial
disposicao_final <- destino |>
  filter(destino %in% c("Aterro sanitário", "Aterro controlado",
                        "Lixão ou vazadouro")) |>
  group_by(recorte) |>
  mutate(pct = 100 * massa_t_ano / sum(massa_t_ano)) |>
  ungroup()


# 6. Regiões do Brasil ----------------------------------------------------
# Mesmas contas, agora por região. A linha "Brasil" serve de referência.
ordem_regioes <- c("Brasil", regioes)

indicadores_regioes <- bind_rows(
  mutate(base, recorte = "Brasil"),
  mutate(base, recorte = regiao)
) |>
  mutate(recorte = factor(recorte, levels = ordem_regioes)) |>
  calcular_indicadores()

# Quantos municípios responderam e quanto da população eles representam
resposta <- bind_rows(mutate(todos, recorte = "Brasil"),
                      mutate(todos, recorte = Nom_Região)) |>
  mutate(recorte = factor(recorte, levels = ordem_regioes),
         pop = as.numeric(DFE0001)) |>
  group_by(recorte) |>
  summarise(total_municipios = n(),
            resposta_pct     = 100 * mean(respondeu == "Sim"),
            resposta_pop_pct = 100 * sum(pop[respondeu == "Sim"]) / sum(pop))
indicadores_regioes <- left_join(indicadores_regioes, resposta, by = "recorte")

# O mesmo por estado, para o mapa do Brasil
municipios_uf <- todos |>
  group_by(uf = UF, regiao = Nom_Região) |>
  summarise(responderam = sum(respondeu == "Sim"),
            total       = n(),
            pct         = 100 * responderam / total,
            .groups     = "drop")
stopifnot(nrow(municipios_uf) == 27, sum(municipios_uf$total) == 5570,
          sum(municipios_uf$responderam) == nrow(base))

destino_regioes <- bind_rows(
  mutate(rotas_limpas, recorte = "Brasil"),
  mutate(rotas_limpas, recorte = regiao)
) |>
  mutate(recorte = factor(recorte, levels = ordem_regioes)) |>
  group_by(recorte, destino) |>
  summarise(massa_t_ano = soma(massa), .groups = "drop_last") |>
  mutate(pct = 100 * massa_t_ano / sum(massa_t_ano)) |>
  ungroup()

disposicao_final_regioes <- destino_regioes |>
  filter(destino %in% c("Aterro sanitário", "Aterro controlado",
                        "Lixão ou vazadouro")) |>
  group_by(recorte) |>
  mutate(pct = 100 * massa_t_ano / sum(massa_t_ano)) |>
  ungroup()

# Indicadores por estado, mostrados ao passar o mouse no mapa
disposicao_uf <- rotas_limpas |>
  filter(destino %in% c("Aterro sanitário", "Aterro controlado",
                        "Lixão ou vazadouro")) |>
  group_by(uf) |>
  summarise(aterro_sanitario_pct = 100 * soma(massa[destino == "Aterro sanitário"]) / soma(massa),
            aterro_controlado_pct = 100 * soma(massa[destino == "Aterro controlado"]) / soma(massa),
            lixao_pct = 100 * soma(massa[destino == "Lixão ou vazadouro"]) / soma(massa))

indicadores_uf <- base |>
  mutate(recorte = uf) |>
  calcular_indicadores() |>
  rename(uf = recorte) |>
  left_join(disposicao_uf, by = "uf")
stopifnot(nrow(indicadores_uf) == 27,
          abs(sum(indicadores_uf$massa_rsu_t_ano) - soma(base$massa_rsu)) < 1)

# As cinco regiões têm de somar o Brasil
so_regioes <- filter(indicadores_regioes, recorte != "Brasil")
so_brasil  <- filter(indicadores_regioes, recorte == "Brasil")
stopifnot(
  sum(so_regioes$n_municipios) == so_brasil$n_municipios,
  sum(so_regioes$populacao) == so_brasil$populacao,
  abs(sum(so_regioes$massa_rsu_t_ano) - so_brasil$massa_rsu_t_ano) < 1,
  abs(sum(destino_regioes$massa_t_ano) - 2 * sum(rotas_limpas$massa, na.rm = TRUE)) < 1
)

# Goiânia declara 3,7 kg/hab/dia e pesa muito no Centro-Oeste. Valor da região
# sem ela, para a nota da tela. O dado da fonte não foi alterado.
sem_goiania <- base |>
  filter(regiao == "Centro-Oeste", ibge != "5208707") |>
  summarise(massa_kg_hab_dia = soma(massa_rsu) * 1000 / soma(populacao) / dias_ano)
goiania <- filter(base, ibge == "5208707")
stopifnot(nrow(goiania) == 1, goiania$municipio == "Goiânia")
nota_goiania <- data.frame(
  goiania_kg       = goiania$massa_rsu * 1000 / goiania$populacao / dias_ano,
  centro_oeste_sem = sem_goiania$massa_kg_hab_dia
)


# 7. Composição gravimétrica ----------------------------------------------
# Só Santo André e São Bernardo declararam estudo próprio. São Caetano e Mauá
# recebem a média dos dois, ponderada pela massa de RSU coletada.
componentes <- c(GTR1501 = "Alimentos e verdes", GTR1502 = "Vidros",
                 GTR1503 = "Metais",             GTR1504 = "Plásticos",
                 GTR1505 = "Papéis",             GTR1506 = "Têxteis",
                 GTR1507 = "Outros")

declarada <- manejo |>
  filter(Cod_IBGE %in% c("3547809", "3548708")) |>
  select(ibge = Cod_IBGE, all_of(names(componentes))) |>
  pivot_longer(-ibge, names_to = "codigo", values_to = "pct") |>
  mutate(pct = as.numeric(pct), componente = unname(componentes[codigo])) |>
  left_join(select(base, ibge, massa_rsu), by = "ibge")

media_ponderada <- declarada |>
  group_by(componente) |>
  summarise(pct = weighted.mean(pct, massa_rsu))

composicao <- bind_rows(
  declarada |>
    transmute(municipio = unname(municipios_abc[ibge]), componente, pct,
              origem = "Declarada no SINISA"),
  crossing(municipio = c("São Caetano do Sul", "Mauá"), media_ponderada) |>
    mutate(origem = "Estimada pela média ponderada")
) |>
  mutate(municipio  = factor(municipio, levels = unname(municipios_abc)),
         componente = factor(componente, levels = unname(componentes))) |>
  arrange(municipio, componente)


# 8. Potencial energético teórico -----------------------------------------
# Segue as Equações 2 a 8 do texto (versão de 28/12/2026). É a energia bruta
# contida nos resíduos, sem eficiência de conversão nem de captura do biogás. As
# duas rotas são alternativas: não somar uma com a outra.
# Para mudar um parâmetro, altere só o valor aqui e rode o script de novo.
par <- list(
  umidade     = 0.4770,  # Drudi et al. (2019), Santo André, média
  umidade_min = 0.3450,
  umidade_max = 0.5746,
  fcm         = 1.0,     # aterro sanitário, IPCC (1996)
  codf        = 0.5,     # IPCC (2006)
  codf_1996   = 0.014 * 35 + 0.28,  # Equação 6 com T = 35 °C: 0,77
  f_ch4       = 0.5,     # fração de metano no biogás, IPCC (1996)
  pci_ch4     = 35.8,    # MJ/m³
  densidade_ch4 = 0.716, # kg/m³
  recuperado  = 0,       # t de metano captado por município: sem dados
  oxidacao    = 0.1,     # na cobertura do aterro, IPCC (2006)
  gwp_ch4     = 28       # em 100 anos, IPCC (2013)
)

# Coeficientes por fração. As que não estão aqui (vidros, metais e outros) valem
# zero nos dois modelos. Sanitários e madeira não são separados pelo SINISA.
coeficientes <- data.frame(
  componente = c("Alimentos e verdes", "Plásticos", "Papéis", "Têxteis"),
  lhv      = c(15.42, 32.68, 8.33, 21.51),  # Equação 2, MJ/kg
  cod      = c(0.15, 0, 0.40, 0.24),        # Equação 5, IPCC (2006), kg de C/kg
  cod_1996 = c(0.15, 0, 0.40, 0.40)         # IPCC (1996), só para a sensibilidade
)

calcular_lhv <- function(calor_seco, umidade) calor_seco * (1 - umidade) - 2.442 * umidade
gwh <- function(mj) mj / 3.6e6

contribuicao <- composicao |>
  mutate(componente = as.character(componente)) |>
  left_join(coeficientes, by = "componente") |>
  mutate(across(c(lhv, cod, cod_1996), \(x) coalesce(x, 0) * pct / 100))

energia_mun <- contribuicao |>
  group_by(recorte = as.character(municipio)) |>
  summarise(calor_seco = sum(lhv), cod = sum(cod), cod_1996 = sum(cod_1996),
            composicao_estimada = any(origem != "Declarada no SINISA")) |>
  left_join(base_abc |> transmute(recorte = unname(municipios_abc[ibge]),
                                  massa_rsu_t_ano = massa_rsu,
                                  recuperada_t_ano = massa_recuperada),
            by = "recorte") |>
  mutate(
    lhv_mj_kg            = calcular_lhv(calor_seco, par$umidade),
    lhv_min              = calcular_lhv(calor_seco, par$umidade_max),  # mais úmido
    lhv_max              = calcular_lhv(calor_seco, par$umidade_min),  # mais seco
    incineracao_gwh      = gwh(massa_rsu_t_ano * 1000 * lhv_mj_kg),
    incineracao_min_gwh  = gwh(massa_rsu_t_ano * 1000 * lhv_min),
    incineracao_max_gwh  = gwh(massa_rsu_t_ano * 1000 * lhv_max),
    fracao_depositada    = 1 - recuperada_t_ano / massa_rsu_t_ano,
    l0                   = par$fcm * cod * par$codf * par$f_ch4 * 16 / 12,
    metano_m3            = massa_rsu_t_ano * 1000 * fracao_depositada * l0 / par$densidade_ch4,
    metano_gwh           = gwh(metano_m3 * par$pci_ch4),
    metano_1996_gwh      = metano_gwh * (cod_1996 * par$codf_1996) / (cod * par$codf),
    # Equações 7 e 8: metano gerado, emitido e em CO2 equivalente (t/ano)
    ch4_gerado_t         = massa_rsu_t_ano * fracao_depositada * l0,
    ch4_emitido_t        = (ch4_gerado_t - par$recuperado) * (1 - par$oxidacao),
    emissao_t_co2e       = ch4_emitido_t * par$gwp_ch4
  )

# Linha do ABC: energias e massas somadas; LHV, COD e L0 como médias pela massa
energia_abc <- energia_mun |>
  summarise(
    recorte = "ABC (4 municípios)",
    across(c(calor_seco, cod, lhv_mj_kg, lhv_min, lhv_max),
           \(x) weighted.mean(x, massa_rsu_t_ano)),
    l0 = weighted.mean(l0, massa_rsu_t_ano * fracao_depositada),
    composicao_estimada = TRUE,
    fracao_depositada = weighted.mean(fracao_depositada, massa_rsu_t_ano),
    across(c(massa_rsu_t_ano, recuperada_t_ano, ends_with("_gwh"), metano_m3,
             ch4_gerado_t, ch4_emitido_t, emissao_t_co2e), sum)
  )
energia <- bind_rows(energia_abc, energia_mun) |>
  mutate(recorte = factor(recorte, levels = ordem[-1])) |>
  arrange(recorte) |>
  select(recorte, composicao_estimada, massa_rsu_t_ano, recuperada_t_ano,
         calor_seco, lhv_mj_kg, lhv_min, lhv_max,
         incineracao_gwh, incineracao_min_gwh, incineracao_max_gwh,
         fracao_depositada, cod, l0, metano_m3, metano_gwh, metano_1996_gwh,
         ch4_gerado_t, ch4_emitido_t, emissao_t_co2e)

# Quanto cada fração pesa na massa, no calor da queima e no metano (%)
fracoes <- bind_rows(
  contribuicao |>
    transmute(recorte = as.character(municipio), componente, pct, lhv, cod),
  contribuicao |>
    mutate(municipio = as.character(municipio)) |>
    left_join(select(energia_mun, recorte, massa_rsu_t_ano),
              by = c("municipio" = "recorte")) |>
    group_by(componente) |>
    summarise(across(c(pct, lhv, cod), \(x) weighted.mean(x, massa_rsu_t_ano))) |>
    mutate(recorte = "ABC (4 municípios)")
) |>
  mutate(recorte = factor(recorte, levels = ordem[-1]),
         componente = factor(componente, levels = unname(componentes))) |>
  group_by(recorte) |>
  transmute(recorte, componente, massa_pct = pct,
            calor_pct = 100 * lhv / sum(lhv), metano_pct = 100 * cod / sum(cod)) |>
  ungroup() |>
  arrange(recorte, componente)

# Sensibilidade do metano à edição do IPCC
cenarios_metano <- bind_rows(
  transmute(energia, recorte, cenario = "IPCC (2006), adotado", codf = par$codf,
            coef_texteis = 0.24, metano_gwh),
  transmute(energia, recorte, cenario = "IPCC (1996)", codf = par$codf_1996,
            coef_texteis = 0.40, metano_gwh = metano_1996_gwh)
) |>
  arrange(recorte)

# Coeficientes de todas as frações, para a tela Metodologia e Dados
tabela_coeficientes <- data.frame(componente = unname(componentes)) |>
  left_join(coeficientes, by = "componente") |>
  mutate(across(c(lhv, cod, cod_1996), \(x) coalesce(x, 0)))

parametros <- data.frame(
  parametro = c("Umidade dos resíduos", "Umidade mínima", "Umidade máxima",
                "Fator de correção do metano (FCM)", "Fração de COD dissociada (CODf)",
                "Fração de metano no biogás (F)", "Poder calorífico do metano",
                "Massa específica do metano", "Metano recuperado (R)",
                "Oxidação na cobertura (OX)", "Potencial de aquecimento do metano (GWP)"),
  valor   = c(100 * par$umidade, 100 * par$umidade_min, 100 * par$umidade_max,
              par$fcm, par$codf, par$f_ch4, par$pci_ch4, par$densidade_ch4,
              par$recuperado, par$oxidacao, par$gwp_ch4),
  unidade = c("%", "%", "%", "–", "–", "–", "MJ/m³", "kg/m³", "t/ano", "–", "–"),
  origem  = c(rep("Drudi et al. (2019)", 3), "IPCC (1996), aterro sanitário",
              "IPCC (2006)", "IPCC (1996)",
              "Waldheim e Nilsson (2001)",
              "UNFCCC (2006); Landim e Azevedo (2008)", "Sem dados por município",
              "IPCC (2006)", "IPCC (2013), 100 anos")
)

stopifnot(
  !anyNA(energia), all(energia$lhv_min > 0),
  abs(energia$incineracao_gwh[1] - sum(energia$incineracao_gwh[-1])) < 1e-6,
  abs(energia$metano_gwh[1] - sum(energia$metano_gwh[-1])) < 1e-6,
  # refaz a conta do ABC pelas médias ponderadas
  abs(gwh(energia$massa_rsu_t_ano[1] * 1000 * energia$lhv_mj_kg[1]) -
        energia$incineracao_gwh[1]) < 1e-6
)


# 9. Unidades de manejo, para o mapa --------------------------------------
# Aterros e centrais de triagem: SINISA. Ecopontos: arquivos de Dados/unidades/,
# porque o SINISA não os localiza. Nenhum dos quatro municípios declarou unidade
# de transbordo.
arquivo_infra <- "SINISA_RESIDUOS_Informacoes_Formulario_Infraestrutura_"
disposicao <- ler_sinisa(paste0(arquivo_infra, "Destinacao_Final_2024.xlsx"),
                         "Infra_Disposição_Final_caracter")
tratamento <- ler_sinisa(paste0(arquivo_infra,
                                "Unidades_de_Processamento_e_Tratamento_2024.xlsx"),
                         "Infra_Proces_Trat_caracteristic")
transbordo <- ler_sinisa(paste0(arquivo_infra, "Unidades_de_Transbordo_2024.xlsx"),
                         "Infra_Transbordo_caracteristica")
stopifnot(all(is.na(transbordo$GTR3000[transbordo$Cod_IBGE %in% names(municipios_abc)])))

grau <- function(x) as.numeric(gsub("[^0-9.-]", "", x))  # "Lat -23.71" vira -23.71

unidades <- bind_rows(
  disposicao |>
    transmute(ibge = Cod_IBGE, id = GTR3200, tipo_sinisa = GTR3201,
              nome_sinisa = GTR3202, lat = grau(GTR3203), lon = grau(GTR3204)),
  tratamento |>
    transmute(ibge = Cod_IBGE, id = GTR3100, tipo_sinisa = GTR3101,
              nome_sinisa = GTR3102, lat = grau(GTR3103), lon = grau(GTR3104))
) |>
  filter(ibge %in% names(municipios_abc), !is.na(id)) |>
  mutate(posicao = "Declarada no SINISA")

# Santo André declarou o mesmo ponto, no centro da cidade, para o aterro, as duas
# cooperativas e a central de entulho. Segundo aterros_abc.xlsx, todos ficam
# no complexo do aterro municipal: usa-se a coordenada do aterro dessa planilha.
sa <- unidades$ibge == "3547809"
stopifnot(sum(sa) == 4, n_distinct(unidades$lat[sa], unidades$lon[sa]) == 1)
aterros <- suppressMessages(read_excel("Dados/unidades/aterros_abc.xlsx", sheet = "Coordenadas",
                                       col_names = FALSE, col_types = "text"))
linha_sa <- which(aterros[[1]] == "SA")
stopifnot(length(linha_sa) == 1)
unidades$lat[sa] <- as.numeric(aterros[[4]][linha_sa])
unidades$lon[sa] <- as.numeric(aterros[[5]][linha_sa])
unidades$posicao[sa] <- ifelse(unidades$tipo_sinisa[sa] == "Aterro sanitário",
                               "Google Places, planilha das autoras",
                               "Aproximada: dentro do Centro de Tratamento de Resíduos, desenhada ao lado")

# Nomes curtos, na ordem em que aparecem nas tabelas
nomes_unidades <- c(
  "3529401DISP001" = "Aterro Lara",
  "3547809DISP002" = "Aterro Municipal de Santo André",
  "3547809PROC002" = "Cooperativa Cidade Limpa",
  "3547809PROC004" = "Cooperativa Coopcicla",
  "3548708PROC001" = "Cooperluz",
  "3548708PROC002" = "Reluz",
  "3548807PROC002" = "Galpão Colheitar",
  "3529401PROC001" = "Cooperativa de Catadores de Mauá",
  "3547809PROC005" = "Central de Trituração de Entulho"
)
stopifnot(setequal(unidades$id, names(nomes_unidades)))  # avisa se a fonte mudar

# De onde vem o que cada unidade recebe: soma das rotas de coleta de todos os
# municípios que a declararam como destino
unidades_origem <- rotas |>
  mutate(id = substr(GTR1013, 1, 14)) |>
  filter(id %in% unidades$id) |>
  group_by(id, origem = Nom_Mun) |>
  summarise(massa_t_ano = soma(as.numeric(GTR1008)), .groups = "drop") |>
  mutate(unidade = unname(nomes_unidades[id]),
         no_estudo = origem %in% municipios_abc) |>
  group_by(id) |>
  mutate(pct = 100 * massa_t_ano / sum(massa_t_ano)) |>
  ungroup() |>
  arrange(match(id, names(nomes_unidades)), desc(massa_t_ano)) |>
  select(id, unidade, origem, no_estudo, massa_t_ano, pct)

# O total do aterro Lara tem de bater com o declarado pelo próprio aterro
stopifnot(abs(sum(unidades_origem$massa_t_ano[unidades_origem$unidade == "Aterro Lara"]) -
                as.numeric(disposicao$GTR3223[which(disposicao$GTR3200 == "3529401DISP001")])) < 1)

unidades <- unidades |>
  left_join(unidades_origem |>
              group_by(id) |>
              summarise(recebido_t_ano = sum(massa_t_ano),
                        atende = paste(origem, collapse = ", ")),
            by = "id") |>
  transmute(id, nome = unname(nomes_unidades[id]),
            tipo = case_when(tipo_sinisa == "Aterro sanitário" ~ "Aterro sanitário",
                             grepl("^Unidade de triagem", tipo_sinisa) ~ "Triagem de recicláveis",
                             TRUE ~ "Entulho e volumosos"),
            municipio = unname(municipios_abc[ibge]), endereco = NA_character_,
            lat, lon, posicao, recebido_t_ano, atende) |>
  arrange(match(id, names(nomes_unidades)))

ler_ecopontos <- function(arquivo, municipio) {
  dados <- read.csv(arquivo, fileEncoding = "UTF-8")
  # São Bernardo informa a precisão do ponto; Mauá, a prefeitura
  aproximada <- if ("precisao" %in% names(dados)) grepl("^Rua", dados$precisao) else FALSE
  data.frame(id = paste0(municipio, " ", dados$id),
             nome = ifelse(grepl("^Ecoponto", dados$nome), dados$nome,
                           paste("Ecoponto", dados$nome)),
             tipo = "Ecoponto", municipio = municipio,
             endereco = paste0(dados$endereco, ", ", dados$bairro),
             lat = dados$latitude, lon = dados$longitude,
             posicao = ifelse(aproximada, "Aproximada: rua do endereço",
                              "Planilha das autoras"))
}
# Estações de Coleta de Santo André, que funcionam como ecopontos (SIGA). O arquivo
# do SIGA traz o JSON dentro de um texto e com os acentos trocados.
ler_siga <- function(padrao) {
  arquivo <- list.files("Dados/SIGA_Santo_Andre", padrao, full.names = TRUE)
  stopifnot(length(arquivo) == 1)
  texto <- jsonlite::fromJSON(paste(readLines(arquivo, encoding = "UTF-8", warn = FALSE),
                                    collapse = ""))
  texto <- iconv(texto, "UTF-8", "latin1")
  Encoding(texto) <- "UTF-8"
  jsonlite::fromJSON(texto, simplifyVector = FALSE)$features
}
estacoes <- lapply(ler_siga("ESTACOES_COLETA.*json$"), function(e) {
  xy <- unlist(e$geometry$coordinates)
  data.frame(num = e$properties$ID, nome = e$properties$NOME,
             horario = e$properties$HORARIO,
             endereco = paste0(e$properties$ENDERECO, ", ", e$properties$BAIRRO),
             x = xy[1], y = xy[2])
}) |>
  bind_rows() |>
  arrange(num)
# De SIRGAS 2000 / UTM 23S, em metros, para longitude e latitude
lonlat <- sf::sf_project("EPSG:31983", "EPSG:4326", as.matrix(estacoes[c("x", "y")]))
estacoes <- estacoes |>
  transmute(id = paste("Santo André", num), nome = paste("Estação de Coleta", nome),
            tipo = "Ecoponto", municipio = "Santo André", endereco,
            horario = gsub("\\*", "", sub("Domingo a Domingo", "Todos os dias", horario)),
            lat = lonlat[, 2], lon = lonlat[, 1],
            posicao = "SIGA, Prefeitura de Santo André")

unidades <- bind_rows(
  unidades,
  estacoes,
  ler_ecopontos("Dados/unidades/ecopontos_sbc.csv", "São Bernardo do Campo"),
  ler_ecopontos("Dados/unidades/ecopontos_maua.csv", "Mauá")
)
stopifnot(!anyNA(unidades[c("nome", "tipo", "lat", "lon")]),
          sum(unidades$tipo == "Ecoponto") == 47)


# 10. Conferência ----------------------------------------------------------
# Compara nossos cálculos com os indicadores publicados pelo próprio SINISA.
conferencia <- oficial |>
  filter(Cod_IBGE %in% names(municipios_abc)) |>
  transmute(recorte = unname(municipios_abc[Cod_IBGE]),
            massa_kg_hab_dia = as.numeric(IRS1004),
            coleta_pct       = as.numeric(IRS0001),
            seletiva_pct     = as.numeric(IRS0005),
            recuperacao_pct  = as.numeric(IRS3010)) |>
  pivot_longer(-recorte, names_to = "indicador", values_to = "sinisa") |>
  left_join(
    indicadores |>
      mutate(recorte = as.character(recorte)) |>
      select(recorte, massa_kg_hab_dia, coleta_pct, seletiva_pct, recuperacao_pct) |>
      pivot_longer(-recorte, names_to = "indicador", values_to = "calculado"),
    by = c("recorte", "indicador")
  ) |>
  mutate(diferenca = calculado - sinisa,
         confere   = abs(diferenca) <= 0.01)

soma_composicao <- composicao |>
  group_by(municipio) |>
  summarise(total = sum(pct))
stopifnot(abs(soma_composicao$total - 100) < 0.5)

if (!all(conferencia$confere %in% TRUE)) {
  warning("Há indicador diferente do publicado pelo SINISA. Veja 'conferencia'.")
}


# 11. Resultados ----------------------------------------------------------
# CSV com ponto e vírgula e vírgula decimal, que abre direto no Excel em português
salvar <- function(tabela, nome) {
  arquivo <- file(file.path(pasta_saida, paste0(nome, ".csv")), "w",
                  encoding = "UTF-8")
  on.exit(close(arquivo))
  cat("\ufeff", file = arquivo)  # faz o Excel reconhecer os acentos
  write.csv2(tabela, arquivo, row.names = FALSE)
}

# O final _ABC marca as tabelas que só têm dados dos municípios do ABC. As demais
# trazem o Brasil e o ABC juntos, ou o Brasil e as regiões (final _regioes).
resultados <- list(indicadores = indicadores, destino = destino,
                   disposicao_final = disposicao_final,
                   composicao_ABC = composicao, conferencia_ABC = conferencia,
                   indicadores_regioes = indicadores_regioes,
                   destino_regioes = destino_regioes,
                   disposicao_final_regioes = disposicao_final_regioes,
                   municipios_uf = municipios_uf,
                   indicadores_uf = indicadores_uf,
                   energia_ABC = energia, energia_fracoes_ABC = fracoes,
                   energia_cenarios_metano_ABC = cenarios_metano,
                   energia_parametros_ABC = parametros,
                   energia_coeficientes_ABC = tabela_coeficientes,
                   unidades_ABC = unidades,
                   unidades_origem_ABC = unidades_origem)
for (nome in names(resultados)) salvar(resultados[[nome]], nome)

# Todos os números que o app mostra saem deste arquivo, lido com readRDS().
# Além das tabelas acima, leva os valores citados nas notas das telas.
notas <- list(nota_goiania = nota_goiania, nota_sjc = nota_sjc,
              nota_suspeitos = nota_suspeitos)
saveRDS(lapply(c(resultados, notas), as.data.frame), "dados_app/sinisa.rds")

mostrar <- function(titulo, tabela) {
  cat("\n", titulo, "\n", sep = "")
  print(as.data.frame(tabela), digits = 4)
}
mostrar("INDICADORES", indicadores)
mostrar("DESTINO DA MASSA COLETADA (%)",
        destino |> select(-massa_t_ano) |>
          pivot_wider(names_from = recorte, values_from = pct, values_fill = 0))
mostrar("DISPOSIÇÃO FINAL (%)",
        disposicao_final |> select(-massa_t_ano) |>
          pivot_wider(names_from = recorte, values_from = pct, values_fill = 0))
mostrar("INDICADORES POR REGIÃO", indicadores_regioes)
mostrar("MUNICÍPIOS NO SINISA POR ESTADO", municipios_uf)
mostrar("INDICADORES POR ESTADO", indicadores_uf)
mostrar("DISPOSIÇÃO FINAL POR REGIÃO (%)",
        disposicao_final_regioes |> select(-massa_t_ano) |>
          pivot_wider(names_from = recorte, values_from = pct, values_fill = 0))
mostrar("DESTINO POR REGIÃO (%)",
        destino_regioes |> select(-massa_t_ano) |>
          pivot_wider(names_from = recorte, values_from = pct, values_fill = 0))
mostrar("CENTRO-OESTE SEM GOIÂNIA (kg/hab/dia)", nota_goiania)
mostrar("COMPOSIÇÃO GRAVIMÉTRICA (%)",
        composicao |> select(-origem) |>
          pivot_wider(names_from = municipio, values_from = pct))
mostrar("POTENCIAL ENERGÉTICO TEÓRICO", energia)
mostrar("PESO DE CADA FRAÇÃO (%)", fracoes)
mostrar("METANO CONFORME A EDIÇÃO DO IPCC (GWh/ano)", cenarios_metano)
mostrar("UNIDADES DE MANEJO", select(unidades, -id, -atende, -endereco, -horario))
mostrar("ORIGEM DO QUE CADA UNIDADE RECEBE", unidades_origem)
mostrar("CONFERÊNCIA COM O SINISA", conferencia)
mostrar("MUNICÍPIOS COM MASSA SUSPEITA (não corrigidos)", suspeitos)
cat("\nTabelas salvas em ", pasta_saida, "\n", sep = "")

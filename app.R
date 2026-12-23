# Painel do TG: Gerenciamento de Resíduos Sólidos no ABC Paulista
# Casca das 5 telas. Procure por "PREENCHER" para achar o que falta.
#
# Para publicar:
# setwd('C:/Users/bianc/OneDrive - Universidade Federal do ABC/TG_Programação')
# rsconnect::writeManifest()

# Pacotes ---------------------------------------------------------------
# install.packages(c("shiny", "bslib", "leaflet", "sf"))
library(shiny)
library(bslib)
library(leaflet)
library(sf)


# Dados -----------------------------------------------------------------
# Limites dos municípios. O abc.rds já está no repositório; para gerá-lo de
# novo, rode o script gerar_mapa.R.
abc <- readRDS("abc.rds")

municipios <- c("Santo André", "São Bernardo do Campo",
                "São Caetano do Sul", "Mauá")

# PREENCHER: unidades do mapa, uma linha por unidade.
# tipo deve ser "Disposição final", "Transbordo" ou "Tratamento".
unidades <- data.frame(
  nome      = character(),
  tipo      = character(),
  municipio = character(),   # município(s) que usam a unidade
  lat       = numeric(),
  lon       = numeric()
)

tipos_unidade <- c("Disposição final", "Transbordo", "Tratamento")
cores_unidade <- c("#b5442e", "#d99a1c", "#2c6fa6")


# Funções de apoio ------------------------------------------------------
# Quadro vazio que marca o lugar de um gráfico ou tabela.
# Quando o conteúdo ficar pronto, troque espaco(...) por plotOutput("id"),
# tableOutput("id") etc. e crie o render correspondente no server.
espaco <- function(texto, altura = 260) {
  div(
    style = paste0("min-height:", altura, "px; display:flex; align-items:center;",
                   "justify-content:center; text-align:center; padding:1rem;",
                   "border:2px dashed #9db8a2; border-radius:8px; color:#4c6650;"),
    texto
  )
}

quadro <- function(titulo, texto, altura = 260) {
  card(card_header(titulo), espaco(texto, altura))
}

# Número de destaque. Troque o "–" pelo valor.
destaque <- function(titulo, valor = "–", unidade = "") {
  value_box(title = titulo, value = valor, p(unidade), theme = "light")
}


# Tela 1: Apresentação --------------------------------------------------
tela_apresentacao <- tabPanel(
  title = "Apresentação",
  
  h3("Sobre o projeto"),
  p("Este painel interativo é resultado de um Trabalho de Graduação
    desenvolvido no curso de Engenharia Ambiental e Urbana da
    Universidade Federal do ABC (UFABC), cujo objetivo é analisar
    o cenário da gestão de resíduos sólidos urbanos (RSU) no
    ABC Paulista, com ênfase no mapeamento geoespacial e na
    identificação de oportunidades para recuperação energética."),
  # PREENCHER: link do trabalho, com a(href = "https://...", "texto do link")
  p("O trabalho na íntegra pode ser acessado em: (link a incluir)"),
  
  # PREENCHER: números de destaque
  layout_columns(
    destaque("Massa coletada no ABC", unidade = "t/ano"),
    destaque("Cobertura da coleta convencional", unidade = "% da população"),
    destaque("Cobertura da coleta seletiva", unidade = "% da população"),
    destaque("Potencial energético teórico", unidade = "MWh/ano")
  ),
  
  h3("Objetivo"),
  p("Reunir e apresentar informações sobre a geração, coleta,
    disposição e tratamento de resíduos sólidos, permitindo
    visualizar sua distribuição espacial e explorar alternativas
    tecnológicas para seu aproveitamento energético."),
  
  h3("Área de estudo"),
  p("Municípios analisados: Santo André, São Bernardo do Campo,
    São Caetano do Sul e Mauá."),
  
  h3("Desenvolvimento"),
  p("Desenvolvido em R, utilizando o framework Shiny, o painel
    integra dados, geoprocessamento e modelagem matemática para
    facilitar a consulta e a interpretação das informações,
    contribuindo para o planejamento, a tomada de decisão
    na gestão de resíduos sólidos e a divulgação mais acessível da informação.")
)


# Tela 2: Gestão dos RSU (objetivo específico 1) ------------------------
tela_gestao <- tabPanel(
  title = "Gestão dos RSU",
  
  h3("Gestão dos resíduos sólidos urbanos"),
  p("Indicadores do SINISA 2024 para o Brasil e os municípios do ABC Paulista."),
  
  # input$gestao_recorte: use no server para filtrar os dados
  checkboxGroupInput("gestao_recorte", "Comparar:",
                     choices  = c("Brasil", municipios),
                     selected = c("Brasil", municipios),
                     inline   = TRUE),
  
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = 6),
    quadro("Massa coletada per capita", "Gráfico de barras: kg/hab/dia"),
    quadro("Cobertura da coleta", "Gráfico de barras: convencional e seletiva, em %"),
    quadro("Cooperativas de catadores", "Gráfico ou tabela: atuação por município"),
    quadro("Destino final", "Barras empilhadas: % da massa por tipo de destino")
  ),
  quadro("Tabela síntese", "Tabela com todos os indicadores por município", 180)
)


# Tela 3: Potencial energético (objetivo específico 2) ------------------
tela_energia <- tabPanel(
  title = "Potencial Energético",
  
  h3("Potencial teórico de recuperação energética"),
  p("Estimativa por município, para incineração e para geração de metano em aterro."),
  
  # input$energia_municipio: use no server para filtrar os dados
  selectInput("energia_municipio", "Município:",
              choices = c("Todos", municipios)),
  
  quadro("Composição gravimétrica", "Barras empilhadas: % por tipo de resíduo"),
  p(tags$small(strong("Atenção: "),
               "a composição de São Caetano do Sul e de Mauá é estimada pela média
                ponderada, pela massa coletada, de Santo André e São Bernardo do Campo.")),
  
  navset_card_tab(
    title = "Resultados",
    nav_panel("Incineração",
              espaco("Gráfico: poder calorífico (LHV) e energia por município")),
    nav_panel("Metano em aterro",
              espaco("Gráfico: metano gerado e energia por município")),
    nav_panel("Comparação",
              espaco("Gráfico: incineração e metano lado a lado, na mesma unidade"))
  )
)


# Tela 4: Mapa (objetivo específico 3) ----------------------------------
tela_mapa <- tabPanel(
  title = "Mapa",
  
  h3("Unidades e indicadores no ABC Paulista"),
  p("Clique em um município para ver seus indicadores. Use o controle no canto
    do mapa para mostrar ou esconder cada tipo de unidade."),
  leafletOutput("mapa_abc", height = 550)
)


# Tela 5: Metodologia e dados -------------------------------------------
tela_metodologia <- tabPanel(
  title = "Metodologia e Dados",
  
  h3("Metodologia e dados"),
  accordion(
    open = "Fontes de dados",
    accordion_panel("Fontes de dados",
                    # PREENCHER: demais fontes
                    tags$ul(
                      tags$li("SINISA 2024: planilhas de resíduos sólidos"),
                      tags$li("IBGE, via pacote geobr: limites municipais de 2020")
                    )),
    accordion_panel("Equações",
                    espaco("Equações do LHV, da incineração e do metano", 120)),
    accordion_panel("Premissas e parâmetros",
                    espaco("Tabela: parâmetro, valor, unidade e referência", 120)),
    accordion_panel("Limitações",
                    espaco("Lacunas do SINISA, composição estimada, potencial teórico", 120)),
    accordion_panel("Download dos dados",
                    espaco("Botões para baixar as tabelas em CSV", 120))
  )
)


# Interface -------------------------------------------------------------
ui <- navbarPage(
  title = "Gerenciamento de Resíduos Sólidos no ABC Paulista",
  theme = bs_theme(bootswatch = "minty", bg = "#f0f4f1", fg = "#1b3a1f"),
  lang  = "pt-BR",
  tela_apresentacao,
  tela_gestao,
  tela_energia,
  tela_mapa,
  tela_metodologia
)


# Server ----------------------------------------------------------------
server <- function(input, output, session) {
  
  # Tela 2: Gestão. PREENCHER: gráficos e tabela, usando input$gestao_recorte
  
  # Tela 3: Potencial energético. PREENCHER: usando input$energia_municipio
  
  # Tela 4: Mapa
  output$mapa_abc <- renderLeaflet({
    pal <- colorFactor("Set2", abc$name_muni)
    
    # PREENCHER: troque os "–" pelos indicadores de cada município
    balao <- paste0("<b>", abc$name_muni, "</b><br>",
                    "Massa coletada: –<br>",
                    "Coleta convencional: –<br>",
                    "Coleta seletiva: –<br>",
                    "Destino final: –")
    
    mapa <- leaflet(abc) |>
      addTiles() |>
      addPolygons(label = ~name_muni, popup = balao,
                  fillColor = ~pal(name_muni), fillOpacity = 0.5,
                  color = "#333333", weight = 1.5,
                  highlightOptions = highlightOptions(weight = 3, fillOpacity = 0.8)) |>
      addLegend("bottomright", pal = pal, values = ~name_muni, title = "Município") |>
      addLegend("bottomleft", colors = cores_unidade, labels = tipos_unidade,
                title = "Unidade", opacity = 1) |>
      addLayersControl(overlayGroups = tipos_unidade,
                       options = layersControlOptions(collapsed = FALSE))
    
    # Pontos: aparecem sozinhos quando a tabela "unidades" for preenchida
    for (i in seq_along(tipos_unidade)) {
      pontos <- unidades[unidades$tipo == tipos_unidade[i], ]
      if (nrow(pontos) > 0) {
        mapa <- addCircleMarkers(
          mapa, data = pontos, lng = ~lon, lat = ~lat,
          group = tipos_unidade[i], radius = 8, weight = 2,
          color = "#ffffff", opacity = 1,
          fillColor = cores_unidade[i], fillOpacity = 1,
          label = ~nome,
          popup = ~paste0("<b>", nome, "</b><br>", tipo, "<br>Atende: ", municipio)
        )
      }
    }
    mapa
  })
}


# Junta tudo e roda
shinyApp(ui, server)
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

# SINISA 2024 (ano-base da planilha), uma linha por município.
# População e coberturas: Formulário de Cobertura. Massas (t/ano): Formulário de
# Manejo, aba "Manejo_Resíduos_Sólidos_Urbanos".
sinisa <- data.frame(
  municipio     = municipios,
  populacao     = c(778711, 840499, 172109, 429380),
  massa_rsu     = c(261190.9, 379711.1, 69984.3, 146954.9),  # domiciliar + limpeza urbana
  pop_coleta    = c(778711, 840349, 167326, 429380),         # atendida pela coleta
  pop_seletiva  = c(778711, 840349, 167326, 74937)           # atendida pela coleta seletiva
)

# Brasil, SINISA 2024: soma dos valores declarados pelos 4.854 municípios que
# responderam (de 5.570). Não é uma estimativa para o país inteiro.
# destino_*: massa das rotas de coleta (aba "Manejo_Coleta_e_Destinação") levada
# direto a cada tipo de disposição; não inclui o que passa antes por transbordo.
# massa_rsu: corrigida. São José dos Campos (SP) declara 3.288.519 t, exatamente
# 10 vezes o valor obtido de suas rotas (328.851,9 t = indiferenciada 180.883,6 +
# recicláveis recuperados 5.421,5 + limpeza urbana 32.432,3 + podas 48.681,6,
# contadas uma vez, + entulho e volumosos 61.432,9): a vírgula decimal se
# perdeu. Total declarado: 83.405.929,5 t; corrigido: 80.446.262,4 t.
brasil <- list(
  municipios       = 4854,
  populacao        = 201110435,   # dos municípios que responderam
  massa_rsu        = 80446262.4,  # t/ano, corrigida (ver acima)
  pop_seletiva     = 81570628,
  destino_aterro   = 53957814.8,  # aterro sanitário
  destino_control  = 7118558.0,   # aterro controlado
  destino_lixao    = 11801437.1   # lixão ou vazadouro
)

# Fotos e logo ficam na pasta imagens/
addResourcePath("imagens", "imagens")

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

# Número no padrão brasileiro: 857841.2 vira "857.841"
numero <- function(x, casas = 0) {
  formatC(x, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")
}

# Cartão da tela inicial que leva a outra tela. O clique é tratado no server.
atalho <- function(id, icone, titulo, texto) {
  actionLink(
    id, class = "atalho",
    label = tagList(
      span(class = "atalho-icone", icon(icone)),
      span(class = "atalho-titulo", titulo),
      span(class = "atalho-texto", texto)
    )
  )
}


# Tela 1: Apresentação --------------------------------------------------
estilo_apresentacao <- tags$style(HTML("
  @media (max-width: 767px) {
    .navbar-brand { white-space:normal; font-size:1rem; max-width:calc(100% - 5rem); }
  }
  .abertura { background:#fff; border:1px solid #cddbd0; border-radius:12px;
              padding:2rem; margin-bottom:1.5rem; }
  .abertura h1 { color:#1b3a1f; font-size:1.9rem; margin-bottom:1rem; }
  .abertura .pergunta { font-size:1.2rem; font-weight:600; color:#2f6b3a; }
  .abertura .logo { height:96px; width:auto; margin-bottom:1.5rem; }
  .abertura .foto { width:100%; border-radius:8px; }
  .abertura .rodape { color:#4c6650; font-size:.9rem; margin:0; }
  .indicador { background:#fff; border:1px solid #cddbd0; border-radius:10px;
               padding:1rem 1.25rem; height:100%; }
  .indicador .valor { font-size:2rem; font-weight:700; line-height:1.2; }
  .indicador .pendente { font-size:1.25rem; font-weight:600; color:#4c6650;
                         line-height:2.4rem; }
  .indicador .nota { color:#4c6650; font-size:.9rem; }
  .atalho { display:block; height:100%; background:#fff; color:#1b3a1f;
            border:1px solid #cddbd0; border-radius:10px; padding:1.25rem;
            text-decoration:none; }
  .atalho:hover, .atalho:focus-visible { border-color:#1b3a1f; color:#1b3a1f;
            background:#e4eee6; }
  .atalho span { display:block; }
  .atalho .atalho-icone { font-size:1.5rem; color:#2f6b3a; }
  .atalho .atalho-titulo { font-weight:700; margin:.5rem 0 .25rem; }
  .atalho .atalho-texto { font-size:.95rem; }
  .tela-inicial, .tela-inicial h2, .tela-inicial table { color:#1b3a1f; }
  .tela-inicial h2 { font-size:1.4rem; margin:2rem 0 1rem; }
  .tela-inicial .fonte { color:#4c6650; font-size:.85rem; margin-top:.75rem; }
"))

indicador <- function(titulo, valor, nota, pendente = FALSE) {
  div(class = "indicador",
      div(titulo),
      div(class = if (pendente) "pendente" else "valor", valor),
      div(class = "nota", nota))
}

tela_apresentacao <- tabPanel(
  title = "Apresentação",
  estilo_apresentacao,
  
  div(
    class = "tela-inicial",
    
    div(
      class = "abertura",
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(7, 5)),
        div(
          img(class = "logo", src = "imagens/Ufabc_logo.png",
              alt = "Universidade Federal do ABC"),
          h1("Gerenciamento de Resíduos Sólidos Urbanos: panorama do Brasil e
             estudo de caso no ABC Paulista"),
          p(class = "pergunta",
            "Como o Brasil gerencia seus resíduos, e quanta energia o ABC
            Paulista poderia recuperar dos seus?"),
          p("Este painel analisa a gestão dos resíduos sólidos urbanos (RSU) no
            país, compara com ela quatro municípios do ABC Paulista e estima o
            potencial teórico de recuperação energética desses municípios."),
          # PREENCHER: autoria, orientação e link do trabalho,
          # com a(href = "https://...", "texto do link")
          p(class = "rodape", "Este material é resultado de Trabalho de Graduação no curso de Engenharia Ambiental e Urbana na Universidade Federal do ABC."),
          p(
            class = "rodape",
            strong("Autoras: "), "Bianca Suriano e Gabriela Cabo Winter",
            br(),
            strong("Orientadora: "), "Profa. Dra. Juliana T. de Campos Leite",
            br(),
            strong("Coorientador: "), "Prof. Dr. Victor F. Nascimento"
          ),
          p(class = "rodape", strong("Texto na íntegra: "), "(link a incluir)")
        ),
        div(
          img(class = "foto", src = "imagens/aterro_DGABC.jpg",
              alt = "Trator sobre uma pilha de resíduos em um aterro, com aves em volta"),
          # PREENCHER: crédito da foto
          p(class = "fonte", "Foto: (crédito a incluir)")
        )
      )
    ),
    
    h2("Brasil"),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = 4),
      indicador("Massa coletada",
                paste(numero(brasil$massa_rsu / 1e6, 1), "milhões"),
                "toneladas de RSU por ano"),
      indicador("Coleta seletiva",
                paste0(numero(100 * brasil$pop_seletiva / brasil$populacao, 1), "%"),
                "da população atendida"),
      indicador("Destinação em aterro sanitário",
                paste0(numero(100 * brasil$destino_aterro /
                                (brasil$destino_aterro + brasil$destino_control +
                                   brasil$destino_lixao), 1), "%"),
                "da massa levada direto a aterros ou lixões")
    ),
    p(class = "fonte",
      paste0("Fonte: SINISA 2024, dados declarados por ", numero(brasil$municipios),
             " dos 5.570 municípios. O percentual de destinação não inclui
             resíduos que passam antes por transbordo.")),
    p(class = "fonte",
      "Nota: a massa coletada foi corrigida. São José dos Campos (SP) consta no
      SINISA com 3.288.519 t, dez vezes o valor obtido de suas rotas de coleta; foi usado
      o valor de 328.851,9 t. Sem a correção, o total seria de 83,4 milhões de t."),
    
    h2("ABC Paulista"),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = 4),
      indicador("Massa coletada",
                paste(numero(sum(sinisa$massa_rsu) / 1000, 1), "mil"),
                "toneladas de RSU por ano"),
      indicador("Municípios estudados", length(municipios),
                "Santo André, São Bernardo, São Caetano e Mauá"),
      # PREENCHER: valor em MWh/ano; depois apague pendente = TRUE
      indicador("Potencial energético teórico", "Em cálculo", "MWh por ano",
                pendente = TRUE)
    ),
    p(class = "fonte", "Fonte: SINISA 2024, soma dos quatro municípios."),
    
    h2("Explore o painel"),
    layout_columns(
      col_widths = breakpoints(sm = 6, xl = 3),
      atalho("ir_gestao", "chart-column", "Gestão dos RSU",
             "Compare coleta, cooperativas e destino final entre os municípios."),
      atalho("ir_energia", "bolt", "Potencial Energético",
             "Veja a estimativa para incineração e metano em aterro."),
      atalho("ir_mapa", "map-location-dot", "Mapa",
             "Localize as unidades e consulte cada município."),
      atalho("ir_metodologia", "book", "Metodologia e Dados",
             "Consulte fontes, equações, premissas e limitações.")
    ),
    
    h2("Área de estudo"),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      leafletOutput("mapa_inicial", height = 320),
      div(class = "table-responsive", tableOutput("tabela_inicial"))
    ),
    
    h2("Sobre o painel"),
    p("Desenvolvido em R com o framework Shiny, integra dados, geoprocessamento e
      modelagem matemática para apoiar o planejamento e a tomada de decisão na
      gestão de resíduos e tornar a informação mais acessível.")
  )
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
  id    = "telas",
  collapsible = TRUE,   # no celular, o menu vira um botão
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
  
  # Tela 1: Apresentação
  # Os cartões levam às outras telas (o nome é o title de cada tabPanel)
  observeEvent(input$ir_gestao,      updateNavbarPage(session, "telas", "Gestão dos RSU"))
  observeEvent(input$ir_energia,     updateNavbarPage(session, "telas", "Potencial Energético"))
  observeEvent(input$ir_mapa,        updateNavbarPage(session, "telas", "Mapa"))
  observeEvent(input$ir_metodologia, updateNavbarPage(session, "telas", "Metodologia e Dados"))
  
  output$mapa_inicial <- renderLeaflet({
    leaflet(abc, options = leafletOptions(scrollWheelZoom = FALSE)) |>
      addTiles() |>
      addPolygons(label = ~name_muni, fillColor = "#2f6b3a", fillOpacity = 0.45,
                  color = "#1b3a1f", weight = 1.5,
                  highlightOptions = highlightOptions(weight = 3, fillOpacity = 0.7))
  })
  
  output$tabela_inicial <- renderTable({
    data.frame(
      "Município"           = sinisa$municipio,
      "População"           = numero(sinisa$populacao),
      "RSU (t/ano)"         = numero(sinisa$massa_rsu),
      "RSU (kg/hab/dia)"    = numero(sinisa$massa_rsu * 1000 / sinisa$populacao / 365, 2),
      "Coleta seletiva (%)" = numero(100 * sinisa$pop_seletiva / sinisa$populacao, 1),
      check.names = FALSE
    )
  }, align = "lrrrr", width = "100%")
  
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
# Painel do TG: Gerenciamento de Resíduos Sólidos no ABC Paulista
# Casca das 5 telas. Procure por "PREENCHER" para achar o que falta.
#
# Para publicar:
# setwd('C:/Users/bianc/OneDrive - Universidade Federal do ABC/TG_Programação')
# rsconnect::writeManifest(appFiles = c("app.R", "abc.rds", "sinisa.rds", "brasil.rds",
#                                       list.files("imagens", full.names = TRUE)))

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

# Indicadores calculados por Análise/Analise_Dados_SINISA.R. Nenhum número do
# SINISA é digitado aqui: para mudar um valor, altere o script e rode de novo.
dados_sinisa <- readRDS("sinisa.rds")

# Valor de um indicador do Brasil, do ABC ou de um município:
# resumo("Mauá", "seletiva_pct"). As colunas estão em dados_sinisa$indicadores.
resumo <- function(recorte, coluna) {
  tabela <- dados_sinisa$indicadores
  tabela[[coluna]][match(recorte, tabela$recorte)]
}
aterro_brasil <- with(dados_sinisa$disposicao_final,
                      pct[recorte == "Brasil" & destino == "Aterro sanitário"])
resposta_brasil <- subset(dados_sinisa$indicadores_regioes, recorte == "Brasil")
nota_sjc <- dados_sinisa$nota_sjc

# Contornos dos estados e regiões, gerados por Análise/Mapa_Brasil.R
brasil_mapa <- readRDS("brasil.rds")

# Nome da tela 2, usado também pelo atalho da tela inicial
titulo_gestao <- "Gestão do RSU no Brasil"

municipios <- c("Santo André", "São Bernardo do Campo",
                "São Caetano do Sul", "Mauá")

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
  .navbar-brand { font-size:1.05rem; }
  .navbar .nav-link { font-size:.95rem; }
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
                paste(numero(resumo("Brasil", "massa_rsu_t_ano") / 1e6, 1), "milhões"),
                "toneladas de RSU por ano"),
      indicador("Coleta seletiva",
                paste0(numero(resumo("Brasil", "seletiva_pct"), 1), "%"),
                "da população atendida"),
      indicador("Destinação em aterro sanitário",
                paste0(numero(aterro_brasil, 1), "%"),
                "da massa levada direto a aterros ou lixões")
    ),
    p(class = "fonte",
      paste0("Fonte: SINISA 2024, dados declarados por ",
             numero(resposta_brasil$n_municipios), " dos ",
             numero(resposta_brasil$total_municipios),
             " municípios. O percentual de destinação não inclui
             resíduos que passam antes por transbordo.")),
    p(class = "fonte",
      paste0("Nota: a massa coletada foi corrigida. São José dos Campos (SP) consta no
      SINISA com ", numero(nota_sjc$declarada_t), " t, dez vezes o valor obtido de suas
      rotas de coleta; foi usado o valor de ", numero(nota_sjc$corrigida_t, 1),
      " t. Sem a correção, o total seria de ",
      numero(nota_sjc$total_declarado_t / 1e6, 1), " milhões de t.")),
    
    h2("ABC Paulista"),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = 4),
      indicador("Massa coletada",
                paste(numero(resumo("ABC (4 municípios)", "massa_rsu_t_ano") / 1000, 1),
                      "mil"),
                "toneladas de RSU por ano"),
      indicador("Municípios estudados", resumo("ABC (4 municípios)", "n_municipios"),
                "Santo André, São Bernardo, São Caetano e Mauá"),
      # PREENCHER: valor em MWh/ano; depois apague pendente = TRUE
      indicador("Potencial energético teórico", "Em cálculo", "MWh por ano",
                pendente = TRUE)
    ),
    p(class = "fonte", "Fonte: SINISA 2024, soma dos quatro municípios."),
    
    h2("Explore o painel"),
    layout_columns(
      col_widths = breakpoints(sm = 6, xl = 3),
      atalho("ir_gestao", "chart-column", titulo_gestao,
             "Compare coleta, reciclagem e destino final entre as regiões do país."),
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


# Tela 2: Gestão do RSU no Brasil (objetivo específico 1) ---------------
# Os números vêm do sinisa.rds, gerado por Análise/Analise_Dados_SINISA.R.
regioes_ind  <- dados_sinisa$indicadores_regioes       # uma linha por recorte
regioes_disp <- dados_sinisa$disposicao_final_regioes  # % por tipo de disposição
regioes_dest <- dados_sinisa$destino_regioes           # % por primeiro destino
recortes     <- as.character(regioes_ind$recorte)      # Brasil e as cinco regiões

# Valor de um indicador em um recorte: valor_ind("Sul", "seletiva_pct")
valor_ind <- function(recorte, coluna) {
  regioes_ind[[coluna]][match(recorte, recortes)]
}

# Municípios que responderam ao SINISA, por estado, na ordem do mapa
estados_mapa <- brasil_mapa$estados
estados_mapa <- cbind(
  estados_mapa,
  dados_sinisa$municipios_uf[match(estados_mapa$abbrev_state,
                                   dados_sinisa$municipios_uf$uf),
                             c("regiao", "responderam", "total", "pct")]
)

# Quadro que aparece ao passar o mouse em um estado: os indicadores dele e, ao
# lado, os do Brasil
dica_estado <- function(i) {
  estado <- estados_mapa[i, ]
  ind    <- dados_sinisa$indicadores_uf
  ind    <- ind[ind$uf == estado$abbrev_state, ]
  brasil_disp <- function(tipo) valor_tipo(regioes_disp, "Brasil", tipo)
  
  linha <- function(nome, valor, brasil, casas = 1, unidade = "%") {
    sprintf("<tr><td>%s</td><td><b>%s%s</b></td><td>%s%s</td></tr>", nome,
            numero(valor, casas), unidade, numero(brasil, casas), unidade)
  }
  HTML(paste0(
    "<b>", estado$name_state, "</b> (", estado$regiao, ")<br>",
    numero(estado$responderam), " de ", numero(estado$total), " municípios no SINISA",
    "<table><tr><th></th><th>", estado$abbrev_state, "</th><th>Brasil</th></tr>",
    linha("Massa (kg/hab/dia)", ind$massa_kg_hab_dia,
          valor_ind("Brasil", "massa_kg_hab_dia"), 2, ""),
    linha("População com coleta", ind$coleta_pct, valor_ind("Brasil", "coleta_pct")),
    linha("Com coleta seletiva", ind$seletiva_pct, valor_ind("Brasil", "seletiva_pct")),
    linha("Massa recuperada", ind$recuperacao_pct, valor_ind("Brasil", "recuperacao_pct")),
    linha("Aterro sanitário", ind$aterro_sanitario_pct, brasil_disp("Aterro sanitário")),
    linha("Aterro controlado", ind$aterro_controlado_pct, brasil_disp("Aterro controlado")),
    linha("Lixão", ind$lixao_pct, brasil_disp("Lixão ou vazadouro")),
    "</table>",
    if (estado$abbrev_state == "GO") {
      paste0("<i>Goiânia declara ", numero(dados_sinisa$nota_goiania$goiania_kg, 1),
             " kg/hab/dia</i>")
    }
  ))
}

# Mantém o quadro inteiro dentro do mapa, mesmo perto das bordas
ajustar_dica <- "function(el) {
  function ajustar() {
    // o último é o atual; o do estado anterior ainda pode estar sumindo
    var dica = Array.from(el.querySelectorAll('.dica-estado')).pop();
    if (!dica) return;
    dica.style.marginTop = dica.style.marginLeft = '0px';
    var d = dica.getBoundingClientRect(), m = el.getBoundingClientRect(), f = 4;
    var y = Math.max(m.top + f - d.top, Math.min(0, m.bottom - f - d.bottom));
    var x = Math.max(m.left + f - d.left, Math.min(0, m.right - f - d.right));
    dica.style.marginTop = y + 'px';
    dica.style.marginLeft = x + 'px';
  }
  // espera o leaflet posicionar o quadro antes de ajustar
  this.on('mousemove tooltipopen', function() { requestAnimationFrame(ajustar); });
}"

# Posição dos nomes das regiões no mapa
rotulos_mapa <- data.frame(
  regiao = c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"),
  lon    = c(-60, -41.5, -45, -52, -54),
  lat    = c(-4.5, -8.5, -20, -27.3, -15)
)

# Percentual de um tipo de destino em um recorte
valor_tipo <- function(tabela, recorte, tipo) {
  sum(tabela$pct[tabela$recorte == recorte & tabela$destino == tipo])
}

estilo_gestao <- tags$style(HTML("
  .tela-gestao, .tela-gestao h2, .tela-gestao h3, .tela-gestao table { color:#1b3a1f; }
  .tela-gestao h2 { font-size:1.7rem; }
  .tela-gestao h3 { font-size:1.3rem; margin:2rem 0 .5rem; }
  .tela-gestao table { font-size:.82rem; }
  .tela-gestao table > :not(caption) > * > * { padding:.4rem .35rem; }
  .tela-gestao td:nth-child(-n+2) { white-space:nowrap; }
  .tela-gestao .radio-inline { margin-right:1rem; }
  .tela-gestao .leitura { max-width:50em; }
  .tela-gestao .fonte { color:#4c6650; font-size:.85rem; margin-top:.75rem; }
  .grafico { background:#fff; border:1px solid #cddbd0; border-radius:10px;
             padding:1rem 1.25rem; height:100%; }
  .grafico h4 { font-size:1rem; font-weight:700; margin:0; color:#1b3a1f; }
  .grafico .unidade { color:#4c6650; font-size:.85rem; margin-bottom:.75rem; }
  .linha { display:grid; grid-template-columns:6.5rem 1fr 3.2rem; gap:.6rem;
           align-items:center; height:32px; font-size:.9rem; }
  .linha.empilhada { grid-template-columns:6.5rem 1fr; }
  .linha.ativa { font-weight:700; }
  .linha .numero { text-align:right; font-variant-numeric:tabular-nums; }
  .trilho { height:20px; }
  .barra { height:20px; background:#a9c9b0; border-radius:0 4px 4px 0; min-width:2px; }
  .linha.ativa .barra { background:#2f7d46; }
  .pilha { display:flex; gap:2px; height:24px; }
  .pilha div { border-radius:3px; font-size:.8rem; line-height:24px; padding-left:6px;
               color:#fff; white-space:nowrap; font-weight:400; min-width:0; }
  .linha.resposta { grid-template-columns:6.5rem 1fr 7.5rem; }
  #mapa_brasil { background:#fff; border:1px solid #cddbd0; border-radius:10px; }
  #mapa_brasil { isolation:isolate; }
  #mapa_brasil .leaflet-bottom { z-index:-1; }  /* legenda atrás do quadro */
  #mapa_brasil .leaflet-interactive { cursor:pointer; }
  .leaflet-tooltip.rotulo-regiao { background:rgba(255,255,255,.88) !important;
             border:0; border-radius:4px; box-shadow:none; padding:2px 6px;
             text-align:center; line-height:1.25; font-size:.8rem; color:#10240f; }
  .leaflet-tooltip.dica-estado { font-size:.75rem; line-height:1.3; color:#1b3a1f; padding:6px 8px;
             border:1px solid #cddbd0; pointer-events:none; }
  .leaflet-tooltip.dica-estado::before { display:none; }
  .tela-gestao .dica-estado table { margin:3px 0 0; font-size:.75rem; line-height:1.3; }
  .tela-gestao .dica-estado table > tbody > tr > * { padding:0 0 0 10px; text-align:right; }
  .tela-gestao .dica-estado table > tbody > tr > :first-child { padding-left:0; text-align:left; }
  .tela-gestao .dica-estado table > tbody > tr > :last-child { color:#4c6650; font-weight:400; }
  .legenda { display:flex; flex-wrap:wrap; gap:.25rem 1rem; font-size:.85rem;
             margin-bottom:.5rem; }
  .legenda i { display:inline-block; width:12px; height:12px; border-radius:3px;
               margin-right:.4rem; vertical-align:-1px; }
"))

# Gráfico de barras horizontais, uma barra por recorte
grafico_barras <- function(titulo, unidade, coluna, ativo, casas = 1, maximo = NULL) {
  valores <- regioes_ind[[coluna]]
  if (is.null(maximo)) maximo <- max(valores)
  div(
    class = "grafico",
    h4(titulo), div(class = "unidade", unidade),
    lapply(seq_along(recortes), function(i) {
      div(
        class = paste("linha", if (recortes[i] == ativo) "ativa"),
        title = paste0(recortes[i], ": ", numero(valores[i], casas), " (", unidade, ")"),
        div(recortes[i]),
        div(class = "trilho",
            div(class = "barra", style = sprintf("width:%.2f%%", 100 * valores[i] / maximo))),
        div(class = "numero", numero(valores[i], casas))
      )
    })
  )
}

# Quantos municípios de cada recorte responderam ao SINISA
painel_resposta <- function(ativo) {
  i <- match(ativo, recortes)
  div(
    class = "grafico",
    h4("Municípios que responderam ao SINISA 2024"),
    div(class = "unidade", "municípios com dados, do total de cada região"),
    lapply(seq_along(recortes), function(k) {
      pct <- regioes_ind$resposta_pct[k]
      div(
        class = paste("linha resposta", if (k == i) "ativa"),
        title = paste0(recortes[k], ": ", numero(pct, 1), "% dos municípios"),
        div(recortes[k]),
        div(class = "trilho", div(class = "barra", style = sprintf("width:%.2f%%", pct))),
        div(class = "numero", numero(regioes_ind$n_municipios[k]), "de",
            numero(regioes_ind$total_municipios[k]))
      )
    }),
    p(style = "margin:1rem 0 0;",
      paste0(ativo, ": ", numero(regioes_ind$resposta_pct[i], 1),
             "% dos municípios responderam. Neles vivem ",
             numero(regioes_ind$resposta_pop_pct[i], 1), "% da população ",
             if (ativo == "Brasil") "do país." else "da região."))
  )
}

# Barras empilhadas da disposição final. O número só aparece se couber na faixa.
tipos_disp <- c("Aterro sanitário", "Aterro controlado", "Lixão ou vazadouro")
cores_disp <- c("#2f7d46", "#d99a1c", "#b5442e")
texto_disp <- c("#ffffff", "#1b1b1b", "#ffffff")

grafico_disposicao <- function(ativo) {
  div(
    class = "grafico",
    h4("Disposição final"),
    div(class = "unidade", "% da massa levada direto a aterros ou lixões"),
    div(class = "legenda",
        lapply(1:3, function(k) {
          span(tags$i(style = paste0("background:", cores_disp[k])), tipos_disp[k])
        })),
    lapply(recortes, function(r) {
      pct <- sapply(tipos_disp, function(tipo) valor_tipo(regioes_disp, r, tipo))
      div(
        class = paste("linha empilhada", if (r == ativo) "ativa"),
        div(r),
        div(class = "pilha",
            lapply(which(pct > 0), function(k) {
              div(style = sprintf("flex:%.3f 1 0; background:%s; color:%s;%s", pct[k],
                                  cores_disp[k], texto_disp[k],
                                  if (pct[k] < 12) "padding:0;" else ""),
                  title = paste0(r, ", ", tipos_disp[k], ": ", numero(pct[k], 1), "%"),
                  if (pct[k] >= 12) paste0(numero(pct[k]), "%"))
            }))
      )
    })
  )
}

# Número de destaque do recorte escolhido, com o Brasil como referência
destaque_regiao <- function(titulo, valor, referencia, ativo, casas, unidade) {
  indicador(
    titulo, paste0(numero(valor, casas), if (unidade == "%") "%"),
    paste0(if (unidade != "%") unidade,
           if (unidade != "%" && ativo != "Brasil") " | ",
           if (ativo != "Brasil") paste0("Brasil: ", numero(referencia, casas),
                                         if (unidade == "%") "%"))
  )
}

painel_gestao <- function(ativo) {
  aterro <- function(r) valor_tipo(regioes_disp, r, "Aterro sanitário")
  lixao  <- function(r) numero(valor_tipo(regioes_disp, r, "Lixão ou vazadouro"), 1)
  pct    <- function(r, coluna) paste0(numero(valor_ind(r, coluna), 1), "%")
  goiania <- dados_sinisa$nota_goiania
  duas_colunas <- breakpoints(sm = 12, lg = 6)
  
  tagList(
    layout_columns(
      col_widths = breakpoints(sm = 6, xl = 3),
      destaque_regiao("Massa coletada", valor_ind(ativo, "massa_kg_hab_dia"),
                      valor_ind("Brasil", "massa_kg_hab_dia"), ativo, 2, "kg/hab/dia"),
      destaque_regiao("População com coleta", valor_ind(ativo, "coleta_pct"),
                      valor_ind("Brasil", "coleta_pct"), ativo, 1, "%"),
      destaque_regiao("População com coleta seletiva", valor_ind(ativo, "seletiva_pct"),
                      valor_ind("Brasil", "seletiva_pct"), ativo, 1, "%"),
      destaque_regiao("Disposição em aterro sanitário", aterro(ativo),
                      aterro("Brasil"), ativo, 1, "%")
    ),
    
    h3("Quanto se coleta e para onde vai"),
    p(class = "leitura",
      paste0("A maior desigualdade está no destino: os lixões recebem ", lixao("Norte"),
             "% da massa no Norte e ", lixao("Nordeste"), "% no Nordeste, contra ",
             lixao("Sul"), "% no Sul.")),
    layout_columns(
      col_widths = duas_colunas,
      grafico_barras("Massa coletada por habitante", "kg/hab/dia",
                     "massa_kg_hab_dia", ativo, casas = 2),
      grafico_disposicao(ativo)
    ),
    p(class = "fonte",
      paste0("O valor do Centro-Oeste é puxado por Goiânia, que declara ",
             numero(goiania$goiania_kg, 1), " kg/hab/dia. Sem ela, a região teria ",
             numero(goiania$centro_oeste_sem, 2), " kg/hab/dia.")),
    
    h3("Quem é atendido pela coleta"),
    p(class = "leitura",
      paste0("A coleta chega à maior parte da população em todas as regiões. A coleta
             seletiva, não: atende ", pct("Sul", "seletiva_pct"), " no Sul e ",
             pct("Nordeste", "seletiva_pct"), " no Nordeste.")),
    layout_columns(
      col_widths = duas_colunas,
      grafico_barras("Coleta de resíduos", "% da população atendida",
                     "coleta_pct", ativo, maximo = 100),
      grafico_barras("Coleta seletiva", "% da população atendida",
                     "seletiva_pct", ativo, maximo = 100)
    ),
    
    h3("Quanto se recupera"),
    p(class = "leitura",
      paste0("Mesmo com coleta seletiva, pouco material volta para a cadeia
             produtiva: ", pct("Brasil", "recuperacao_pct"), " da massa no Brasil e ",
             pct("Sul", "recuperacao_pct"), " no Sul, a região que mais recupera.")),
    layout_columns(
      col_widths = duas_colunas,
      grafico_barras("Resíduos recuperados", "% da massa coletada",
                     "recuperacao_pct", ativo),
      grafico_barras("Catadores organizados",
                     "por 100 mil habitantes, em cooperativas ou associações",
                     "catadores_100mil_hab", ativo)
    )
  )
}

tela_gestao <- tabPanel(
  title = titulo_gestao,
  estilo_gestao,
  
  div(
    class = "tela-gestao",
    h2("Como o Brasil gerencia seus resíduos sólidos urbanos?"),
    p(class = "leitura",
      "Indicadores do SINISA 2024 para o país e suas cinco regiões. Clique em uma
      região do mapa, ou escolha abaixo, para destacá-la em toda a tela."),
    radioButtons("gestao_recorte", "Destacar:", choices = recortes, inline = TRUE),
    
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = 6),
      leafletOutput("mapa_brasil", height = 460),
      uiOutput("gestao_resposta")
    ),
    p(class = "fonte",
      "Passe o mouse sobre um estado (no celular, toque nele) para ver seus
      indicadores. Limites: IBGE 2020."),
    
    uiOutput("gestao_painel"),
    
    h3("Tabela síntese"),
    div(class = "table-responsive", tableOutput("gestao_tabela")),
    p(class = "fonte",
      "Fonte: SINISA 2024, soma dos dados declarados pelos municípios que
      responderam. Não é uma estimativa para o país inteiro: a resposta foi menor no
      Nordeste. A massa de São José dos Campos (SP) foi corrigida, porque consta dez
      vezes maior na fonte. A disposição final não inclui o que passa antes por
      transbordo.")
  )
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
  observeEvent(input$ir_gestao,      updateNavbarPage(session, "telas", titulo_gestao))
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
      "Município"           = municipios,
      "População"           = numero(resumo(municipios, "populacao")),
      "RSU (t/ano)"         = numero(resumo(municipios, "massa_rsu_t_ano")),
      "RSU (kg/hab/dia)"    = numero(resumo(municipios, "massa_kg_hab_dia"), 2),
      "Coleta seletiva (%)" = numero(resumo(municipios, "seletiva_pct"), 1),
      check.names = FALSE
    )
  }, align = "lrrrr", width = "100%")
  
  # Tela 2: Gestão do RSU no Brasil
  output$gestao_painel   <- renderUI(painel_gestao(input$gestao_recorte))
  output$gestao_resposta <- renderUI(painel_resposta(input$gestao_recorte))
  
  output$mapa_brasil <- renderLeaflet({
    faixas <- c(0, 70, 80, 90, 100)
    pal <- colorBin(c("#d3e6d7", "#8fbf9b", "#5c9d6d", "#2f7d46"),
                    domain = c(0, 100), bins = faixas)
    dica <- lapply(seq_len(nrow(estados_mapa)), dica_estado)
    i <- match(rotulos_mapa$regiao, recortes)
    nomes <- sprintf("<b>%s</b><br>%s municípios", rotulos_mapa$regiao,
                     numero(regioes_ind$n_municipios[i])) |>
      lapply(HTML)
    
    leaflet(estados_mapa, options = leafletOptions(
      scrollWheelZoom = FALSE, zoomSnap = 0.25, minZoom = 3, maxZoom = 7,
      attributionControl = FALSE)) |>
      fitBounds(-74, -33.8, -34.8, 5.3) |>
      addPolygons(layerId = ~abbrev_state, label = dica,
                  labelOptions = labelOptions(className = "dica-estado", offset = c(12, 0)),
                  fillColor = ~pal(pct), fillOpacity = 1, color = "#ffffff", weight = 1,
                  highlightOptions = highlightOptions(color = "#1b3a1f", weight = 3)) |>
      addPolylines(data = brasil_mapa$regioes, color = "#4c6650", weight = 1.5,
                   opacity = 1, options = pathOptions(interactive = FALSE)) |>
      addLabelOnlyMarkers(data = rotulos_mapa, lng = ~lon, lat = ~lat, label = nomes,
                          labelOptions = labelOptions(noHide = TRUE, direction = "center",
                                                      className = "rotulo-regiao")) |>
      addLegend("bottomleft", colors = pal(c(65, 75, 85, 95)),
                labels = c("menos de 70%", "70 a 80%", "80 a 90%",
                           "90% ou mais"),
                title = "Municípios que<br>responderam", opacity = 1) |>
      htmlwidgets::onRender(ajustar_dica)
  })
  
  # Clicar em um estado seleciona a região dele; clicar de novo volta ao Brasil
  observeEvent(input$mapa_brasil_shape_click, {
    uf <- input$mapa_brasil_shape_click$id
    regiao <- estados_mapa$regiao[match(uf, estados_mapa$abbrev_state)]
    req(!is.na(regiao))
    if (regiao == input$gestao_recorte) regiao <- "Brasil"
    updateRadioButtons(session, "gestao_recorte", selected = regiao)
  })
  
  # Contorno mais forte na região selecionada
  observeEvent(input$gestao_recorte, {
    mapa <- leafletProxy("mapa_brasil") |> clearGroup("selecionada")
    contorno <- brasil_mapa$regioes[brasil_mapa$regioes$name_region == input$gestao_recorte, ]
    if (nrow(contorno) > 0) {
      addPolylines(mapa, data = contorno, group = "selecionada", color = "#10240f",
                   weight = 4, opacity = 1, options = pathOptions(interactive = FALSE))
    }
  }, ignoreInit = TRUE)
  
  output$gestao_tabela <- renderTable({
    data.frame(
      "Recorte"                      = recortes,
      "Municípios que responderam"   = paste(numero(regioes_ind$n_municipios), "de",
                                             numero(regioes_ind$total_municipios)),
      "População representada (%)"   = numero(regioes_ind$resposta_pop_pct, 1),
      "Massa (mil t/ano)"            = numero(regioes_ind$massa_rsu_t_ano / 1000),
      "Massa (kg/hab/dia)"           = numero(regioes_ind$massa_kg_hab_dia, 2),
      "Coleta (%)"                   = numero(regioes_ind$coleta_pct, 1),
      "Coleta seletiva (%)"          = numero(regioes_ind$seletiva_pct, 1),
      "Recuperado (%)"               = numero(regioes_ind$recuperacao_pct, 1),
      "Catadores por 100 mil hab."   = numero(regioes_ind$catadores_100mil_hab, 1),
      "Aterro sanitário (%)"         = numero(sapply(recortes, function(r)
        valor_tipo(regioes_disp, r, "Aterro sanitário")), 1),
      "Aterro controlado (%)"        = numero(sapply(recortes, function(r)
        valor_tipo(regioes_disp, r, "Aterro controlado")), 1),
      "Lixão (%)"                    = numero(sapply(recortes, function(r)
        valor_tipo(regioes_disp, r, "Lixão ou vazadouro")), 1),
      "Passa por transbordo (%)"     = numero(sapply(recortes, function(r)
        valor_tipo(regioes_dest, r, "Transbordo")), 1),
      check.names = FALSE
    )
  }, align = paste0("l", strrep("r", 12)), width = "100%")
  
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
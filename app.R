# Painel do TG: Gerenciamento de Resíduos Sólidos no ABC Paulista
# Casca das 5 telas. Procure por "PREENCHER" para achar o que falta.
#
# Para publicar:
# setwd('C:/Users/bianc/OneDrive - Universidade Federal do ABC/TG_Programação')
# rsconnect::writeManifest(appFiles = c("app.R", "abc.rds", "sinisa.rds", "brasil.rds", "mapa_abc.rds",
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
resumo_energia_abc <- with(dados_sinisa$energia_ABC,
                           incineracao_gwh[recorte == "ABC (4 municípios)"])

# Contornos dos estados e regiões, gerados por Análise/Mapa_Brasil.R
brasil_mapa <- readRDS("brasil.rds")

# Nome da tela 2, usado também pelo atalho da tela inicial
titulo_gestao <- "Gestão do RSU no Brasil"

municipios <- c("Santo André", "São Bernardo do Campo",
                "São Caetano do Sul", "Mauá")

# Fotos e logo ficam na pasta imagens/
addResourcePath("imagens", "imagens")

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
      indicador("Potencial energético teórico",
                paste(numero(resumo_energia_abc), "GWh"),
                "por ano, em calor, se tudo fosse incinerado")
    ),
    p(class = "fonte", "Fonte: SINISA 2024, soma dos quatro municípios. Potencial
      calculado pelo modelo de Drudi et al. (2019), sem eficiência de conversão."),
    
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
# Os números vêm do sinisa.rds. O cálculo e os parâmetros estão na seção 8 de
# Análise/Analise_Dados_SINISA.R.
energia          <- dados_sinisa$energia_ABC          # uma linha por recorte
energia_fracoes  <- dados_sinisa$energia_fracoes_ABC  # % por tipo de resíduo
energia_par      <- dados_sinisa$energia_parametros_ABC
recorte_abc      <- "ABC (4 municípios)"

# Valor de um recorte: valor_energia("Mauá", "metano_gwh")
valor_energia <- function(recorte, coluna) {
  energia[[coluna]][match(recorte, energia$recorte)]
}

# Nome com asterisco quando a composição do município é estimada
nome_energia <- function(recorte) {
  estimada <- valor_energia(recorte, "composicao_estimada") & recorte != recorte_abc
  paste0(recorte, ifelse(estimada, "*", ""))
}

estilo_energia <- tags$style(HTML("
  .linha.municipio { grid-template-columns:10.5rem 1fr 3.2rem; }
  .linha.fracao { grid-template-columns:8.5rem 1fr 3.2rem; }
  .trilho.faixa { position:relative; }
  .faixa .extremos { position:absolute; top:5px; height:10px; border:solid #10240f;
                     border-width:0 2px; }
  .faixa .extremos::after { content:''; position:absolute; left:0; right:0; top:4px;
                     height:2px; background:#10240f; }
  @media (max-width: 575px) {
    .linha.municipio { grid-template-columns:6.5rem 1fr 3rem; height:auto;
                       min-height:42px; line-height:1.2; }
  }
"))

# Barras por município. As duas rotas de energia usam a mesma escala, para que os
# gráficos possam ser comparados. minimo e maximo (opcionais) desenham a faixa.
escala_gwh <- max(energia$incineracao_max_gwh[energia$recorte != recorte_abc])

grafico_energia <- function(titulo, unidade, coluna, ativo, minimo = NULL, maximo = NULL,
                            escala = escala_gwh, medida = "GWh/ano", divisor = 1) {
  div(
    class = "grafico",
    h4(titulo), div(class = "unidade", unidade),
    lapply(municipios, function(m) {
      valor <- valor_energia(m, coluna) / divisor
      faixa <- if (!is.null(minimo)) c(valor_energia(m, minimo), valor_energia(m, maximo))
      div(
        class = paste("linha municipio", if (ativo %in% c(m, recorte_abc)) "ativa"),
        title = paste0(m, ": ", numero(valor), " ", medida,
                       if (!is.null(faixa)) paste0(" (de ", numero(faixa[1]), " a ",
                                                   numero(faixa[2]), ")")),
        div(nome_energia(m)),
        div(class = "trilho faixa",
            div(class = "barra", style = sprintf("width:%.2f%%", 100 * valor / escala)),
            if (!is.null(faixa)) {
              div(class = "extremos",
                  style = sprintf("left:%.2f%%; width:%.2f%%", 100 * faixa[1] / escala,
                                  100 * diff(faixa) / escala))
            }),
        div(class = "numero", numero(valor))
      )
    })
  )
}

# Barras por tipo de resíduo do recorte escolhido, na ordem da composição
grafico_fracoes <- function(titulo, unidade, coluna, ativo) {
  dados <- energia_fracoes[energia_fracoes$recorte == ativo, ]
  dados <- dados[order(-dados$massa_pct), ]
  escala <- max(energia_fracoes[c("massa_pct", "calor_pct", "metano_pct")])
  div(
    class = "grafico",
    h4(titulo), div(class = "unidade", unidade),
    lapply(seq_len(nrow(dados)), function(i) {
      valor <- dados[[coluna]][i]
      div(
        class = "linha fracao",
        title = paste0(dados$componente[i], ": ", numero(valor, 1), "%"),
        div(as.character(dados$componente[i])),
        div(class = "trilho",
            if (valor > 0) div(class = "barra", style = sprintf(
              "background:#2f7d46; width:%.2f%%", 100 * valor / escala))),
        div(class = "numero", if (valor > 0) numero(valor, 1) else "–")
      )
    })
  )
}

painel_energia <- function(ativo) {
  v <- function(coluna, casas = 0) numero(valor_energia(ativo, coluna), casas)
  peso <- function(componente, coluna) {
    linha <- energia_fracoes$recorte == ativo & energia_fracoes$componente == componente
    paste0(numero(energia_fracoes[[coluna]][linha]), "%")
  }
  
  tagList(
    layout_columns(
      col_widths = breakpoints(sm = 6, xl = 3),
      indicador("Massa coletada", v("massa_rsu_t_ano"), "toneladas de RSU por ano"),
      indicador("Poder calorífico (LHV)", v("lhv_mj_kg", 2),
                paste0("MJ/kg | ", v("lhv_min", 2), " a ", v("lhv_max", 2),
                       " conforme a umidade")),
      indicador("Incineração", v("incineracao_gwh"),
                paste0("GWh/ano de calor | ", v("incineracao_min_gwh"), " a ",
                       v("incineracao_max_gwh"))),
      indicador("Metano em aterro", v("metano_gwh"),
                paste0("GWh/ano de calor | ",
                       numero(valor_energia(ativo, "metano_m3") / 1e6, 1),
                       " milhões de m³ de CH₄"))
    ),
    
    h3("Quanta energia em cada município"),
    p(class = "leitura",
      paste0("São Bernardo do Campo concentra ",
             numero(100 * valor_energia("São Bernardo do Campo", "incineracao_gwh") /
                      valor_energia(recorte_abc, "incineracao_gwh")),
             "% do potencial de incineração porque coleta mais resíduos. Por
             quilo, é Santo André que tem o maior poder calorífico: ",
             numero(valor_energia("Santo André", "lhv_mj_kg"), 2), " MJ/kg, contra ",
             numero(valor_energia("São Bernardo do Campo", "lhv_mj_kg"), 2), ".")),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = 6),
      grafico_energia("Incineração", "GWh/ano de calor; o traço mostra a faixa conforme a umidade",
                      "incineracao_gwh", ativo, "incineracao_min_gwh", "incineracao_max_gwh"),
      grafico_energia("Metano em aterro", "GWh/ano de calor, na mesma escala da incineração",
                      "metano_gwh", ativo)
    ),
    p(class = "fonte",
      "* Composição estimada pela média de Santo André e São Bernardo do Campo,
      ponderada pela massa coletada. Leia o resultado como ordem de grandeza. As
      duas rotas são alternativas e não devem ser somadas."),
    p(class = "fonte",
      paste0("O metano depende da edição do método do IPCC. Aqui valem os parâmetros de
             2006, mais conservadores. Com os de 1996, o valor (", ativo, ") passaria de ",
             v("metano_gwh"), " para ", v("metano_1996_gwh"), " GWh/ano. O cálculo conta
             de uma vez todo o metano que os resíduos de um ano liberariam ao longo de
             décadas: não é a produção anual de um aterro.")),
    
    h3("De quais resíduos vem a energia"),
    p(class = "leitura",
      paste0("Os plásticos são ", peso("Plásticos", "massa_pct"), " da massa e ",
             peso("Plásticos", "calor_pct"), " do calor da queima, mas não geram metano.
             No aterro, a energia vem dos alimentos e verdes (",
             peso("Alimentos e verdes", "metano_pct"), ") e dos papéis (",
             peso("Papéis", "metano_pct"), ").")),
    layout_columns(
      col_widths = breakpoints(sm = 12, xl = 4),
      grafico_fracoes("O que há no lixo", "% da massa", "massa_pct", ativo),
      grafico_fracoes("O que gera calor na queima", "% do calor, antes do desconto da umidade",
                      "calor_pct", ativo),
      grafico_fracoes("O que gera metano no aterro", "% do carbono degradável",
                      "metano_pct", ativo)
    ),
    p(class = "fonte",
      "O traço (–) indica fração que não conta no modelo: vidros, metais e “outros”
      nas duas rotas, e plásticos no metano. O SINISA não separa resíduos sanitários
      nem madeira."),
    
    h3("O que acontece se o metano não for aproveitado"),
    p(class = "leitura",
      paste0("Sem captura do gás, os resíduos coletados em um ano nos quatro municípios
             emitiriam o equivalente a ",
             numero(valor_energia(recorte_abc, "emissao_t_co2e") / 1000),
             " mil toneladas de CO₂. O aterro Lara, em Mauá, já gera eletricidade com
             biogás, então a emissão efetiva tende a ser menor.")),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(6, 3, 3)),
      grafico_energia("Emissão potencial", "mil toneladas de CO₂ equivalente por ano",
                      "emissao_t_co2e", ativo, medida = "mil t CO₂e/ano", divisor = 1000,
                      escala = max(valor_energia(municipios, "emissao_t_co2e")) / 1000),
      indicador("Metano gerado", v("ch4_gerado_t"), "toneladas de CH₄ por ano"),
      indicador("Metano emitido", v("ch4_emitido_t"),
                "toneladas de CH₄ por ano, descontada a oxidação na cobertura do aterro")
    )
  )
}

tela_energia <- tabPanel(
  title = "Potencial Energético",
  estilo_energia,
  
  div(
    class = "tela-gestao",
    h2("Quanta energia poderia ser recuperada dos resíduos do ABC?"),
    p(class = "leitura",
      "Estimativa para duas rotas: queimar os resíduos ou aproveitar o metano que eles
      geram no aterro. É o potencial teórico, a energia bruta contida nos resíduos: uma
      usina real aproveitaria só uma parte dela."),
    radioButtons("energia_recorte", "Destacar:", choices = c(recorte_abc, municipios),
                 inline = TRUE),
    uiOutput("energia_painel"),
    
    h3("Tabela síntese"),
    div(class = "table-responsive", tableOutput("energia_tabela")),
    h3("Parâmetros usados"),
    div(class = "table-responsive", tableOutput("energia_parametros")),
    p(class = "fonte",
      "Fonte: massa e composição do SINISA 2024. Poder calorífico pelo modelo de Drudi
      et al. (2019). Metano e emissões pelo método do IPCC (1996; 2006; 2013). A umidade foi medida só em
      Santo André e aplicada aos quatro municípios.")
  )
)


# Tela 4: Mapa (objetivo específico 3) ----------------------------------
# Unidades: sinisa.rds. Áreas de Santo André (SIGA): mapa_abc.rds, gerado por
# Análise/Mapa_ABC.R.
unidades  <- dados_sinisa$unidades_ABC
origens   <- dados_sinisa$unidades_origem_ABC
setores   <- readRDS("mapa_abc.rds")$setores
centro_sa <- readRDS("mapa_abc.rds")$centro_sa
ecopontos <- table(unidades$municipio[unidades$tipo == "Ecoponto"])
origem_lara <- origens[origens$unidade == "Aterro Lara", ]

# Desloca um pouco, só no desenho, as unidades que dividem o mesmo ponto
desvio <- ave(seq_len(nrow(unidades)), unidades$lat, unidades$lon, FUN = seq_along) - 1
unidades$lat_mapa <- unidades$lat - 0.004 * (desvio > 0)
unidades$lon_mapa <- unidades$lon + c(0, -0.005, 0, 0.005)[desvio + 1]

tipos_unidade <- data.frame(
  tipo = c("Aterro sanitário", "Triagem de recicláveis", "Entulho e volumosos", "Ecoponto"),
  cor  = c("#c0392b", "#2a78d6", "#e0a100", "#4a3aa7"),
  raio = c(12, 8, 8, 5)
)
camada_fluxo   <- "Ligação com o aterro"
camada_setores <- "Setores de coleta seletiva (Santo André)"

# Indicadores que podem colorir os municípios: coluna, casas decimais e unidade
indicadores_mapa <- list(
  "Massa coletada"           = list("massa_rsu_t_ano", 0, " t/ano"),
  "Massa por habitante"      = list("massa_kg_hab_dia", 2, " kg/hab/dia"),
  "Coleta seletiva"          = list("seletiva_pct", 1, "% da população"),
  "Resíduos recuperados"     = list("recuperacao_pct", 1, "% da massa"),
  "Potencial da incineração" = list("incineracao_gwh", 0, " GWh/ano"),
  "Potencial do metano"      = list("metano_gwh", 0, " GWh/ano")
)
valor_mapa <- function(municipio, coluna) {
  if (coluna %in% names(energia)) valor_energia(municipio, coluna) else resumo(municipio, coluna)
}

# Aterro que recebe os resíduos de cada município e a massa enviada
aterros_mapa <- unidades[unidades$tipo == "Aterro sanitário", ]
envio <- origens[origens$id %in% aterros_mapa$id & origens$no_estudo, ]
envio <- envio[match(abc$name_muni, envio$origem), ]
centros <- suppressWarnings(st_coordinates(st_point_on_surface(st_geometry(abc))))

# Posição dos nomes, fora de onde há unidades
rotulos_abc <- data.frame(
  municipio = municipios,
  lon = c(-46.36, -46.55, -46.6, -46.41),
  lat = c(-23.765, -23.845, -23.612, -23.628)
)
rotulos_abc <- rotulos_abc[match(abc$name_muni, rotulos_abc$municipio), ]

balao_municipio <- function(m) {
  linha <- function(nome, valor) paste0("<br>", nome, ": <b>", valor, "</b>")
  e <- envio[match(m, envio$origem), ]
  paste0(
    "<b>", m, "</b>",
    linha("População", numero(resumo(m, "populacao"))),
    linha("Massa coletada", paste(numero(resumo(m, "massa_rsu_t_ano")), "t/ano")),
    linha("Por habitante", paste(numero(resumo(m, "massa_kg_hab_dia"), 2), "kg/dia")),
    linha("População com coleta", paste0(numero(resumo(m, "coleta_pct"), 1), "%")),
    linha("Com coleta seletiva", paste0(numero(resumo(m, "seletiva_pct"), 1), "%")),
    linha("Massa recuperada", paste0(numero(resumo(m, "recuperacao_pct"), 1), "%")),
    linha("Destino final", e$unidade),
    linha("Incineração", paste(numero(valor_energia(m, "incineracao_gwh")), "GWh/ano")),
    linha("Metano", paste(numero(valor_energia(m, "metano_gwh")), "GWh/ano"))
  )
}

balao_unidade <- function(u) {
  campo <- function(nome, valor) ifelse(is.na(valor), "", paste0("<br>", nome, ": ", valor))
  paste0("<b>", u$nome, "</b><br>", u$tipo, ", ", u$municipio,
         campo("Endereço", u$endereco),
         campo("Horário", u$horario),
         campo("Recebe de", u$atende),
         campo("Recebeu em 2024", ifelse(is.na(u$recebido_t_ano), NA,
                                         paste(numero(u$recebido_t_ano), "t"))),
         "<br><small>Posição: ", u$posicao, "</small>")
}

# Pinta os municípios pelo indicador escolhido e escreve o valor sobre cada um
colorir_municipios <- function(mapa, indicador) {
  if (is.null(indicador)) indicador <- names(indicadores_mapa)[1]
  escolha <- indicadores_mapa[[indicador]]
  valores <- valor_mapa(abc$name_muni, escolha[[1]])
  pal <- colorNumeric(c("#d3e6d7", "#2f7d46"), domain = c(0, max(valores)))
  rotulos <- lapply(paste0("<b>", abc$name_muni, "</b><br>",
                           numero(valores, escolha[[2]]), escolha[[3]]), HTML)
  mapa |>
    addPolygons(data = abc, group = "municipios", fillColor = pal(valores),
                fillOpacity = 0.65, color = "#1b3a1f", weight = 1.5,
                options = pathOptions(pane = "municipios"),
                popup = unname(sapply(abc$name_muni, balao_municipio)),
                highlightOptions = highlightOptions(weight = 3)) |>
    addLabelOnlyMarkers(lng = rotulos_abc$lon, lat = rotulos_abc$lat, group = "municipios",
                        label = rotulos,
                        labelOptions = labelOptions(noHide = TRUE, direction = "center",
                                                    className = "rotulo-municipio"))
}

estilo_mapa <- tags$style(HTML("
  #mapa_abc { background:#fff; border:1px solid #cddbd0; border-radius:10px; }
  .leaflet-tooltip.rotulo-municipio { background:rgba(255,255,255,.88) !important;
             border:0; border-radius:4px; box-shadow:none; padding:2px 6px;
             text-align:center; line-height:1.25; font-size:.8rem; color:#10240f; }
  .linha.origem { grid-template-columns:11.5rem 1fr 3.5rem; }
  #mapa_abc .leaflet-control-layers label { font-size:.85rem; margin-bottom:0; }
  #mapa_abc .bolinha { display:inline-block; width:11px; height:11px;
             border-radius:50%; margin-right:4px; vertical-align:-1px; }
"))

tela_mapa <- tabPanel(
  title = "Mapa",
  estilo_mapa,
  
  div(
    class = "tela-gestao",
    h2("Para onde vão os resíduos do ABC Paulista?"),
    p(class = "leitura",
      paste0("São Bernardo do Campo, São Caetano do Sul e Mauá levam seus resíduos ao
             aterro Lara, em Mauá. Santo André tem aterro próprio. Clique em um
             município ou em uma unidade para ver os detalhes.")),
    radioButtons("mapa_indicador", "Colorir os municípios por:",
                 choices = names(indicadores_mapa), inline = TRUE),
    leafletOutput("mapa_abc", height = 620),
    p(class = "fonte",
      paste0("As linhas ligam cada município ao aterro que usa, com espessura
             proporcional à massa; não são o trajeto dos caminhões. Ecopontos: ",
             ecopontos["Santo André"], " em Santo André (Estações de Coleta), ",
             ecopontos["São Bernardo do Campo"], " em São Bernardo do Campo e ",
             ecopontos["Mauá"], " em Mauá; São Caetano do Sul não tem. Os quatro
             municípios não declararam unidade de transbordo.")),
    
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = 6),
      div(
        h3("De onde vem o que chega ao aterro Lara"),
        p(class = "leitura",
          paste0("O aterro recebeu ", numero(sum(origem_lara$massa_t_ano) / 1000),
                 " mil toneladas em 2024. Municípios fora do estudo respondem por ",
                 numero(sum(origem_lara$pct[!origem_lara$no_estudo]), 1), "% delas.")),
        div(
          class = "grafico", style = "height:auto;",
          h4("Resíduos recebidos por município de origem"),
          div(class = "unidade", "mil toneladas em 2024"),
          div(class = "legenda",
              span(tags$i(style = "background:#2f7d46"), "Município do estudo"),
              span(tags$i(style = "background:#a9c9b0"), "Outros municípios")),
          lapply(seq_len(nrow(origem_lara)), function(i) {
            o <- origem_lara[i, ]
            div(class = paste("linha origem", if (o$no_estudo) "ativa"),
                title = paste0(o$origem, ": ", numero(o$massa_t_ano), " t (",
                               numero(o$pct, 1), "%)"),
                div(o$origem),
                div(class = "trilho", div(class = "barra", style = sprintf(
                  "width:%.2f%%", 100 * o$massa_t_ano / max(origem_lara$massa_t_ano)))),
                div(class = "numero", numero(o$massa_t_ano / 1000, 1)))
          })
        )
      ),
      div(
        h3("O que cada unidade recebe"),
        p(class = "leitura",
          paste0("As ", sum(unidades$tipo == "Triagem de recicláveis"), " centrais de
                 triagem recebem, juntas, ",
                 numero(sum(unidades$recebido_t_ano[
                   unidades$tipo == "Triagem de recicláveis"]) / 1000, 1),
                 " mil toneladas por ano, bem menos que os aterros.")),
        div(class = "table-responsive", tableOutput("mapa_tabela"))
      )
    ),
    p(class = "fonte",
      "Fontes: SINISA 2024 (aterros, triagem e massas); levantamento das autoras
      (ecopontos de São Bernardo e Mauá, aterro de Santo André); SIGA Santo André (Estações de Coleta,
      setores de coleta seletiva e Centro de Tratamento de Resíduos); IBGE 2020 (limites). As massas incluem limpeza urbana, entulho e
      volumosos.")
  )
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
  
  # Tela 3: Potencial energético
  output$energia_painel <- renderUI(painel_energia(input$energia_recorte))
  
  output$energia_tabela <- renderTable({
    r <- c(municipios, recorte_abc)
    v <- function(coluna, casas = 0) numero(valor_energia(r, coluna), casas)
    data.frame(
      "Recorte"                      = nome_energia(r),
      "RSU (t/ano)"                  = v("massa_rsu_t_ano"),
      "LHV (MJ/kg)"                  = v("lhv_mj_kg", 2),
      "Incineração (GWh/ano)"        = v("incineracao_gwh"),
      "Mínimo (GWh/ano)"             = v("incineracao_min_gwh"),
      "Máximo (GWh/ano)"             = v("incineracao_max_gwh"),
      "Metano (milhões de m³/ano)"   = numero(valor_energia(r, "metano_m3") / 1e6, 1),
      "Metano (GWh/ano)"             = v("metano_gwh"),
      "Emissão (mil t CO₂e/ano)"     = numero(valor_energia(r, "emissao_t_co2e") / 1000),
      check.names = FALSE
    )
  }, align = "lrrrrrrrr", width = "100%")
  
  output$energia_parametros <- renderTable({
    data.frame(
      "Parâmetro" = energia_par$parametro,
      "Valor"     = paste(sapply(energia_par$valor, format, decimal.mark = ","),
                          sub("–", "", energia_par$unidade)),
      "Origem"    = energia_par$origem,
      check.names = FALSE
    )
  }, align = "lrl", width = "auto")
  
  # Tela 4: Mapa
  output$mapa_abc <- renderLeaflet({
    mapa <- leaflet(abc, options = leafletOptions(scrollWheelZoom = FALSE, zoomSnap = 0.25)) |>
      fitBounds(-46.66, -23.97, -46.27, -23.595) |>
      addTiles(options = tileOptions(opacity = 0.55)) |>
      addMapPane("municipios", 405) |>
      addMapPane("setores", 410) |>
      addMapPane("fluxos", 420) |>
      addMapPane("unidades", 430)
    
    # Setores de coleta seletiva: começam escondidos
    mapa <- addPolygons(
      mapa, data = setores, group = camada_setores, color = "#2c6fa6", weight = 1.5,
      fillColor = "#2c6fa6", fillOpacity = 0.12, options = pathOptions(pane = "setores"),
      label = ~paste0("Setor ", setor, ": ", dia),
      popup = ~paste0("<b>Coleta seletiva, setor ", setor, "</b><br>", dia, ", ",
                      tolower(horario), "<br>", bairros)
    )
    
    # Área do complexo de Santo André, visível ao aproximar o mapa
    mapa <- addPolygons(
      mapa, data = centro_sa, color = "#c0392b", weight = 1.5, fillColor = "#c0392b",
      fillOpacity = 0.25, options = pathOptions(pane = "setores"), label = ~nome
    )
    
    # Linhas até o aterro, da mais larga para a mais fina
    destino <- aterros_mapa[match(envio$id, aterros_mapa$id), ]
    for (i in order(-envio$massa_t_ano)) {
      mapa <- addPolylines(
        mapa, lng = c(centros[i, 1], destino$lon[i]), lat = c(centros[i, 2], destino$lat[i]),
        group = camada_fluxo, color = "#7a2c1d", opacity = 0.75,
        weight = 2 + 10 * envio$massa_t_ano[i] / max(envio$massa_t_ano),
        options = pathOptions(pane = "fluxos"),
        label = paste0(envio$origem[i], " para o ", envio$unidade[i], ": ",
                       numero(envio$massa_t_ano[i]), " t/ano")
      )
    }
    
    # Pontos, um grupo por tipo; o nome do grupo traz a cor e serve de legenda
    nomes_grupo <- sprintf("<span class='bolinha' style='background:%s'></span>%s (%d)",
                           tipos_unidade$cor, tipos_unidade$tipo,
                           sapply(tipos_unidade$tipo, function(x) sum(unidades$tipo == x)))
    for (i in rev(seq_len(nrow(tipos_unidade)))) {
      pontos <- unidades[unidades$tipo == tipos_unidade$tipo[i], ]
      mapa <- addCircleMarkers(
        mapa, data = pontos, lng = ~lon_mapa, lat = ~lat_mapa, group = nomes_grupo[i],
        radius = tipos_unidade$raio[i], weight = 2, color = "#ffffff", opacity = 1,
        fillColor = tipos_unidade$cor[i], fillOpacity = 1,
        options = pathOptions(pane = "unidades"),
        label = ~nome, popup = balao_unidade(pontos)
      )
    }
    
    # Em tela estreita, a lista de camadas abre com um toque, para não tapar o mapa
    estreita <- isTRUE(isolate(session$clientData$output_mapa_abc_width) < 600)
    mapa |>
      addLayersControl(overlayGroups = c(nomes_grupo, camada_fluxo, camada_setores),
                       options = layersControlOptions(collapsed = estreita)) |>
      hideGroup(camada_setores) |>
      colorir_municipios(isolate(input$mapa_indicador))
  })
  
  # Troca só a cor e o rótulo dos municípios, sem redesenhar o mapa
  observeEvent(input$mapa_indicador, {
    leafletProxy("mapa_abc") |>
      clearGroup("municipios") |>
      colorir_municipios(input$mapa_indicador)
  }, ignoreInit = TRUE)
  
  output$mapa_tabela <- renderTable({
    u <- unidades[!is.na(unidades$recebido_t_ano), ]
    data.frame("Unidade" = u$nome, "Município" = u$municipio, "Tipo" = sub(" .*", "", u$tipo),
               "Recebido (t/ano)" = numero(u$recebido_t_ano), check.names = FALSE)
  }, align = "lllr", width = "100%")
}


# Junta tudo e roda
shinyApp(ui, server)
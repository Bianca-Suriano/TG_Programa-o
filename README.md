# Gerenciamento de Resíduos Sólidos Urbanos no Brasil e Potencial Teórico de Recuperação Energética: estudo de caso no ABC Paulista

Painel interativo em R Shiny do Trabalho de Graduação em Engenharia Ambiental e Urbana da Universidade Federal do ABC (UFABC).

- **Autoras:** Bianca Suriano e Gabriela Cabo Winter
- **Orientadora:** Profa. Dra. Juliana T. de Campos Leite
- **Coorientador:** Prof. Dr. Victor F. Nascimento

O painel mostra como o Brasil e suas regiões gerenciam os resíduos sólidos urbanos (RSU) e estima o potencial teórico de recuperação energética em Santo André, São Bernardo do Campo, São Caetano do Sul e Mauá. Os indicadores vêm do SINISA, ano de referência 2024.

## Pastas

| Caminho | Conteúdo |
|---|---|
| `app.R` | O painel, com cinco telas |
| `dados_app/` | Arquivos `.rds` que o painel lê, gerados pelos scripts |
| `imagens/` | Logo e foto da tela inicial |
| `Análise/` | Scripts em R que fazem os cálculos e os mapas |
| `Análise/resultados/` | Tabelas em CSV; as que terminam em `_ABC` tratam só do ABC Paulista |
| `Dados/` | Planilhas originais do SINISA e população do IBGE |
| `Dados/unidades/` | Endereços e coordenadas de aterros e ecopontos |
| `Dados/SIGA_Santo_Andre/` | Arquivos geográficos da Prefeitura de Santo André |
| `manifest.json` | Lista de pacotes e arquivos usada na publicação |

## Como abrir o painel

No R, a partir da pasta do projeto:

```r
install.packages(c("shiny", "bslib", "leaflet", "sf"))
shiny::runApp()
```

## Como refazer os cálculos

```r
install.packages(c("readxl", "dplyr", "tidyr", "jsonlite", "sf", "geobr"))
```

Depois rode, nesta ordem e com a pasta do projeto como diretório de trabalho:

1. `Análise/Analise_Dados_SINISA.R`: calcula os indicadores e o potencial energético e salva os CSV e o `sinisa.rds`.
2. `Análise/Mapa_ABC.R`: prepara as áreas de Santo André para o mapa.
3. `Análise/Mapa_Brasil.R`: baixa os contornos do Brasil (IBGE, 2020). Só é preciso se o mapa mudar.

O script `Análise/Dados_municipios_br.R` baixa a população do Censo 2022 e não é usado pelo painel.

## Fontes e método

As equações, os parâmetros, as limitações e as referências estão na tela **Metodologia e Dados** do painel.

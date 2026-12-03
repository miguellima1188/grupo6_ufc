# UFC — Trabalho Final CE302

Análise de dados e aplicativo Shiny sobre o Ultimate Fighting Championship (UFC),
desenvolvidos como trabalho final da disciplina CE302 — Elementos de Programação para Estatística.

## Links

| Entrega | Link |
|---|---|
| Aplicativo Shiny | [https://lucaskopp.shinyapps.io/ufc-analytics/](https://lucaskopp.shinyapps.io/ufc-analytics/) |
| Vídeo de apresentação | [youtu.be/MRFFSjKTkyg](https://youtu.be/MRFFSjKTkyg) |
| Relatório (HTML) | [`relatorio/relatorio_ufc.html`](relatorio/relatorio_ufc.html) |
| Declaração de uso de IA | [`docs/declaracao_ia.md`](docs/declaracao_ia.md) |

## Integrantes do grupo

| Nome | GitHub |
|---|---|
| Felipe Antunes da Silva | [@felipinas26](https://github.com/felipinas26) |
| Lucas Renan Kopp de França | [@lucaskoppdev](https://github.com/lucaskoppdev) |
| Miguel Antunes de Lima | [@miguellima1188](https://github.com/miguellima1188) |
| Rafael Aparecido Dias | [@rwdias](https://github.com/rwdias) |

## Banco de dados

**UFC Athletes and Fight Data**, publicado no TidyTuesday em 07 de julho de 2026.

Conjunto original disponível em:
https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-07

O banco é composto por cinco arquivos, guardados em `data/raw/`:

| Arquivo | Conteúdo | Registros |
|---|---|---|
| `ufc_athletes.csv` | Perfil dos atletas, atributos físicos e estatísticas de carreira | 3.145 |
| `ufc_fights.csv` | Histórico de lutas, eventos, métodos de vitória e árbitros | 8.736 |
| `ufc_rankings_dataset.csv` | Rankings divisionais e pound-for-pound ao longo do tempo | 100.477 (534 datas) |
| `ufcstats_data.csv` | Estatísticas consolidadas de striking e grappling | 4.504 |
| `ultimate_ufc_dataset.csv` | Lutas com odds de apostas e variáveis de diferença entre cantos | 7.177 |

## Objetivo do projeto

O trabalho se divide em duas entregas complementares. A primeira é um relatório
analítico em formato de artigo científico, escrito em Quarto, com análise estatística
do banco escolhido. A segunda é um aplicativo Shiny com dez abas, que apresenta os
principais resultados da análise de forma visual e interativa.

A pergunta que orienta o projeto é como atributos físicos, histórico de desempenho e
estilo de luta se associam ao resultado de uma luta no UFC. O recorte é descritivo e
associativo, sem pretensão causal.

## Estrutura do repositório

```
ufc/
├── app.R                          # ponto de entrada do app Shiny (UI e server)
├── global.R                       # pacotes, cores, tema e carga dos .rds de dados_limpos/
├── setup.R                        # prepara o ambiente: instala pacotes e confere arquivos
├── ufc.Rproj                      # projeto do RStudio
├── R/                             # módulos do app, um por aba
│   ├── aba_01_visao_geral.R
│   ├── aba_02_atletas.R
│   ├── aba_03_rankings.R
│   ├── aba_04_evolucao_ranking.R
│   ├── aba_05_estatisticas.R
│   ├── aba_06_comparador.R
│   ├── aba_07_categorias.R
│   ├── aba_08_finalizacoes.R
│   ├── aba_09_cinturao.R
│   └── aba_10_locais.R
├── scripts/                       # pipeline de dados (rodar a partir da raiz)
│   ├── 01_download.R              # baixa os CSVs do TidyTuesday para data/raw/
│   ├── 02_limpeza_ufc.R           # limpeza e criação de variáveis; grava dados_limpos/*.rds
│   └── 03_gerar_gif_cinturao.R    # gera www/cinturao_corrida.gif (gganimate)
├── data/
│   └── raw/                       # CSVs originais do TidyTuesday
├── dados_limpos/                  # dados tratados em .rds, lidos pelo app e pelo relatório
├── dados_auxiliares/
│   └── coordenadas_cidades.csv    # latitude e longitude das cidades (mapa da aba 10)
├── www/
│   └── cinturao_corrida.gif       # animação exibida na aba Cinturão
├── relatorio/
│   ├── relatorio_ufc.qmd          # documento principal em Quarto
│   ├── referencias.bib            # bibliografia em BibTeX
│   └── relatorio_ufc.html         # versão renderizada
└── docs/
    └── declaracao_ia.md           # declaração de uso de inteligência artificial
```

O relatório e o aplicativo leem os mesmos arquivos de `dados_limpos/`, o que garante que
os números e gráficos exibidos no Shiny sejam os mesmos do texto.

## Aplicativo Shiny

Link do aplicativo publicado: [https://lucaskopp.shinyapps.io/ufc-analytics/](https://lucaskopp.shinyapps.io/ufc-analytics/)

O app tem dez abas:

| # | Aba | Conteúdo |
|---|---|---|
| 1 | Visão Geral | Evolução histórica do UFC |
| 2 | Atletas | Perfil dos atletas |
| 3 | Rankings | Longevidade no ranking |
| 4 | Histórico Ranking | Trajetória histórica no ranking |
| 5 | Recordes | Maiores recordes da carreira |
| 6 | Comparador | Comparação de atletas por percentil |
| 7 | Categorias | Comparação entre categorias de peso |
| 8 | Finalizações | Raio-X dos métodos de finalização |
| 9 | Cinturão | Histórico do cinturão e animação da corrida pelo título |
| 10 | Locais & Eventos | Mapa interativo de eventos por cidade e país |

Cada aba tem seu próprio módulo em `R/aba_XX_*.R`.

## Vídeo de apresentação

Link do vídeo no YouTube: [youtu.be/MRFFSjKTkyg](https://youtu.be/MRFFSjKTkyg)

## Como reproduzir

Requisitos: R 4.4 ou superior (o `setup.R` aceita a partir do 4.1) e Quarto para renderizar o relatório.
Todos os comandos abaixo partem da **raiz do projeto** (a pasta que contém `app.R`).

**1. Preparar o ambiente.** Abra `ufc.Rproj` no RStudio e rode:

```r
source("setup.R")
```

ou, no terminal:

```bash
Rscript setup.R
```

O script instala apenas os pacotes que faltam (`shiny`, `bslib`, `tidyverse`, `plotly`, `DT`,
`leaflet`, `gganimate`, `gifski`) e confere se os arquivos de `dados_limpos/` e
`dados_auxiliares/` estão presentes.

**2. Executar o aplicativo localmente.**

```r
shiny::runApp()
```

**3. Renderizar o relatório.**

```bash
quarto render relatorio/relatorio_ufc.qmd
```

**4. (Opcional) Regenerar dados e animação.** Os `.rds` e o GIF já estão no repositório.
Para refazê-los do zero, são necessários também os pacotes `here`, `tidytuesdayR` e `lubridate`:

```r
source("scripts/01_download.R")           # baixa os CSVs para data/raw/
source("scripts/02_limpeza_ufc.R")        # gera dados_limpos/*.rds
source("scripts/03_gerar_gif_cinturao.R") # gera www/cinturao_corrida.gif
```

Observação: `02_limpeza_ufc.R` lê os CSVs diretamente do repositório do TidyTuesday
(requer internet); `01_download.R` mantém uma cópia local em `data/raw/`.

## Referências

- R for Data Science. (2026). *TidyTuesday: UFC Athletes and Fight Data*.
  https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-07
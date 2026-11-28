# ============================================================================
# SETUP: prepara o ambiente para rodar o app Shiny
# ----------------------------------------------------------------------------
# Depois de clonar o repositorio, use uma das opcoes:
#   - RStudio: abra ufc.Rproj e rode  source("setup.R")
#   - Terminal, na raiz do projeto:   Rscript setup.R
#
# Instala somente os pacotes que faltam e confere os arquivos do app.
# Os dados tratados sao lidos de dados_limpos/
# ============================================================================

local({
  # Pacotes do app.
  essenciais <- c("shiny", "bslib", "tidyverse", "plotly", "DT", "leaflet", "gganimate", "gifski")
  opcionais <- c()

  # 1. Versao do R ------------------------------------------------------------
  if (getRversion() < "4.1.0") {
    stop("Este projeto precisa de R 4.1 ou superior. Instalado: ", getRversion())
  }
  if (getRversion() < "4.4.0") {
    message("Aviso: o README recomenda R 4.4 ou superior. Instalado: ",
            getRversion())
  }

  # 2. Raiz do projeto --------------------------------------------------------
  if (!all(file.exists(c("app.R", "global.R")))) {
    stop("app.R e global.R nao encontrados em ", getwd(),
         ". Abra o ufc.Rproj ou rode o script a partir da raiz do projeto.")
  }

  # 3. Biblioteca e repositorio -----------------------------------------------
  # Se a biblioteca padrao nao permitir escrita, usa a biblioteca do usuario
  if (file.access(.libPaths()[1], mode = 2) != 0) {
    lib_usuario <- path.expand(
      strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep)[[1]][1]
    )
    dir.create(lib_usuario, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib_usuario, .libPaths()))
  }

  repos <- getOption("repos")
  if (length(repos) == 0 || any(repos == "@CRAN@")) {
    repos <- c(CRAN = "https://cloud.r-project.org")
  }
  # No Windows e no macOS, prefere binarios (evita exigir Rtools/compiladores)
  opcoes <- options(repos = repos,
                    install.packages.compile.from.source = "never")
  on.exit(options(opcoes))

  # 4. Instalacao -------------------------------------------------------------
  carrega <- function(p) requireNamespace(p, quietly = TRUE)
  todos <- c(essenciais, opcionais)
  faltando <- todos[!vapply(todos, carrega, logical(1))]

  if (length(faltando) > 0) {
    message("Instalando: ", paste(faltando, collapse = ", "))
    install.packages(faltando)
  } else {
    message("Todos os pacotes ja estao instalados.")
  }

  falhas <- essenciais[!vapply(essenciais, carrega, logical(1))]
  falhas_opc <- opcionais[!vapply(opcionais, carrega, logical(1))]

  # 5. Arquivos do app --------------------------------------------------------
  bases <- c(
    "atletas_limpo", "comparacao_categorias", "comparador_atletas",
    "disputadores_cinturao", "evolucao_anual", "kpis_gerais",
    "locais_mais_eventos", "lutas_cinturao", "lutas_eventos_limpo",
    "metodos_por_ano", "paises_mais_eventos", "raio_x_finalizacoes",
    "ranking_longevidade", "rankings_atual", "rankings_limpo",
    "ufc_lutas_completo"
  )
  rds <- file.path("dados_limpos", paste0(bases, ".rds"))
  necessarios <- c(rds, file.path("dados_auxiliares", "coordenadas_cidades.csv"))
  ausentes <- necessarios[!file.exists(necessarios)]

  le_rds <- function(arq) {
    tryCatch({ readRDS(arq); TRUE },
             error = function(e) FALSE, warning = function(w) FALSE)
  }
  existentes <- rds[file.exists(rds)]
  corrompidos <- existentes[!vapply(existentes, le_rds, logical(1))]

  # 6. Resumo -----------------------------------------------------------------
  message("\n--- Resumo ---")
  if (length(falhas_opc) > 0) {
    message("Aviso: pacotes opcionais indisponiveis: ",
            paste(falhas_opc, collapse = ", "))
  }
  if (!file.exists(file.path("www", "cinturao_corrida.gif"))) {
    message("Aviso: www/cinturao_corrida.gif nao encontrado.")
  }

  problemas <- character(0)
  if (length(falhas) > 0) {
    problemas <- c(problemas, paste("Pacotes nao instalados:",
                                    paste(falhas, collapse = ", ")))
  }
  if (length(ausentes) > 0) {
    problemas <- c(problemas, paste("Arquivos ausentes:",
                                    paste(ausentes, collapse = ", ")))
  }
  if (length(corrompidos) > 0) {
    problemas <- c(problemas, paste("Arquivos ilegiveis:",
                                    paste(corrompidos, collapse = ", ")))
  }
  if (length(problemas) > 0) {
    stop(paste(problemas, collapse = "\n"), call. = FALSE)
  }

  message("Ambiente pronto. Para rodar o app, no console do R:\n",
          "  shiny::runApp()")
})

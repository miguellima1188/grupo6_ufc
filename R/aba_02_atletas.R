aba_02_ui <- function(id) {
  ns <- NS(id)
  
  categorias <- c("Todas", sort(unique(na.omit(atletas_limpo$weight_class))))
  generos    <- c("Todos", sort(unique(na.omit(atletas_limpo$gender))))
  bases      <- c("Todas", sort(unique(na.omit(atletas_limpo$stance))))
  anos_estreia <- as.numeric(stringr::str_extract(as.character(atletas_limpo$octagon_debut), "\\d{4}"))
  anos_estreia <- anos_estreia[anos_estreia <= 2026]
  ano_min      <- min(anos_estreia, na.rm = TRUE)
  ano_max      <- 2026
  
  tagList(
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Atletas Filtrados",
        value = textOutput(ns("kpi_total")),
        p(textOutput(ns("kpi_total_sub"))),
        theme = "danger"
      ),
      value_box(
        title = "Idade Média",
        value = textOutput(ns("kpi_idade")),
        p(textOutput(ns("kpi_idade_sub"))),
        theme = "dark"
      ),
      value_box(
        title = "Altura Média",
        value = textOutput(ns("kpi_altura")),
        p(textOutput(ns("kpi_altura_sub"))),
        theme = "secondary"
      ),
      value_box(
        title = "Taxa Média de Vitória",
        value = textOutput(ns("kpi_winrate")),
        p(textOutput(ns("kpi_winrate_sub"))),
        theme = "danger"
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros",
        width = 280,
        radioButtons(
          ns("genero"),
          "Gênero:",
          choices  = c(
            "Todos"     = "Todos",
            "Masculino" = "MALE",
            "Feminino"  = "FEMALE"
          ),
          selected = "Todos"
        ),
        selectInput(
          ns("categoria"),
          "Categoria de Peso:",
          choices  = categorias,
          selected = "Todas"
        ),
        selectInput(
          ns("base"),
          "Base (Stance):",
          choices  = bases,
          selected = "Todas"
        ),
        sliderInput(
          ns("min_lutas"),
          "Mínimo de Lutas:",
          min   = 0,
          max   = 30,
          value = 5,
          step  = 1
        ),
        sliderInput(
          ns("periodo_estreia"),
          "Ano de Estreia no UFC:",
          min   = ano_min,
          max   = ano_max,
          value = c(ano_min, ano_max),
          sep   = ""
        ),
        hr(),
        radioButtons(
          ns("tipo_grafico"),
          "Visualização:",
          choices = c(
            "Altura x Envergadura"    = "fisico",
            "Distribuição de Idade"   = "idade",
            "Taxa de Vitória x Lutas" = "desempenho"
          ),
          selected = "fisico"
        ),
        tags$hr(),
        tags$small(
          class = "text-muted",
          tags$p("Nota: no gráfico de Altura x Envergadura, a linha tracejada indica a proporção 1:1 (envergadura igual à altura)."),
          tags$p("A idade registrada na base reflete a idade atual do atleta (incluindo aposentados). O filtro de até 51 anos restringe a análise à faixa competitiva histórica do UFC."),
          tags$p("Atletas mais antigos podem apresentar valores em branco por ausência de medição oficial na base histórica.")
        )
      ),
      
      card(
        card_header("Perfil dos Atletas"),
        plotlyOutput(ns("grafico_atletas"), height = "420px")
      ),
      
      card(
        card_header("Leitura rápida dos dados (segue os filtros)"),
        uiOutput(ns("leitura_rapida"))
      ),
      
      card(
        card_header("Base de Atletas Filtrados"),
        DTOutput(ns("tabela_atletas"))
      )
    )
  )
}

aba_02_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    anos_estreia_base <- as.numeric(stringr::str_extract(as.character(atletas_limpo$octagon_debut), "\\d{4}"))
    anos_estreia_base <- anos_estreia_base[anos_estreia_base <= 2026]
    ano_min_base      <- min(anos_estreia_base, na.rm = TRUE)
    ano_max_base      <- 2026
    
    dados_filtrados <- reactive({
      req(input$periodo_estreia)
      
      df <- atletas_limpo %>%
        mutate(
          height_cm   = na_if(height_cm, 0),
          reach_cm    = na_if(reach_cm, 0),
          age         = na_if(age, 0),
          stance      = if_else(is.na(stance) | stance == "", "Não informada", stance),
          ano_estreia = as.numeric(stringr::str_extract(as.character(octagon_debut), "\\d{4}")),
          ano_estreia = if_else(ano_estreia > 2026, NA_real_, ano_estreia)
        ) %>%
        filter(total_fights >= input$min_lutas)
      if (input$periodo_estreia[1] > ano_min_base || input$periodo_estreia[2] < ano_max_base) {
        df <- df %>%
          filter(
            !is.na(ano_estreia),
            ano_estreia >= input$periodo_estreia[1],
            ano_estreia <= input$periodo_estreia[2]
          )
      }
      
      if (input$categoria != "Todas") {
        df <- df %>% filter(weight_class == input$categoria)
      }
      if (input$genero != "Todos") {
        df <- df %>% filter(gender == input$genero)
      }
      if (input$base != "Todas") {
        df <- df %>% filter(stance == input$base)
      }
      
      df
    })
    
    output$kpi_total <- renderText({
      format(nrow(dados_filtrados()), big.mark = ".")
    })
    
    output$kpi_idade <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$age))) return("—")
      paste0(format(round(mean(df$age, na.rm = TRUE), 1), decimal.mark = ","), " anos")
    })
    
    output$kpi_altura <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$height_cm))) return("—")
      paste0(format(round(mean(df$height_cm, na.rm = TRUE), 1), decimal.mark = ","), " cm")
    })
    
    output$kpi_winrate <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$win_rate))) return("—")
      media <- mean(df$win_rate, na.rm = TRUE)
      if (media <= 1) media <- media * 100
      paste0(format(round(media, 1), decimal.mark = ","), "%")
    })
    
    output$kpi_total_sub <- renderText({
      df <- dados_filtrados()
      pct <- round(100 * nrow(df) / nrow(atletas_limpo), 1)
      paste0(format(pct, decimal.mark = ","), "% da base total")
    })
    
    output$kpi_idade_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$age))) return("Sem registros")
      paste0("Mín: ", min(df$age, na.rm = TRUE), " | Máx: ", max(df$age, na.rm = TRUE), " anos")
    })
    
    output$kpi_altura_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$reach_cm))) return("Sem registros")
      env_media <- round(mean(df$reach_cm, na.rm = TRUE), 1)
      paste0("Envergadura média: ", format(env_media, decimal.mark = ","), " cm")
    })
    
    output$kpi_winrate_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$total_fights))) return("Sem registros")
      media_lutas <- round(mean(df$total_fights, na.rm = TRUE), 1)
      paste0("Média de ", format(media_lutas, decimal.mark = ","), " lutas/atleta")
    })
    
    output$grafico_atletas <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Nenhum atleta encontrado com os filtros selecionados."))
      
      paleta_base <- c(
        "Orthodox"      = "#D20A0A",
        "Southpaw"      = "#1D3557",
        "Switch"        = "#D97706",
        "Open Stance"   = "#0F766E",
        "Sideways"      = "#7C3AED",
        "Não informada" = "#94A3B8"
      )
      
      if (input$tipo_grafico == "fisico") {
        df_plot <- df %>% filter(!is.na(height_cm), !is.na(reach_cm))
        validate(need(nrow(df_plot) > 0, "Sem registros com altura e envergadura para esses filtros."))
        
        p <- ggplot(
          df_plot,
          aes(
            x     = height_cm,
            y     = reach_cm,
            color = stance,
            text  = paste0(
              "<b>", name, "</b>",
              "<br>Categoria: ", weight_class,
              "<br>Base: ", stance,
              "<br>Altura: ", format(height_cm, decimal.mark = ","), " cm",
              "<br>Envergadura: ", format(reach_cm, decimal.mark = ","), " cm"
            )
          )
        ) +
          geom_point(alpha = 0.75, size = 2.2) +
          geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
          scale_color_manual(values = paleta_base) +
          labs(
            x     = "Altura (cm)",
            y     = "Envergadura (cm)",
            color = NULL
          ) +
          theme_minimal()
        
        ggplotly(p, tooltip = "text") %>%
          layout(
            legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12)
          )
        
      } else if (input$tipo_grafico == "idade") {
        df_plot <- df %>% filter(!is.na(age))
        validate(need(nrow(df_plot) > 0, "Sem registros de idade para esses filtros."))
        
        p <- ggplot(df_plot, aes(x = age)) +
          geom_histogram(binwidth = 2, fill = "#D20A0A", color = "white", alpha = 0.85) +
          labs(
            x = "Idade (anos)",
            y = "Quantidade de Atletas"
          ) +
          theme_minimal()
        
        ggplotly(p)
        
      } else {
        df_plot <- df %>%
          filter(!is.na(total_fights), !is.na(win_rate)) %>%
          mutate(win_rate_pct = if_else(win_rate <= 1, win_rate * 100, win_rate))
        validate(need(nrow(df_plot) > 0, "Sem registros de desempenho para esses filtros."))
        
        p <- ggplot(
          df_plot,
          aes(
            x     = total_fights,
            y     = win_rate_pct,
            color = weight_class,
            text  = paste0(
              "<b>", name, "</b>",
              "<br>Categoria: ", weight_class,
              "<br>Lutas: ", total_fights,
              "<br>Vitórias: ", wins, " | Derrotas: ", losses,
              "<br>Taxa de Vitória: ", format(round(win_rate_pct, 1), decimal.mark = ","), "%"
            )
          )
        ) +
          geom_point(alpha = 0.75, size = 2.2) +
          labs(
            x     = "Total de Lutas",
            y     = "Taxa de Vitória (%)",
            color = "Categoria"
          ) +
          theme_minimal()
        
        ggplotly(p, tooltip = "text")
      }
    })
    
    output$leitura_rapida <- renderUI({
      df <- dados_filtrados()
      
      if (nrow(df) == 0) {
        return(tags$p("Nenhum atleta encontrado para os filtros selecionados."))
      }
      
      mais_lutas <- df %>%
        arrange(desc(total_fights)) %>%
        slice(1)
      
      base_pred <- df %>%
        filter(!is.na(stance), stance != "Não informada") %>%
        count(stance, sort = TRUE) %>%
        slice(1)
      
      df_medidas <- df %>% filter(!is.na(height_cm), !is.na(reach_cm))
      pct_envergadura <- if (nrow(df_medidas) > 0) {
        round(100 * mean(df_medidas$reach_cm > df_medidas$height_cm), 1)
      } else {
        NA
      }
      
      itens <- list(
        tags$li(
          "No recorte atual, há ", tags$strong(format(nrow(df), big.mark = ".")),
          " atletas com pelo menos ", tags$strong(input$min_lutas), " lutas."
        ),
        tags$li(
          "O atleta mais experiente da seleção é ", tags$strong(mais_lutas$name),
          ", com ", tags$strong(format(mais_lutas$total_fights, big.mark = ".")),
          " lutas no cartel."
        ),
        if (nrow(base_pred) > 0) {
          tags$li(
            "A base predominante é ", tags$strong(base_pred$stance),
            " (", tags$strong(format(base_pred$n, big.mark = ".")), " atletas)."
          )
        },
        if (!is.na(pct_envergadura)) {
          tags$li(
            "Entre os atletas com medidas completas, ",
            tags$strong(paste0(format(pct_envergadura, decimal.mark = ","), "%")),
            " possuem envergadura maior que a própria altura."
          )
        }
      )
      
      tags$ul(Filter(Negate(is.null), itens))
    })
    
    output$tabela_atletas <- renderDT({
      df_tab <- dados_filtrados() %>%
        mutate(
          win_rate_pct = round(if_else(win_rate <= 1, win_rate * 100, win_rate), 1)
        ) %>%
        arrange(desc(wins)) %>%
        transmute(
          Atleta              = name,
          Categoria           = weight_class,
          Base                = stance,
          Idade               = age,
          `Altura (cm)`       = height_cm,
          `Envergadura (cm)`  = reach_cm,
          Vitórias            = wins,
          Derrotas            = losses,
          `Total de Lutas`    = total_fights,
          `Taxa Vitória (%)`  = win_rate_pct
        )
      
      opcoes_tab <- c(
        opcoes_dt_padrao,
        list(
          columnDefs = list(
            list(
              targets = "_all",
              render = JS(
                "function(data, type, row) {",
                "  if (type === 'display' && (data === null || data === '')) {",
                "    return '—';",
                "  }",
                "  return data;",
                "}"
              )
            )
          )
        )
      )
      
      datatable(
        df_tab,
        options  = opcoes_tab,
        rownames = FALSE
      )
    })
    
  })
}
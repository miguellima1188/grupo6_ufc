aba_04_ui <- function(id) {
  ns <- NS(id)
  
  categorias_evo <- sort(unique(na.omit(rankings_limpo$weight_class)))
  anos_disponiveis <- as.numeric(format(as.Date(rankings_limpo$date), "%Y"))
  ano_min <- min(anos_disponiveis, na.rm = TRUE)
  ano_max <- max(anos_disponiveis, na.rm = TRUE)
  
  tagList(
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Melhor Posição",
        value = textOutput(ns("kpi_melhor_rank")),
        p(textOutput(ns("kpi_melhor_rank_sub"))),
        theme = "danger"
      ),
      value_box(
        title = "Semanas no Período",
        value = textOutput(ns("kpi_semanas")),
        p(textOutput(ns("kpi_semanas_sub"))),
        theme = "dark"
      ),
      value_box(
        title = "Semanas como Campeão",
        value = textOutput(ns("kpi_semanas_champ")),
        p(textOutput(ns("kpi_semanas_champ_sub"))),
        theme = "secondary"
      ),
      value_box(
        title = "Atletas Comparados",
        value = textOutput(ns("kpi_atletas")),
        p(textOutput(ns("kpi_atletas_sub"))),
        theme = "dark"
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros",
        width = 280,
        radioButtons(
          ns("genero"),
          "Gênero:",
          choices  = c("Todos", "Masculino", "Feminino"),
          selected = "Todos"
        ),
        selectInput(
          ns("categoria"),
          "Categoria de Peso:",
          choices  = categorias_evo,
          selected = categorias_evo[1]
        ),
        selectizeInput(
          ns("atletas"),
          "Atletas para Comparar:",
          choices  = NULL,
          multiple = TRUE,
          options  = list(
            maxItems    = 6,
            placeholder = "Selecione até 6 atletas..."
          )
        ),
        sliderInput(
          ns("periodo"),
          "Período (Anos):",
          min   = ano_min,
          max   = ano_max,
          value = c(ano_min, ano_max),
          sep   = ""
        ),
        tags$hr(),
        tags$small(
          class = "text-muted",
          tags$p(paste0("Cobertura: ", ano_min, " a ", ano_max, ". O último ano pode estar incompleto.")),
          tags$p(
            "Nota: o eixo vertical é invertido para que o topo represente o cinturão (posição 0 = Campeão). ",
            "Lacunas nas linhas indicam períodos em que o atleta esteve fora do Top 15."
          )
        )
      ),
      
      card(
        card_header("Trajetória Histórica no Ranking"),
        plotlyOutput(ns("grafico_evolucao"), height = "460px")
      ),
      
      card(
        card_header("Tempo por Faixa de Ranking (Semanas)"),
        plotlyOutput(ns("grafico_faixas"), height = "280px")
      ),
      
      card(
        card_header("Leitura rápida dos dados (segue os filtros)"),
        uiOutput(ns("leitura_rapida"))
      ),
      
      card(
        card_header("Resumo dos Atletas no Período"),
        DTOutput(ns("tabela_evolucao"))
      )
    )
  )
}
aba_04_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    observeEvent(input$genero, {
      cats <- sort(unique(na.omit(rankings_limpo$weight_class)))
      
      if (input$genero == "Feminino") {
        cats <- cats[grepl("^Women", cats, ignore.case = TRUE)]
      } else if (input$genero == "Masculino") {
        cats <- cats[!grepl("^Women", cats, ignore.case = TRUE)]
      }
      
      sel_atual <- if (!is.null(input$categoria) && input$categoria %in% cats) {
        input$categoria
      } else {
        cats[1]
      }
      
      updateSelectInput(session, "categoria", choices = cats, selected = sel_atual)
    })
    
    observeEvent(input$categoria, {
      req(input$categoria)
      
      atletas_cat <- rankings_limpo %>%
        filter(weight_class == input$categoria) %>%
        count(fighter, sort = TRUE)
      
      top_iniciais <- head(atletas_cat$fighter, 3)
      
      updateSelectizeInput(
        session,
        "atletas",
        choices  = sort(atletas_cat$fighter),
        selected = top_iniciais,
        server   = FALSE
      )
    })
    
    dados_filtrados <- reactive({
      req(input$categoria)
      if (is.null(input$atletas) || length(input$atletas) == 0) {
        return(rankings_limpo[0, ])
      }
      
      rankings_limpo %>%
        mutate(
          date = as.Date(date),
          ano  = as.numeric(format(date, "%Y"))
        ) %>%
        filter(
          weight_class == input$categoria,
          fighter %in% input$atletas,
          ano >= input$periodo[1],
          ano <= input$periodo[2]
        )
    })
    
    output$kpi_melhor_rank <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$rank))) return("—")
      melhor <- min(df$rank, na.rm = TRUE)
      if (melhor == 0) "Campeão" else paste0("#", melhor)
    })
    
    output$kpi_semanas <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("0")
      format(n_distinct(df$date), big.mark = ".")
    })
    
    output$kpi_semanas_champ <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("0")
      format(sum(df$rank == 0, na.rm = TRUE), big.mark = ".")
    })
    
    output$kpi_atletas <- renderText({
      df <- dados_filtrados()
      as.character(n_distinct(df$fighter))
    })
    
    output$kpi_melhor_rank_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || all(is.na(df$rank))) return("Sem registros")
      melhor <- min(df$rank, na.rm = TRUE)
      atletas_melhor <- df %>%
        filter(rank == melhor) %>%
        distinct(fighter) %>%
        pull(fighter)
      if (length(atletas_melhor) == 1) {
        atletas_melhor
      } else {
        paste0(length(atletas_melhor), " atletas atingiram essa marca")
      }
    })
    
    output$kpi_semanas_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("Selecione ao menos um atleta")
      paste0(input$periodo[1], " a ", input$periodo[2], " na divisão")
    })
    
    output$kpi_semanas_champ_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("Sem registros")
      n_champ <- sum(df$rank == 0, na.rm = TRUE)
      n_datas <- n_distinct(df$date)
      if (n_champ == 0) return("Nenhum cinturão no recorte")
      pct <- round(100 * n_champ / n_datas, 1)
      paste0(format(pct, decimal.mark = ","), "% das datas do período")
    })
    
    output$kpi_atletas_sub <- renderText({
      req(input$categoria)
      input$categoria
    })
    
    output$grafico_evolucao <- renderPlotly({
      df <- dados_filtrados() %>%
        arrange(fighter, date)
      
      validate(need(nrow(df) > 0, "Selecione ao menos um atleta com registros no período."))
      
      p <- ggplot(
        df,
        aes(
          x     = date,
          y     = rank,
          color = fighter,
          group = fighter,
          text  = paste0(
            "<b>", fighter, "</b>",
            "<br>Data: ", format(date, "%d/%m/%Y"),
            "<br>Posição: ", if_else(rank == 0, "Campeão", paste0("#", rank))
          )
        )
      ) +
        geom_line(linewidth = 0.9, alpha = 0.9) +
        geom_point(size = 1.4, alpha = 0.75) +
        scale_y_reverse(
          breaks = c(0, 1, 3, 5, 10, 15),
          labels = c("Campeão", "#1", "#3", "#5", "#10", "#15")
        ) +
        scale_color_manual(
          values = c("#D20A0A", "#1D3557", "#D97706", "#0F766E", "#475569", "#7C3AED")
        ) +
        labs(
          x     = "Data",
          y     = "Posição no Ranking",
          color = NULL
        ) +
        theme_minimal()
      
      ggplotly(p, tooltip = "text") %>%
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12)
        )
    })
    
    output$tabela_evolucao <- renderDT({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Nenhum dado disponível para a seleção atual."))
      
      df_tab <- df %>%
        group_by(fighter) %>%
        summarise(
          melhor_num        = min(rank, na.rm = TRUE),
          `Semanas`         = n_distinct(date),
          `Melhor Posição`  = if_else(melhor_num == 0, "Campeão", paste0("#", melhor_num)),
          `Semanas Campeão` = sum(rank == 0, na.rm = TRUE),
          `Primeira Data`   = format(min(date, na.rm = TRUE), "%d/%m/%Y"),
          `Última Data`     = format(max(date, na.rm = TRUE), "%d/%m/%Y"),
          .groups           = "drop"
        ) %>%
        arrange(melhor_num, desc(`Semanas`)) %>%
        select(Atleta = fighter, everything(), -melhor_num)
      
      datatable(
        df_tab,
        options  = opcoes_dt_padrao,
        rownames = FALSE
      )
    })
    
    output$grafico_faixas <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Selecione ao menos um atleta para ver a distribuição por faixa."))
      
      df_faixas <- df %>%
        mutate(
          faixa = case_when(
            rank == 0             ~ "Campeão",
            rank >= 1 & rank <= 5 ~ "Top 1–5",
            TRUE                  ~ "Top 6–15"
          ),
          faixa = factor(faixa, levels = c("Campeão", "Top 1–5", "Top 6–15"))
        ) %>%
        group_by(fighter, faixa) %>%
        summarise(semanas = n_distinct(date), .groups = "drop")
      
      ordem_atletas <- df_faixas %>%
        group_by(fighter) %>%
        summarise(total = sum(semanas), .groups = "drop") %>%
        arrange(total) %>%
        pull(fighter)
      
      df_faixas <- df_faixas %>%
        mutate(
          fighter = factor(fighter, levels = ordem_atletas),
          tooltip = paste0(
            "<b>", fighter, "</b><br>",
            faixa, ": ", format(semanas, big.mark = "."), " semanas"
          )
        )
      
      p <- ggplot(df_faixas, aes(x = semanas, y = fighter, fill = faixa, text = tooltip)) +
        geom_col(position = position_stack(reverse = TRUE), width = 0.65) +
        scale_fill_manual(
          values = c(
            "Campeão"  = "#D20A0A",
            "Top 1–5"  = "#1D3557",
            "Top 6–15" = "#94A3B8"
          )
        ) +
        labs(x = "Semanas no Ranking", y = NULL, fill = NULL) +
        theme_minimal() +
        theme(
          panel.grid.major.y = element_blank(),
          panel.grid.minor   = element_blank()
        )
      
      ggplotly(p, tooltip = "text") %>%
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.15)
        )
    })
    
    output$leitura_rapida <- renderUI({
      df <- dados_filtrados()
      
      if (nrow(df) == 0) {
        return(tags$p("Selecione ao menos um atleta com registros no período para ver a leitura rápida."))
      }
      
      resumo <- df %>%
        group_by(fighter) %>%
        summarise(
          semanas      = n_distinct(date),
          melhor_rank  = min(rank, na.rm = TRUE),
          semanas_topo = sum(rank == 0, na.rm = TRUE),
          semanas_top5 = sum(rank <= 5, na.rm = TRUE),
          .groups      = "drop"
        )
      
      mais_longevo <- resumo %>% arrange(desc(semanas)) %>% slice(1)
      mais_champ   <- resumo %>% arrange(desc(semanas_topo), melhor_rank) %>% slice(1)
      mais_top5    <- resumo %>% arrange(desc(semanas_top5)) %>% slice(1)
      
      item_topo <- if (mais_champ$semanas_topo > 0) {
        tags$li(
          "Quem mais ficou com o cinturão no período foi ", tags$strong(mais_champ$fighter),
          " (", tags$strong(format(mais_champ$semanas_topo, big.mark = ".")),
          " semanas como Campeão)."
        )
      } else {
        tags$li(
          "Nenhum dos atletas selecionados ocupou o cinturão nesse período; a melhor marca foi de ",
          tags$strong(mais_champ$fighter), " (", tags$strong(paste0("#", mais_champ$melhor_rank)), ")."
        )
      }
      
      itens <- list(
        tags$li(
          "Entre ", tags$strong(input$periodo[1]), " e ", tags$strong(input$periodo[2]),
          " na categoria ", input$categoria, ", os ",
          tags$strong(nrow(resumo)), " atletas selecionados somam ",
          tags$strong(format(n_distinct(df$date), big.mark = ".")),
          " datas de ranking."
        ),
        tags$li(
          "O atleta com maior permanência no recorte é ", tags$strong(mais_longevo$fighter),
          ", presente em ", tags$strong(format(mais_longevo$semanas, big.mark = ".")),
          " semanas."
        ),
        item_topo,
        tags$li(
          "No Top 5 (incluindo cinturão), o maior domínio foi de ", tags$strong(mais_top5$fighter),
          ", com ", tags$strong(format(mais_top5$semanas_top5, big.mark = ".")),
          " semanas entre os cinco melhores."
        )
      )
      
      tags$ul(itens)
    })
    
  })
}

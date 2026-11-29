aba_01_ui <- function(id) {
  ns <- NS(id)
  
  min_ano <- min(evolucao_anual$ano, na.rm = TRUE)
  max_ano <- max(evolucao_anual$ano, na.rm = TRUE)
  
  tagList(
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Total de Lutas",
        value = textOutput(ns("kpi_lutas")),
        p(textOutput(ns("kpi_lutas_sub"))),
        theme = "danger"
      ),
      value_box(
        title = "Total de Eventos",
        value = textOutput(ns("kpi_eventos")),
        p(textOutput(ns("kpi_eventos_sub"))),
        theme = "dark"
      ),
      value_box(
        title = "Atletas na Base",
        value = textOutput(ns("kpi_atletas")),
        p(textOutput(ns("kpi_atletas_sub"))),
        theme = "secondary"
      ),
      value_box(
        title = "Via Rápida (KO + Sub)",
        value = textOutput(ns("kpi_via_rapida")),
        p(textOutput(ns("kpi_via_rapida_sub"))),
        theme = "danger"
      )
    ),
    
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros - Visão Geral",
        width = 280,
        sliderInput(
          inputId = ns("periodo"),
          label   = "Período (Anos):",
          min     = min_ano,
          max     = max_ano,
          value   = c(max(min_ano, 2010), max_ano),
          sep     = ""
        ),
        checkboxInput(
          inputId = ns("ocultar_incompleto"),
          label   = paste0("Ocultar ano incompleto (", max_ano, ")"),
          value   = FALSE
        ),
        hr(),
        radioButtons(
          inputId = ns("visao_grafico"),
          label   = "Métrica do gráfico principal:",
          choices = c(
            "Volume de Lutas e Eventos"         = "volume",
            "Lutas Masculinas vs. Femininas"    = "genero",
            "Métodos de Vitória (% KO/Sub/Dec)" = "metodos"
          ),
          selected = "volume"
        ),
        tags$hr(),
        tags$small(
          class = "text-muted",
          tags$p(
            paste0(
              "Cobertura da base: ",
              format(kpis_gerais$data_inicio, "%d/%m/%Y"), " a ",
              format(kpis_gerais$data_fim, "%d/%m/%Y"), "."
            )
          ),
          tags$p(
            "Os KPIs de volume e via rápida acompanham o período selecionado. ",
            "O total de atletas, países e campeões ativos reflete a base consolidada do UFC."
          )
        )
      ),
      
      card(
        card_header("Evolução Histórica do UFC"),
        plotlyOutput(ns("grafico_evolucao"), height = "380px")
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Distribuição dos Métodos de Vitória (Período)"),
          plotlyOutput(ns("grafico_metodos_resumo"), height = "300px")
        ),
        card(
          card_header("Top 8 Categorias com Mais Atletas na Base"),
          plotlyOutput(ns("grafico_top_categorias"), height = "300px")
        )
      ),
      
      card(
        card_header("Leitura rápida dos dados (segue os filtros)"),
        uiOutput(ns("leitura_rapida"))
      ),
      
      card(
        card_header("Resumo Estatístico por Ano"),
        DTOutput(ns("tabela_anual"))
      )
    )
  )
}

aba_01_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    max_ano_base <- max(evolucao_anual$ano, na.rm = TRUE)
    
    normalizar_pct <- function(x) {
      if (all(is.na(x))) return(x)
      if (max(x, na.rm = TRUE) <= 1) round(x * 100, 1) else round(x, 1)
    }
    
    dados_filtrados <- reactive({
      req(input$periodo)
      df <- evolucao_anual %>%
        filter(ano >= input$periodo[1], ano <= input$periodo[2])
      
      if (isTRUE(input$ocultar_incompleto)) {
        df <- df %>% filter(ano < max_ano_base)
      }
      
      df %>%
        mutate(
          pct_ko_100  = normalizar_pct(pct_ko),
          pct_sub_100 = normalizar_pct(pct_sub),
          pct_dec_100 = normalizar_pct(pct_dec),
          tempo_min   = round(tempo_medio_seg / 60, 2)
        )
    })
    
    output$kpi_lutas <- renderText({
      df <- dados_filtrados()
      format(sum(df$total_lutas, na.rm = TRUE), big.mark = ".")
    })
    
    output$kpi_lutas_sub <- renderText({
      df <- dados_filtrados()
      ev <- sum(df$total_eventos, na.rm = TRUE)
      if (ev == 0) return("Sem eventos no período")
      media <- round(sum(df$total_lutas, na.rm = TRUE) / ev, 1)
      paste0("Média de ", format(media, decimal.mark = ","), " lutas por evento")
    })
    
    output$kpi_eventos <- renderText({
      df <- dados_filtrados()
      format(sum(df$total_eventos, na.rm = TRUE), big.mark = ".")
    })
    
    output$kpi_eventos_sub <- renderText({
      paste0("Histórico em ", format(kpis_gerais$total_paises, big.mark = "."), " países")
    })
    
    output$kpi_atletas <- renderText({
      format(kpis_gerais$total_atletas, big.mark = ".")
    })
    
    output$kpi_atletas_sub <- renderText({
      n_cats <- n_distinct(na.omit(atletas_limpo$weight_class))
      n_champs <- if (exists("rankings_atual")) {
        sum(rankings_atual$rank == 0, na.rm = TRUE)
      } else {
        NA
      }
      if (!is.na(n_champs)) {
        paste0(n_cats, " categorias | ", n_champs, " campeões atuais")
      } else {
        paste0(n_cats, " categorias de peso")
      }
    })
    
    output$kpi_via_rapida <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || sum(df$total_lutas, na.rm = TRUE) == 0) return("—")
      ko_pond  <- weighted.mean(df$pct_ko_100, df$total_lutas, na.rm = TRUE)
      sub_pond <- weighted.mean(df$pct_sub_100, df$total_lutas, na.rm = TRUE)
      paste0(format(round(ko_pond + sub_pond, 1), decimal.mark = ","), "%")
    })
    
    output$kpi_via_rapida_sub <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0 || sum(df$total_lutas, na.rm = TRUE) == 0) return("Sem registros")
      ko_pond  <- round(weighted.mean(df$pct_ko_100, df$total_lutas, na.rm = TRUE), 1)
      sub_pond <- round(weighted.mean(df$pct_sub_100, df$total_lutas, na.rm = TRUE), 1)
      paste0(
        format(ko_pond, decimal.mark = ","), "% KO/TKO | ",
        format(sub_pond, decimal.mark = ","), "% Finalização"
      )
    })
    
    output$grafico_evolucao <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Nenhum dado disponível para o período selecionado."))
      
      if (input$visao_grafico == "volume") {
        df_long <- df %>%
          select(ano, Lutas = total_lutas, Eventos = total_eventos) %>%
          pivot_longer(-ano, names_to = "Metrica", values_to = "Total") %>%
          mutate(
            tooltip = paste0(
              "<b>Ano ", ano, "</b><br>",
              Metrica, ": ", format(Total, big.mark = ".")
            )
          )
        
        p <- ggplot(df_long, aes(x = ano, y = Total, color = Metrica, group = Metrica, text = tooltip)) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 2.2) +
          scale_color_manual(values = c("Lutas" = COR_UFC_VERMELHO, "Eventos" = COR_UFC_ESCURO)) +
          labs(x = "Ano", y = "Quantidade", color = NULL) +
          theme_minimal(base_size = 12) +
          theme(panel.grid.minor = element_blank())
        
      } else if (input$visao_grafico == "genero") {
        df_long <- df %>%
          select(ano, Masculino = lutas_masculinas, Feminino = lutas_femininas) %>%
          pivot_longer(-ano, names_to = "Genero", values_to = "Lutas") %>%
          mutate(
            tooltip = paste0(
              "<b>Ano ", ano, "</b><br>",
              Genero, ": ", format(Lutas, big.mark = "."), " lutas"
            )
          )
        
        p <- ggplot(df_long, aes(x = ano, y = Lutas, fill = Genero, text = tooltip)) +
          geom_col(position = "stack") +
          scale_fill_manual(values = c("Masculino" = "#1D3557", "Feminino" = COR_UFC_VERMELHO)) +
          labs(x = "Ano", y = "Total de Lutas", fill = NULL) +
          theme_minimal(base_size = 12) +
          theme(panel.grid.minor = element_blank())
        
      } else {
        df_long <- df %>%
          select(ano, `KO/TKO` = pct_ko_100, Finalização = pct_sub_100, Decisão = pct_dec_100) %>%
          pivot_longer(-ano, names_to = "Metodo", values_to = "Percentual") %>%
          mutate(
            tooltip = paste0(
              "<b>Ano ", ano, "</b><br>",
              Metodo, ": ", format(Percentual, decimal.mark = ","), "%"
            )
          )
        
        p <- ggplot(df_long, aes(x = ano, y = Percentual, color = Metodo, group = Metodo, text = tooltip)) +
          geom_line(linewidth = 1.1) +
          geom_point(size = 2.2) +
          scale_color_manual(
            values = c("KO/TKO" = COR_UFC_VERMELHO, "Finalização" = "#1D3557", "Decisão" = "#64748B")
          ) +
          labs(x = "Ano", y = "Percentual (%)", color = NULL) +
          theme_minimal(base_size = 12) +
          theme(panel.grid.minor = element_blank())
      }
      
      ggplotly(p, tooltip = "text") %>%
        layout(
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.12)
        )
    })
    
    output$grafico_metodos_resumo <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Sem dados no período."))
      
      df_met <- tibble(
        Metodo = c("Decisão", "KO/TKO", "Finalização"),
        Pct    = c(
          round(weighted.mean(df$pct_dec_100, df$total_lutas, na.rm = TRUE), 1),
          round(weighted.mean(df$pct_ko_100,  df$total_lutas, na.rm = TRUE), 1),
          round(weighted.mean(df$pct_sub_100, df$total_lutas, na.rm = TRUE), 1)
        )
      ) %>%
        mutate(
          tooltip = paste0("<b>", Metodo, "</b><br>", format(Pct, decimal.mark = ","), "% das lutas")
        )
      
      p <- ggplot(df_met, aes(x = Pct, y = reorder(Metodo, Pct), fill = Metodo, text = tooltip)) +
        geom_col(width = 0.6, show.legend = FALSE) +
        geom_text(
          aes(
            x     = Pct + 3.8,
            label = paste0(format(Pct, decimal.mark = ","), "%")
          ),
          size = 3.5, color = "#1F2937"
        ) +
        scale_fill_manual(
          values = c("KO/TKO" = COR_UFC_VERMELHO, "Finalização" = "#1D3557", "Decisão" = "#64748B")
        ) +
        expand_limits(x = max(df_met$Pct, na.rm = TRUE) * 1.18) +
        labs(x = "Participação (%)", y = NULL) +
        theme_minimal(base_size = 12) +
        theme(
          panel.grid.major.y = element_blank(),
          panel.grid.minor   = element_blank(),
          legend.position    = "none"
        )
      
      ggplotly(p, tooltip = "text") %>%
        layout(showlegend = FALSE)
    })
    
    output$grafico_top_categorias <- renderPlotly({
      df_cat <- atletas_limpo %>%
        filter(!is.na(weight_class), weight_class != "") %>%
        count(weight_class, sort = TRUE, name = "Atletas") %>%
        slice_head(n = 8) %>%
        mutate(
          destaque = if_else(row_number() == 1, "Líder", "Demais"),
          tooltip  = paste0("<b>", weight_class, "</b><br>", format(Atletas, big.mark = "."), " atletas")
        )
      
      p <- ggplot(df_cat, aes(x = Atletas, y = reorder(weight_class, Atletas), fill = destaque, text = tooltip)) +
        geom_col(width = 0.7, show.legend = FALSE) +
        geom_text(
          aes(
            x     = Atletas + 23,
            label = format(Atletas, big.mark = ".")
          ),
          size = 3.2, color = "#1F2937"
        ) +
        scale_fill_manual(values = c("Líder" = COR_UFC_VERMELHO, "Demais" = "#334155")) +
        expand_limits(x = max(df_cat$Atletas, na.rm = TRUE) * 1.16) +
        labs(x = "Quantidade de Atletas", y = NULL) +
        theme_minimal(base_size = 12) +
        theme(
          panel.grid.major.y = element_blank(),
          panel.grid.minor   = element_blank(),
          legend.position    = "none"
        )
      
      ggplotly(p, tooltip = "text") %>%
        layout(showlegend = FALSE)
    })
    
    output$leitura_rapida <- renderUI({
      df <- dados_filtrados()
      if (nrow(df) == 0) {
        return(tags$p("Nenhum registro encontrado para o período selecionado."))
      }
      
      ano_recorde <- df %>% arrange(desc(total_lutas)) %>% slice(1)
      tempo_medio <- round(weighted.mean(df$tempo_min, df$total_lutas, na.rm = TRUE), 1)
      pct_fem     <- round(100 * sum(df$lutas_femininas, na.rm = TRUE) / sum(df$total_lutas, na.rm = TRUE), 1)
      
      ko_p  <- weighted.mean(df$pct_ko_100,  df$total_lutas, na.rm = TRUE)
      sub_p <- weighted.mean(df$pct_sub_100, df$total_lutas, na.rm = TRUE)
      dec_p <- weighted.mean(df$pct_dec_100, df$total_lutas, na.rm = TRUE)
      
      metodo_top <- c("Decisão", "KO/TKO", "Finalização")[which.max(c(dec_p, ko_p, sub_p))]
      valor_top  <- round(max(c(dec_p, ko_p, sub_p)), 1)
      
      itens <- list(
        tags$li(
          "Entre ", tags$strong(min(df$ano)), " e ", tags$strong(max(df$ano)),
          ", o ano mais movimentado foi ", tags$strong(ano_recorde$ano), ", com ",
          tags$strong(format(ano_recorde$total_lutas, big.mark = ".")), " lutas em ",
          tags$strong(ano_recorde$total_eventos), " eventos."
        ),
        tags$li(
          "O desfecho predominante no período é ", tags$strong(metodo_top),
          " (", tags$strong(paste0(format(valor_top, decimal.mark = ","), "%")),
          " das lutas), com duração média de ",
          tags$strong(paste0(format(tempo_medio, decimal.mark = ","), " min")), " por combate."
        ),
        tags$li(
          "As lutas femininas representam ",
          tags$strong(paste0(format(pct_fem, decimal.mark = ","), "%")),
          " do total de combates no recorte selecionado."
        )
      )
      
      tags$ul(itens)
    })
    
    output$tabela_anual <- renderDT({
      df_tab <- dados_filtrados() %>%
        arrange(desc(ano)) %>%
        transmute(
          Ano                 = ano,
          Eventos             = total_eventos,
          Lutas               = total_lutas,
          `Lutas Masc.`       = lutas_masculinas,
          `Lutas Fem.`        = lutas_femininas,
          `KO/TKO (%)`        = pct_ko_100,
          `Finalização (%)`   = pct_sub_100,
          `Decisão (%)`       = pct_dec_100,
          `Tempo Médio (min)` = tempo_min
        )
      
      datatable(
        df_tab,
        options  = opcoes_dt_padrao,
        rownames = FALSE
      )
    })
    
  })
}
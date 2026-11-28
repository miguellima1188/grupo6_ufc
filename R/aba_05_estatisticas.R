metricas_recordes <- c(
  "Vitórias"                 = "wins",
  "Vitórias por KO/TKO"      = "ko_tko_win",
  "Vitórias por Finalização" = "sub_wins",
  "Vitórias por Decisão"     = "dec_wins",
  "Total de Finalizações"    = "total_finishes",
  "Total de Lutas"           = "total_fights",
  "Derrotas"                 = "losses"
)

aba_05_ui <- function(id) {
  ns <- NS(id)
  
  categorias <- c("Todas", sort(unique(na.omit(atletas_limpo$weight_class))))
  
  tagList(
    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Recordista",
        value = textOutput(ns("kpi_recordista")),
        theme = "danger"
      ),
      value_box(
        title = "Valor do Recorde",
        value = textOutput(ns("kpi_valor")),
        theme = "dark"
      ),
      value_box(
        title = "Atletas Considerados",
        value = textOutput(ns("kpi_total")),
        theme = "secondary"
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros — Recordes",
        width = 280,
        selectInput(
          ns("metrica"),
          "Recorde de:",
          choices  = metricas_recordes,
          selected = "wins"
        ),
        selectInput(
          ns("categoria"),
          "Categoria de Peso:",
          choices  = categorias,
          selected = "Todas"
        ),
        selectInput(
          ns("genero"),
          "Gênero:",
          choices  = c("Todos" = "Todos", "Masculino" = "MALE", "Feminino" = "FEMALE"),
          selected = "Todos"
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
          ns("top_n"),
          "Quantidade de Atletas no Gráfico:",
          min   = 5,
          max   = 25,
          value = 10,
          step  = 1
        )
      ),
      
      card(
        card_header("Maiores Recordes da Carreira"),
        plotlyOutput(ns("grafico"), height = "420px")
      ),
      
      card(
        card_header("Tabela de Recordes (segue os filtros)"),
        DTOutput(ns("tabela"))
      )
    )
  )
}

aba_05_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    rotulo_metrica <- reactive({
      names(metricas_recordes)[metricas_recordes == input$metrica]
    })
    
    dados_filtrados <- reactive({
      df <- atletas_limpo %>%
        filter(!is.na(name), !is.na(total_fights), total_fights >= input$min_lutas)
      
      if (input$categoria != "Todas") {
        df <- df %>% filter(weight_class == input$categoria)
      }
      if (input$genero != "Todos") {
        df <- df %>% filter(gender == input$genero)
      }
      
      df %>%
        mutate(valor = .data[[input$metrica]]) %>%
        filter(!is.na(valor)) %>%
        arrange(desc(valor), name)
    })
    
    output$kpi_recordista <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("—")
      df$name[1]
    })
    
    output$kpi_valor <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("—")
      paste0(df$valor[1], " (", rotulo_metrica(), ")")
    })
    
    output$kpi_total <- renderText({
      format(nrow(dados_filtrados()), big.mark = ".")
    })
    
    output$grafico <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Nenhum atleta encontrado com os filtros selecionados."))
      
      df_plot <- df %>%
        slice_head(n = input$top_n) %>%
        mutate(
          texto = paste0(
            "<b>", name, "</b>",
            "<br>Categoria: ", weight_class,
            "<br>", rotulo_metrica(), ": ", valor,
            "<br>Cartel: ", wins, "-", losses, "-", draws
          )
        )
      
      p <- ggplot(df_plot, aes(x = reorder(name, valor), y = valor, text = texto)) +
        geom_col(fill = COR_UFC_VERMELHO, alpha = 0.9) +
        coord_flip() +
        labs(
          title = paste("Top", nrow(df_plot), "—", rotulo_metrica()),
          x = NULL,
          y = rotulo_metrica()
        ) +
        tema_ufc
      
      ggplotly(p, tooltip = "text")
    })
    
    output$tabela <- renderDT({
      df_tab <- dados_filtrados() %>%
        mutate(
          posicao      = row_number(),
          win_rate_pct = round(if_else(win_rate <= 1, win_rate * 100, win_rate), 1)
        ) %>%
        transmute(
          `#`                 = posicao,
          Atleta              = name,
          Categoria           = weight_class,
          Vitórias            = wins,
          Derrotas            = losses,
          `KO/TKO`            = ko_tko_win,
          Finalizações        = sub_wins,
          Decisões            = dec_wins,
          `Total de Lutas`    = total_fights,
          `Taxa Vitória (%)`  = win_rate_pct
        )
      
      datatable(
        df_tab,
        options  = opcoes_dt_padrao,
        rownames = FALSE
      )
    })
    
  })
}
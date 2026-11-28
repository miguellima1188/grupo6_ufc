metricas_categorias <- c(
  "% de KO/TKO"                 = "pct_ko",
  "% de Finalizações"           = "pct_sub",
  "% de Decisões"               = "pct_dec",
  "Tempo Médio de Luta (min)"   = "tempo_medio_seg",
  "Round Médio de Finalização"  = "round_medio",
  "Altura Média (cm)"           = "altura_media_cm",
  "Envergadura Média (cm)"      = "envergadura_media_cm",
  "Idade Média (anos)"          = "idade_media",
  "Golpes Significativos (média)" = "golpes_sig_min",
  "Quedas (média)"              = "quedas_media"
)

aba_07_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Categoria com Mais Lutas",
        value = textOutput(ns("kpi_mais_lutas")),
        theme = "danger"
      ),
      value_box(
        title = "Maior Taxa de KO/TKO",
        value = textOutput(ns("kpi_ko")),
        theme = "dark"
      ),
      value_box(
        title = "Lutas Mais Longas (média)",
        value = textOutput(ns("kpi_tempo")),
        theme = "secondary"
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros — Categorias",
        width = 280,
        radioButtons(
          ns("visao"),
          "Visualização:",
          choices = c(
            "Ranking por métrica"        = "ranking",
            "Composição dos métodos"     = "metodos"
          ),
          selected = "ranking"
        ),
        selectInput(
          ns("metrica"),
          "Métrica:",
          choices  = metricas_categorias,
          selected = "pct_ko"
        ),
        selectInput(
          ns("genero"),
          "Gênero:",
          choices  = c("Todos" = "Todos", "Masculino" = "MALE", "Feminino" = "FEMALE"),
          selected = "Todos"
        ),
        sliderInput(
          ns("min_lutas"),
          "Mínimo de Lutas na Categoria:",
          min   = 0,
          max   = 300,
          value = 30,
          step  = 10
        ),
        hr(),
        tags$small(
          class = "text-muted",
          tags$p("A métrica só é usada na visualização 'Ranking por métrica'."),
          tags$p(
            "Na composição dos métodos, as três barras podem não somar 100%,",
            "pois lutas sem resultado (empate, NC, desqualificação) ficam de fora."
          )
        )
      ),
      
      card(
        card_header("Comparação entre Categorias de Peso"),
        plotlyOutput(ns("grafico"), height = "460px")
      ),
      
      card(
        card_header("Resumo por Categoria (segue os filtros)"),
        DTOutput(ns("tabela"))
      )
    )
  )
}

aba_07_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    dados_filtrados <- reactive({
      df <- comparacao_categorias %>%
        filter(!is.na(weight_class), total_lutas >= input$min_lutas)
      
      if (input$genero != "Todos") {
        df <- df %>% filter(gender == input$genero)
      }
      
      df %>%
        mutate(
          rotulo = case_when(
            input$genero != "Todos" ~ weight_class,
            gender == "FEMALE"      ~ paste0(weight_class, " (Fem.)"),
            gender == "MALE"        ~ paste0(weight_class, " (Masc.)"),
            TRUE                    ~ weight_class
          ),
          pct_ko_100  = pct_ko * 100,
          pct_sub_100 = pct_sub * 100,
          pct_dec_100 = pct_dec * 100,
          tempo_min   = tempo_medio_seg / 60
        )
    })
    
    output$kpi_mais_lutas <- renderText({
      df <- dados_filtrados()
      if (nrow(df) == 0) return("—")
      df$rotulo[which.max(df$total_lutas)]
    })
    
    output$kpi_ko <- renderText({
      df <- dados_filtrados() %>% filter(is.finite(pct_ko))
      if (nrow(df) == 0) return("—")
      i <- which.max(df$pct_ko)
      paste0(df$rotulo[i], " (", round(df$pct_ko_100[i], 1), "%)")
    })
    
    output$kpi_tempo <- renderText({
      df <- dados_filtrados() %>% filter(is.finite(tempo_min))
      if (nrow(df) == 0) return("—")
      i <- which.max(df$tempo_min)
      paste0(df$rotulo[i], " (", round(df$tempo_min[i], 1), " min)")
    })
    
    output$grafico <- renderPlotly({
      df <- dados_filtrados()
      validate(need(nrow(df) > 0, "Nenhuma categoria encontrada com os filtros selecionados."))
      
      if (input$visao == "ranking") {
        rotulo_metrica <- names(metricas_categorias)[metricas_categorias == input$metrica]
        
        df_plot <- df %>%
          mutate(
            valor = case_when(
              input$metrica == "pct_ko"          ~ pct_ko_100,
              input$metrica == "pct_sub"         ~ pct_sub_100,
              input$metrica == "pct_dec"         ~ pct_dec_100,
              input$metrica == "tempo_medio_seg" ~ tempo_min,
              TRUE                               ~ .data[[input$metrica]]
            ),
            valor = round(valor, 2)
          ) %>%
          filter(is.finite(valor)) %>%
          mutate(
            texto = paste0(
              "<b>", rotulo, "</b>",
              "<br>", rotulo_metrica, ": ", valor,
              "<br>Lutas: ", total_lutas
            )
          )
        
        validate(need(nrow(df_plot) > 0, "Sem dados para essa métrica."))
        
        p <- ggplot(df_plot, aes(x = reorder(rotulo, valor), y = valor, text = texto)) +
          geom_col(fill = COR_UFC_VERMELHO, alpha = 0.9) +
          coord_flip() +
          labs(title = rotulo_metrica, x = NULL, y = rotulo_metrica) +
          tema_ufc
        
      } else {
        df_plot <- df %>%
          select(rotulo, total_lutas,
                 `KO/TKO` = pct_ko_100, Finalização = pct_sub_100, Decisão = pct_dec_100) %>%
          pivot_longer(c(`KO/TKO`, Finalização, Decisão), names_to = "Metodo", values_to = "Percentual") %>%
          filter(is.finite(Percentual)) %>%
          mutate(
            Percentual = round(Percentual, 1),
            texto = paste0("<b>", rotulo, "</b><br>", Metodo, ": ", Percentual, "%<br>Lutas: ", total_lutas)
          )
        
        p <- ggplot(df_plot, aes(x = reorder(rotulo, total_lutas), y = Percentual, fill = Metodo, text = texto)) +
          geom_col(position = "stack") +
          coord_flip() +
          scale_fill_manual(
            values = c("KO/TKO" = COR_UFC_VERMELHO, "Finalização" = COR_UFC_AZUL, "Decisão" = COR_UFC_CINZA)
          ) +
          labs(title = "Como as Lutas Terminam em Cada Categoria", x = NULL, y = "Percentual (%)", fill = NULL) +
          tema_ufc
      }
      
      ggplotly(p, tooltip = "text") %>%
        layout(legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15))
    })
    
    output$tabela <- renderDT({
      df_tab <- dados_filtrados() %>%
        arrange(desc(total_lutas)) %>%
        transmute(
          Categoria               = rotulo,
          Lutas                   = total_lutas,
          `KO/TKO (%)`            = round(pct_ko_100, 1),
          `Finalização (%)`       = round(pct_sub_100, 1),
          `Decisão (%)`           = round(pct_dec_100, 1),
          `Tempo Médio (min)`     = round(tempo_min, 1),
          `Round Médio`           = round_medio,
          Atletas                 = total_atletas,
          `Altura Média (cm)`     = altura_media_cm,
          `Envergadura Média (cm)` = envergadura_media_cm,
          `Idade Média`           = idade_media,
          `Golpes Sig. (média)`   = golpes_sig_min,
          `Quedas (média)`        = quedas_media
        )
      
      datatable(
        df_tab,
        options  = opcoes_dt_padrao,
        rownames = FALSE
      )
    })
    
  })
}

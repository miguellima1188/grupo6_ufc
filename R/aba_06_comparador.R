metricas_radar <- c(
  "Altura"                  = "height_cm",
  "Envergadura"             = "reach_cm",
  "Taxa de Vitória"         = "win_rate",
  "Golpes Sig. Acertados"   = "sig_str_landed",
  "Defesa de Golpes"        = "sig_str_defense",
  "Média de Quedas"         = "takedown_avg",
  "Defesa de Quedas"        = "takedown_defense",
  "Média de Finalizações"   = "submission_avg",
  "Média de Knockdowns"     = "knockdown_avg"
)

aba_06_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    layout_columns(
      col_widths = c(6, 6),
      value_box(
        title = "Atleta A — Cartel (V-D-E)",
        value = textOutput(ns("kpi_a")),
        theme = "danger"
      ),
      value_box(
        title = "Atleta B — Cartel (V-D-E)",
        value = textOutput(ns("kpi_b")),
        theme = "dark"
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        title = "Filtros — Comparador",
        width = 300,
        selectizeInput(
          ns("atleta_a"),
          "Atleta A:",
          choices  = NULL,
          options  = list(placeholder = "Digite o nome...")
        ),
        selectizeInput(
          ns("atleta_b"),
          "Atleta B:",
          choices  = NULL,
          options  = list(placeholder = "Digite o nome...")
        ),
        hr(),
        tags$small(
          class = "text-muted",
          tags$p(
            "No radar, cada eixo mostra o percentil do atleta em relação a todos os",
            "atletas da base (100 = melhor da base naquela métrica)."
          ),
          tags$p("Métricas sem dado disponível aparecem como 0 no radar e '—' na tabela.")
        )
      ),
      
      card(
        card_header("Comparação por Percentil"),
        plotlyOutput(ns("grafico"), height = "460px")
      ),
      
      card(
        card_header("Comparação Lado a Lado"),
        DTOutput(ns("tabela"))
      )
    )
  )
}

aba_06_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    base <- comparador_atletas %>%
      filter(!is.na(name), name != "Dan Severn") %>%
      distinct(name, .keep_all = TRUE) %>%
      mutate(
        height_cm = na_if(height_cm, 0),
        reach_cm  = na_if(reach_cm, 0)
      )
    
    nomes <- base %>%
      arrange(desc(wins), name) %>%
      pull(name)
    
    nomes_padrao <- base %>%
      filter(
        if_all(all_of(unname(metricas_radar)), ~ !is.na(.x)),
        sig_str_landed > 0
      ) %>%
      arrange(desc(wins), name) %>%
      pull(name)
    
    updateSelectizeInput(session, "atleta_a", choices = nomes, selected = nomes_padrao[1], server = TRUE)
    updateSelectizeInput(session, "atleta_b", choices = nomes, selected = nomes_padrao[2], server = TRUE)
    
    pegar_atleta <- function(nm) {
      base %>% filter(name == nm) %>% slice(1)
    }
    
    atleta_a <- reactive({
      req(input$atleta_a)
      pegar_atleta(input$atleta_a)
    })
    
    atleta_b <- reactive({
      req(input$atleta_b)
      pegar_atleta(input$atleta_b)
    })
    
    cartel <- function(df) {
      paste0(df$wins, "-", df$losses, "-", df$draws)
    }
    
    output$kpi_a <- renderText({
      df <- atleta_a()
      paste0(df$name, " (", cartel(df), ")")
    })
    
    output$kpi_b <- renderText({
      df <- atleta_b()
      paste0(df$name, " (", cartel(df), ")")
    })
    
    percentil <- function(valor, coluna) {
      ref <- base[[coluna]]
      ref <- ref[!is.na(ref)]
      if (is.na(valor) || length(ref) == 0) return(0)
      round(ecdf(ref)(valor) * 100, 1)
    }
    
    output$grafico <- renderPlotly({
      a <- atleta_a()
      b <- atleta_b()
      
      rotulos <- names(metricas_radar)
      cols    <- unname(metricas_radar)
      
      pa <- vapply(cols, function(cn) percentil(a[[cn]], cn), numeric(1))
      pb <- vapply(cols, function(cn) percentil(b[[cn]], cn), numeric(1))
      
      plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself") %>%
        add_trace(
          r = c(pa, pa[1]), theta = c(rotulos, rotulos[1]),
          name = a$name, line = list(color = COR_UFC_VERMELHO),
          fillcolor = "rgba(210,10,10,0.25)"
        ) %>%
        add_trace(
          r = c(pb, pb[1]), theta = c(rotulos, rotulos[1]),
          name = b$name, line = list(color = COR_UFC_AZUL),
          fillcolor = "rgba(13,110,253,0.25)"
        ) %>%
        layout(
          polar  = list(radialaxis = list(visible = TRUE, range = c(0, 100))),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.1)
        )
    })
    
    output$tabela <- renderDT({
      a <- atleta_a()
      b <- atleta_b()
      
      fmt_num <- function(x) ifelse(is.na(x), "—", as.character(round(x, 2)))
      fmt_txt <- function(x) ifelse(is.na(x) | x == "", "—", as.character(x))
      fmt_pct <- function(x) ifelse(is.na(x), "—", paste0(round(if_else(x <= 1, x * 100, x), 1), "%"))
      
      linhas <- function(df) {
        c(
          fmt_txt(df$weight_class),
          fmt_txt(df$stance),
          fmt_num(df$age),
          cartel(df),
          fmt_pct(df$win_rate),
          fmt_num(df$height_cm),
          fmt_num(df$reach_cm),
          fmt_num(df$ko_tko_win),
          fmt_num(df$sub_wins),
          fmt_num(df$dec_wins),
          fmt_num(df$sig_str_landed),
          fmt_num(df$sig_str_absorbed),
          fmt_num(df$sig_str_defense),
          fmt_num(df$takedown_avg),
          fmt_num(df$takedown_defense),
          fmt_num(df$submission_avg),
          fmt_num(df$knockdown_avg)
        )
      }
      
      df_tab <- tibble(
        Métrica = c(
          "Categoria", "Base (Stance)", "Idade", "Cartel (V-D-E)", "Taxa de Vitória",
          "Altura (cm)", "Envergadura (cm)", "Vitórias por KO/TKO",
          "Vitórias por Finalização", "Vitórias por Decisão",
          "Golpes Sig. Acertados", "Golpes Sig. Absorvidos", "Defesa de Golpes",
          "Média de Quedas", "Defesa de Quedas", "Média de Finalizações",
          "Média de Knockdowns"
        ),
        A = linhas(a),
        B = linhas(b)
      )
      if (a$name == b$name) {
        names(df_tab)[2:3] <- c(paste(a$name, "(A)"), paste(b$name, "(B)"))
      } else {
        names(df_tab)[2:3] <- c(a$name, b$name)
      }
      
      datatable(
        df_tab,
        options  = modifyList(opcoes_dt_padrao, list(dom = "t", pageLength = 20)),
        rownames = FALSE
      )
    })
    
  })
}
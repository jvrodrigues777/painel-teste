distancia_saida_grafico <- function(id, height = "360px") {
  if (plotly_disponivel) plotly::plotlyOutput(id, height = height) else shiny::plotOutput(id, height = height)
}

construir_aba_distancia <- function() {
  tabPanel("Distância", value = "distancia", icon = icon("route"),
    tags$link(rel = "stylesheet", href = "styles_distancia.css?v=20261013-distmed"),
    tags$style(HTML("
      .distancia-card .value { margin-bottom: 4px; }
      .distancia-card-main-label {
        font-size: 12px; font-weight: 700; color: #607688; margin-bottom: 10px;
      }
      .distancia-card-info {
        margin-top: 10px; padding-top: 10px; border-top: 1px solid #edf0f6;
        display: flex; flex-direction: column; gap: 5px;
        font-size: 12px; line-height: 1.35; color: #526777;
      }
      .distancia-card-info strong { color: #2c4050; font-weight: 700; }
      .distancia-card-reference {
        margin-top: 3px; font-size: 11px; color: #7a8792;
      }
    ")),
    hero("DISTÂNCIA", "Distância média percorrida pelas cargas",
      "Compare quantos quilômetros, em média, as cargas percorrem entre origem e destino em cada versão do modelo."),
    uiOutput("distancia_status"),

    sidebarLayout(
      sidebarPanel(
        width = 3,
        h3("Explorar distâncias"),
        actionButton(
          "distancia_limpar", "Limpar filtros",
          icon = icon("eraser"), class = "clear-filters"
        ),

        selectInput(
          "distancia_grupo",
          "Grupo de carga",
          c(
            "Todos os grupos" = "Todos",
            setNames(
              names(distancia_grupos),
              paste0(names(distancia_grupos), " · ", unname(distancia_grupos))
            )
          ),
          selected = "Todos"
        ),

        selectInput(
          "distancia_produto",
          "Produto",
          choices = c("Todos os produtos" = "Todos"),
          selected = "Todos"
        ),

        tags$hr(),

        selectInput(
          "distancia_detalhamento",
          "Comparação detalhada",
          c("Grupo de carga" = "grupo", "Produto" = "produto"),
          selected = "grupo"
        ),

        sliderInput(
          "distancia_top",
          "Máximo de categorias no gráfico",
          min = 6, max = 42, value = 12, step = 1
        ),

        # Input oculto mantido para compatibilidade com o servidor anterior.
        div(
          style = "display:none;",
          selectInput(
            "distancia_modo",
            "Modo",
            choices = c("Todos os modos" = "Todos"),
            selected = "Todos"
          )
        ),

        helpText("As versões e a referência vêm da seleção inicial."),
        helpText("O indicador é lido diretamente dos campos DISTMED_* do SQLite exportado pelo VISUM.")
      ),

      mainPanel(
        width = 9,

        uiOutput("distancia_metricas"),

        panel(
          "Distância média no recorte",
          "A distância média fica em destaque; o volume da matriz 2050 e a comparação com a referência aparecem como informações complementares.",
          uiOutput("distancia_total_ui")
        ),

        panel(
          "Comparação detalhada",
          "Compare grupos ou produtos entre as versões disponíveis.",
          uiOutput("distancia_detalhe_ui")
        ),

        panel(
          "Valores e diferenças",
          "Diferenças em quilômetros e percentuais contra a referência selecionada no Início.",
          downloadButton("distancia_csv", "Baixar resultados do recorte"),
          DT::DTOutput("distancia_tabela")
        ),

        tags$details(
          tags$summary("Cobertura e fonte"),
          p("Cada versão usa a tabela NETWORK de seu arquivo DistMed.sqlite3."),
          p("O painel utiliza seis grupos de carga e 42 produtos. Os códigos 701, 801 e 901 permanecem fora do indicador principal e são preservados apenas na auditoria do processamento."),
          DT::DTOutput("distancia_cobertura")
        ),

        tags$details(
          tags$summary("Como calculamos a distância"),
          p("O painel não recalcula a distância a partir de TKU, toneladas ou comprimentos de links."),
          p("A distância média já é calculada na rodada/exportação do VISUM e chega ao painel nos campos DISTMED_CGC, DISTMED_CGNC, DISTMED_GL, DISTMED_GSA, DISTMED_GSM, DISTMED_OGSM e DISTMED_<produto>."),
          p("A unidade é quilômetro, confirmada pela tabela VERSION do SQLite."),
          p("Como o arquivo não fornece um DISTMED_TOTAL, o painel não inventa uma média geral entre grupos. As comparações são apresentadas por grupo ou produto.")
        ),

        # Saídas antigas ficam ocultas para evitar quebrar servidores legados
        # durante a transição.
        div(
          style = "display:none;",
          DT::DTOutput("distancia_produtos_auditoria"),
          DT::DTOutput("distancia_totais_auditoria")
        )
      )
    )
  )
}

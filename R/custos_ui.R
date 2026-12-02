construir_aba_custos <- function() {
  tabPanel("Custos", value = "custos", icon = icon("coins"),
    hero("CUSTOS DE TRANSPORTE", "Custos logísticos",
      "Compare as versões selecionadas a partir dos parâmetros ALFA/BETA e dos carregamentos da rede."),
    uiOutput("custos_disponibilidade"),
    uiOutput("custos_metricas"),
    fluidRow(
      column(7,
        panel("Custo por modo", "Custo total estimado por modo de transporte.",
          saida_grafico_pnl("custos_modo_plot", height = "400px"))),
      column(5,
        panel("Custo unitário por modo", "Custo médio em R$/TKU.",
          saida_grafico_pnl("custos_modo_tku_plot", height = "400px")))
    ),
    sidebarLayout(
      sidebarPanel(
        h3("Explorar custos"),
        selectInput("custos_visao", "Detalhamento",
          c("Grupo de carga" = "grupo",
            "Produto" = "produto",
            "Modo × grupo" = "modo_grupo")),
        selectInput("custos_modo", "Modo · visão modo × grupo", "Todos"),
        helpText("Os GTYPE não classificados nos quatro modos da análise são desconsiderados."),
        helpText("Custo = (ALFA + BETA × distância) × tonelagem carregada no link.")
      ),
      mainPanel(
        panel("Comparação por categoria",
          "Até 15 categorias com maior diferença absoluta de custo.",
          saida_grafico_pnl("custos_detalhe_plot", height = "610px")),
        panel("Tabela completa",
          "Custos, TKU, custo por TKU e diferenças em relação à referência escolhida.",
          DT::DTOutput("custos_tabela"))
      )
    ),
    tags$details(
      tags$summary("Auditoria e parâmetros"),
      panel("Consistência dos carregamentos",
        "Conferência de T_grupo contra a soma dos produtos.",
        DT::DTOutput("custos_auditoria")),
      panel("Parâmetros ALFA/BETA",
        "Parâmetros médios utilizados nas versões selecionadas.",
        DT::DTOutput("custos_parametros"))
    ),
    div(class = "insight",
      "A tonelagem acumulada nos links representa carga em passagem e não deve ser interpretada como TU único transportado. Para comparação entre cenários, priorize custo total, TKU e custo/TKU.")
  )
}

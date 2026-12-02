construir_aba_tku <- function() {
  tabPanel("TKU", value = "tku", icon = icon("chart-bar"),
    hero("TKU", "Rede, modos e cargas", "Resultados das versões selecionadas, com diferenças contra a referência."),
    uiOutput("tku_disponibilidade"),
    uiOutput("tku_metricas"),
    fluidRow(
      column(5, panel("Divisão modal", "Participação no total modal de cada versão.",
        saida_grafico_pnl("participacao_plot", height = "390px"))),
      column(7, panel("TKU por modo", "Bilhões de toneladas-quilômetro.",
        saida_grafico_pnl("modos_plot", height = "390px")))
    ),
    sidebarLayout(
      sidebarPanel(
        h3("Explorar cargas"),
        selectInput("tku_visao", "Detalhamento",
          c("Grupo de carga" = "grupo", "Produto" = "produto", "Modo × grupo" = "modo_grupo")),
        selectizeInput("tku_modo", "Modo · visão modo × grupo", choices = NULL,
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os modos")),
        selectizeInput("tku_grupo", "Grupos de carga", choices = NULL,
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os grupos")),
        helpText("Selecione vários modos e grupos de carga. Sem seleção, todos são considerados. Os níveis de detalhamento não devem ser somados entre si.")
      ),
      mainPanel(
        panel("Comparação por carga", "Categorias com maior mudança em relação à referência; até 12 categorias.",
          saida_grafico_pnl("tku_plot", height = "610px")),
        panel("Baixar resumo de TKU", "Valores e diferenças por categoria, considerando todos os itens do filtro selecionado.",
          downloadButton("tku_resumo_download", "Baixar resumo CSV", icon = icon("download")))
      )
    )
  )
}

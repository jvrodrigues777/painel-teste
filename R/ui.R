hero <- function(tag, titulo, subtitulo) {
  div(class = "hero", div(class = "eyebrow", tag), h1(titulo), p(subtitulo))
}

panel <- function(titulo, descricao, ...) {
  div(class = "panel-card", h3(titulo), p(class = "sub", descricao), ...)
}

saida_grafico_portos <- function(id, height) {
  saida_grafico_pnl(id, height = height)
}

saida_mapa_portos <- function(id, height) {
  if (isTRUE(plotly_disponivel)) {
    plotly::plotlyOutput(id, height = height)
  } else {
    div(class = "insight", "Mapa indisponível. Instale os pacotes da atualização para habilitá-lo.")
  }
}

construir_ui <- function(cadastro, selecionados) {
  referencia <- cadastro$cenario_id[cadastro$referencia_padrao][1]
  if (is.na(referencia) || !referencia %in% selecionados) referencia <- selecionados[1]

  navbarPage(
    title = tagList(div(class = "brand-symbol", icon("project-diagram")), span("PNL", strong("2050"))),
    id = "pagina",
    header = tagList(
      tags$head(
        includeCSS(file.path(APP_DIR, "www", "styles.css")),
        includeCSS(file.path(APP_DIR, "www", "home_executiva.css")),
        includeCSS(file.path(APP_DIR, "www", "styles_painel_extra.css")),
        tags$script(src = "mapas_portos.js?v=20261001-2"),
        tags$script(src = "ajuste_grafico_antaq.js?v=20261021-5"),
        tags$script(src = "mapas_ferrovias.js?v=20261002-1"),
        tags$script(src = "global_loading.js?v=20261201-1"),
        tags$link(rel = "stylesheet", href = "styles_ferrovias.css?v=20261002-1"),
        div(
          id = "pnl-global-loading",
          div(class = "pnl-loading-line"),
          div(
            class = "pnl-loading-label",
            span(class = "pnl-loading-status", "Atualizando resultados"),
            " · ",
            span(class = "pnl-loading-percent", "0%")
          )
        )
      ),
      div(class = "global-selection", uiOutput("recorte_global"))
    ),
    construir_aba_inicio(cadastro, selecionados, referencia),
    construir_aba_matrizes(),
    construir_aba_tku(),
    construir_aba_ferrovias(cadastro, selecionados, referencia),
    construir_aba_portos(cadastro, selecionados, referencia),
    construir_aba_carregamentos(),
    construir_aba_emissoes(),
    construir_aba_distancia(),
    construir_aba_custos(),
    construir_aba_empreendimentos(),
    construir_aba_metodo()
  )
}

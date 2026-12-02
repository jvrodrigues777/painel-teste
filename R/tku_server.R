registrar_tku <- function(input, output, session, autenticado, selecionados,
                          referencia, cadastro, revisao, nome_cenario,
                          aviso_dados, comparar, pasta_cenarios) {
  filtros <- criar_atualizador_filtros(session, input)

  tku_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), input$pagina %in% c("inicio", "tku", "metodo"))
    revisao()
    carregar_resultados(selecionados(), "tku", pasta_cenarios)
  })

  shiny::observeEvent(tku_resultados(), {
    d <- tku_resultados()$dados
    filtros$multiplo("tku_modo", d$modo[nzchar(d$modo)])
    filtros$multiplo("tku_grupo", d$grupo_carga[nzchar(d$grupo_carga)])
  })

  tku_geral <- shiny::reactive({
    d <- tku_resultados()$dados
    d <- d[d$nivel == "geral", , drop = FALSE]
    d$categoria <- rep("Rede total", nrow(d))
    comparar(somar_categorias(d, "categoria", "tku"))
  })

  tku_modal <- shiny::reactive({
    d <- tku_resultados()$dados
    d <- d[d$nivel == "modo", , drop = FALSE]
    comparar(somar_categorias(d, "modo", "tku"))
  })

  tku_carga <- shiny::reactive({
    shiny::req(input$tku_visao)
    d <- tku_resultados()$dados
    d <- d[d$nivel == input$tku_visao, , drop = FALSE]
    if (input$tku_visao == "modo_grupo") d <- filtrar_porto_multi(d, "modo", input$tku_modo)
    d <- filtrar_porto_multi(d, "grupo_carga", input$tku_grupo)
    d$categoria <- switch(input$tku_visao,
      grupo = texto(d$nome_grupo, "Não informado"),
      produto = d$produto,
      modo_grupo = paste(d$nome_grupo, d$modo, sep = " · "))
    comparar(somar_categorias(d, "categoria", "tku"))
  })

  output$tku_disponibilidade <- shiny::renderUI(aviso_dados(tku_resultados()))

  output$tku_metricas <- shiny::renderUI({
    d <- tku_geral()
    div(class = "metric-grid", lapply(selecionados(), function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      valor <- if (nrow(z) && is.finite(z$valor[1])) paste(num(z$valor[1] / 1e9, 2), "bi TKU") else "Sem dados"
      sub <- if (id == referencia()) {
        "Referência selecionada"
      } else if (nrow(z) && is.finite(z$variacao_pct[1])) {
        paste0(if (z$variacao_pct[1] > 0) "+" else "", num(z$variacao_pct[1]), "% em relação à referência")
      } else {
        "Sem variação percentual comparável"
      }
      div(class = paste("metric", if (id == cenario_referencia_padrao) "blue" else "primary"),
        div(class = "label-text", nome_cenario(id)),
        div(class = "value", valor),
        div(class = "detail", sub))
    }))
  })

  renderizar_tku <- function(fn) {
    if (isTRUE(plotly_disponivel)) plotly::renderPlotly(fn(TRUE)) else shiny::renderPlot(fn(FALSE))
  }

  output$modos_plot <- renderizar_tku(function(interativo) {
    grafico_comparativo(
      tku_modal(), cadastro(), selecionados(),
      interativo = interativo, altura = 390L, filename = "tku_por_modo"
    )
  })

  output$participacao_plot <- renderizar_tku(function(interativo) {
    grafico_participacao(
      tku_modal(), cadastro(), selecionados(),
      interativo = interativo, altura = 390L, filename = "tku_participacao_modal"
    )
  })

  output$tku_plot <- renderizar_tku(function(interativo) {
    grafico_comparativo(
      tku_carga(), cadastro(), selecionados(),
      maximo = numero_categorias_grafico,
      interativo = interativo, altura = 610L, filename = "tku_comparacao_cargas"
    )
  })

  output$tku_resumo_download <- shiny::downloadHandler(
    filename = function() {
      paste0("PNL2050_TKU_resumo_", input$tku_visao, "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      resumo <- tabela_comparativa(tku_carga(), 1e9, "bi TKU", 3)
      utils::write.csv2(resumo, file = file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    },
    contentType = "text/csv"
  )

  list(tku_geral = tku_geral, tku_resultados = tku_resultados)
}

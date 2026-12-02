# ============================================================
# custos_server.R
# Painel PNL 2050
# Servidor de custos para múltiplos cenários.
# ============================================================

registrar_custos <- function(
    input, output, session,
    selecionados, referencia, cadastro, revisao,
    pasta
) {

  resultados <- reactive({
    req(input$pagina %in% c("inicio", "custos"))
    revisao()
    carregar_custos(
      pasta = pasta,
      ids = selecionados(),
      cadastro = cadastro(),
      detalhes = identical(input$pagina, "custos")
    )
  })

  output$custos_disponibilidade <- renderUI({
    r <- resultados()
    ids <- selecionados()

    if (!length(ids)) {
      return(div(class = "insight",
                 "Escolha ao menos um cenário na página inicial."))
    }

    if (!length(r$problemas)) return(NULL)

    div(
      class = "insight",
      strong("Disponibilidade neste recorte  "),
      paste(
        paste(
          cadastro()$nome[match(names(r$problemas),
                                cadastro()$cenario_id)],
          r$problemas,
          sep = ": "
        ),
        collapse = " · "
      )
    )
  })

  output$custos_metricas <- renderUI({
    d <- resultados()$geral
    ids <- selecionados()

    if (!nrow(d)) return(NULL)

    cards <- lapply(ids, function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      nome <- cadastro()$nome[
        match(id, cadastro()$cenario_id)
      ]

      if (!nrow(z)) {
        return(div(
          class = "metric",
          div(class = "label-text", nome),
          div(class = "value", "—"),
          div(class = "detail", "Sem resultado")
        ))
      }

      esc <- custos_escala(z$custo[1])

      div(
        class = if (id == referencia())
          "metric primary" else "metric",
        div(class = "label-text", nome),
        div(
          class = "value",
          paste0(
            "R$ ",
            custos_fmt(z$custo[1] / esc$div, 2)
          )
        ),
        div(
          class = "detail",
          paste0(
            sub("^R\\$ ", "", esc$unidade),
            " · ",
            custos_fmt(z$custo_por_tku[1], 4),
            " R$/TKU",
            if (id == referencia()) " · Referência" else ""
          )
        )
      )
    })

    div(class = "metric-grid", cards)
  })

  modo_comparado <- reactive({
    d <- resultados()$modo
    if (!nrow(d)) return(d)

    d <- d[
      !is.na(d$div_modal) &
        d$div_modal %in% names(custos_modos),
      ,
      drop = FALSE
    ]

    d$categoria <- unname(custos_modos[d$div_modal])
    comparar_custos(d, referencia(), "categoria")
  })

  observeEvent(modo_comparado(), {
    d <- modo_comparado()
    modos <- sort(unique(as.character(d$categoria)))
    escolhas <- c("Todos", modos)
    atual <- isolate(input$custos_modo)

    if (is.null(atual) || !atual %in% escolhas) {
      atual <- "Todos"
    }

    updateSelectInput(
      session,
      "custos_modo",
      choices = escolhas,
      selected = atual
    )
  }, ignoreInit = FALSE)

  renderizar_custos <- function(fn) {
    if (isTRUE(plotly_disponivel)) plotly::renderPlotly(fn(TRUE)) else shiny::renderPlot(fn(FALSE))
  }

  output$custos_modo_plot <- renderizar_custos(function(interativo) {
    grafico_custos_cenarios(
      modo_comparado(),
      cadastro(),
      selecionados(),
      valor = "custo",
      categoria = "categoria",
      interativo = interativo,
      altura = 400L,
      filename = "custos_por_modo"
    )
  })

  output$custos_modo_tku_plot <- renderizar_custos(function(interativo) {
    grafico_custos_cenarios(
      modo_comparado(),
      cadastro(),
      selecionados(),
      valor = "custo_por_tku",
      categoria = "categoria",
      ylab = "R$/TKU",
      interativo = interativo,
      altura = 400L,
      filename = "custos_unitario_por_modo"
    )
  })

  detalhe <- reactive({
    req(input$custos_visao)

    r <- resultados()

    if (input$custos_visao == "grupo") {
      d <- r$grupo
      if (!nrow(d)) return(d)
      d$categoria <- ifelse(
        d$grupo %in% names(custos_grupos),
        unname(custos_grupos[d$grupo]),
        d$grupo
      )
      return(comparar_custos(d, referencia(), "categoria"))
    }

    if (input$custos_visao == "produto") {
      d <- agrupar_produtos_custos(r$produto)
      if (!nrow(d)) return(d)
      d$categoria <- as.character(d$produto)
      return(comparar_custos(d, referencia(), "categoria"))
    }

    d <- r$modo_grupo
    if (!nrow(d)) return(d)

    d <- d[
      !is.na(d$div_modal) &
        d$div_modal %in% names(custos_modos),
      ,
      drop = FALSE
    ]

    d$modo_nome <- unname(custos_modos[d$div_modal])

    if (!is.null(input$custos_modo) &&
        input$custos_modo != "Todos") {
      d <- d[
        d$modo_nome == input$custos_modo,
        ,
        drop = FALSE
      ]
    }

    d$grupo_nome <- ifelse(
      d$grupo %in% names(custos_grupos),
      unname(custos_grupos[d$grupo]),
      d$grupo
    )

    d$categoria <- paste(
      d$grupo_nome,
      d$modo_nome,
      sep = " · "
    )

    comparar_custos(d, referencia(), "categoria")
  })

  output$custos_detalhe_plot <- renderizar_custos(function(interativo) {
    grafico_custos_cenarios(
      detalhe(),
      cadastro(),
      selecionados(),
      valor = "custo",
      categoria = "categoria",
      maximo = 15L,
      interativo = interativo,
      altura = 610L,
      filename = "custos_detalhe_categoria"
    )
  })

  output$custos_tabela <- DT::renderDT({
    d <- detalhe()

    validate(
      need(nrow(d) > 0, "Nenhum resultado neste recorte.")
    )

    d <- d[
      order(-abs(d$diferenca_custo)),
      ,
      drop = FALSE
    ]

    nomes <- setNames(
      cadastro()$nome,
      cadastro()$cenario_id
    )

    tabela <- data.frame(
      Versão = unname(nomes[d$cenario_id]),
      Categoria = d$categoria,
      `Custo total (R$ bi)` =
        round(d$custo / 1e9, 3),
      `Diferença vs. referência (R$ bi)` =
        round(d$diferenca_custo / 1e9, 3),
      `Variação custo (%)` =
        round(d$variacao_custo_pct, 2),
      `TKU (bi)` =
        round(d$tku / 1e9, 3),
      `Custo/TKU (R$)` =
        round(d$custo_por_tku, 4),
      `Variação custo/TKU (%)` =
        round(d$variacao_custo_por_tku_pct, 2),
      check.names = FALSE
    )

    dt_pnl(tabela)
  })

  output$custos_auditoria <- DT::renderDT({
    d <- resultados()$auditoria

    validate(
      need(nrow(d) > 0,
           "Auditoria de custos não disponível.")
    )

    mostrar <- intersect(
      c(
        "cenario",
        "grupo",
        "soma_diferenca",
        "max_abs_diferenca",
        "n_divergentes",
        "perc_linhas_divergentes"
      ),
      names(d)
    )

    dt_pnl(d[, mostrar, drop = FALSE])
  })

  output$custos_parametros <- DT::renderDT({
    d <- resultados()$parametros

    validate(
      need(nrow(d) > 0,
           "Parâmetros ALFA/BETA não disponíveis.")
    )

    mostrar <- intersect(
      c(
        "cenario",
        "GTYPE",
        "div_modal",
        "grupo",
        "alfa_min",
        "alfa_max",
        "alfa_media",
        "beta_min",
        "beta_max",
        "beta_media"
      ),
      names(d)
    )

    dt_pnl(d[, mostrar, drop = FALSE])
  })

  list(
    resultados = resultados
  )
}

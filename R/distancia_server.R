# ==============================================================================
# SERVIDOR - DISTÂNCIA MÉDIA DIRETA DO VISUM
# Módulo compatível com app.R:
# registrar_distancia(input, output, session, selecionados, referencia,
#                     cadastro, revisao, APP_DIR)
# ==============================================================================

registrar_distancia <- function(
    input, output, session,
    selecionados, referencia,
    cadastro, revisao, pasta) {

  # No app principal, cadastro pode ser uma reactive().
  # Normalizamos aqui para aceitar tanto data.frame quanto reactive.
  cadastro_atual <- reactive({
    if (is.function(cadastro)) cadastro() else cadastro
  })

  distancia_catalogo <- reactive({
    revisao()
    distancia_catalogo_produtos(pasta)
  })

  distancia_resultado <- reactive({
    req(identical(input$pagina, "distancia"))
    revisao()
    distancia_ler_resultados(
      pasta = pasta,
      cadastro = cadastro_atual(),
      ids = selecionados()
    )
  })

  distancia_disponiveis <- reactive({
    r <- distancia_resultado()
    r$estados$cenario_id[r$estados$status == "Disponível"]
  })

  observeEvent(
    list(input$distancia_grupo, distancia_resultado()),
    {
      r <- distancia_resultado()
      d <- r$dados

      # GUARD_DISTANCIA_SEM_DADOS
      if (
        !is.data.frame(d) ||
        !nrow(d) ||
        !all(c("nivel", "grupo", "produto_id") %in% names(d))
      ) {
        updateSelectInput(
          session,
          "distancia_produto",
          choices = c("Todos os produtos" = "Todos"),
          selected = "Todos"
        )
        return()
      }

      grupo <- if (is.null(input$distancia_grupo)) "Todos" else input$distancia_grupo

      produtos <- d[
        d$nivel == "produto" &
          (grupo == "Todos" | d$grupo == grupo),
        c("produto_chave", "produto_id", "produto", "grupo"),
        drop = FALSE
      ]

      produtos <- produtos[!duplicated(produtos$produto_chave), , drop = FALSE]

      escolhas <- c("Todos os produtos" = "Todos")

      if (nrow(produtos)) {
        nome_produto <- as.character(produtos$produto)
        faltante <- is.na(nome_produto) | !nzchar(trimws(nome_produto)) | grepl("^Produto [0-9]+$", nome_produto)
        if (any(faltante)) {
          catalogo <- distancia_catalogo()
          nome_catalogo <- catalogo$produto[match(as.character(produtos$produto_id), catalogo$produto_id)]
          usar <- faltante & !is.na(nome_catalogo) & nzchar(trimws(nome_catalogo))
          nome_produto[usar] <- nome_catalogo[usar]
        }
        codigo <- as.character(produtos$produto_id)
        rotulos <- ifelse(
          is.na(nome_produto) | !nzchar(trimws(nome_produto)),
          paste("Produto", codigo),
          nome_produto
        )
        escolhas <- c(escolhas, setNames(produtos$produto_chave, rotulos))
      }

      atual <- isolate(input$distancia_produto)
      if (is.null(atual) || !atual %in% unname(escolhas)) atual <- "Todos"

      updateSelectInput(
        session,
        "distancia_produto",
        choices = escolhas,
        selected = atual
      )
    },
    ignoreInit = FALSE
  )

  observeEvent(input$distancia_limpar, {
    updateSelectInput(session, "distancia_grupo", selected = "Todos")
    updateSelectInput(session, "distancia_produto", selected = "Todos")
    updateSelectInput(session, "distancia_detalhamento", selected = "grupo")
    updateSliderInput(session, "distancia_top", value = 12)
  })

  output$distancia_status <- renderUI({
    e <- distancia_resultado()$estados
    if (!nrow(e)) return(div(class = "insight", "Nenhuma versão selecionada."))

    indisponiveis <- e[e$status != "Disponível", , drop = FALSE]

    if (!nrow(indisponiveis)) {
      return(div(
        class = "matriz-nota",
        "DistMed disponível para todas as versões selecionadas."
      ))
    }

    div(
      class = "insight",
      tags$b("Versões ainda sem DistMed: "),
      paste(indisponiveis$cenario, collapse = " · ")
    )
  })

  distancia_principal <- reactive({
    req(input$distancia_grupo, input$distancia_produto)

    r <- distancia_resultado()

    # Quando produto = Todos, apresentamos o grupo selecionado.
    # Quando grupo também = Todos, a área principal usa os seis grupos.
    d <- distancia_recortar(
      dados = r$dados,
      cadastro = cadastro_atual(),
      ids = selecionados(),
      grupo = input$distancia_grupo,
      produto = input$distancia_produto,
      nivel = "principal",
      modo = "Todos"
    )

    distancia_comparar(d, referencia())
  })

  distancia_categoria_unica <- reactive({
    d <- distancia_principal()
    if (!nrow(d)) return(d)

    if (input$distancia_produto != "Todos") {
      return(d)
    }

    if (input$distancia_grupo != "Todos") {
      return(d)
    }

    # Sem filtro específico não existe DISTMED_TOTAL.
    # Para os cards não agregamos artificialmente os seis grupos.
    d[0, , drop = FALSE]
  })

  distancia_volume_2050 <- reactive({
    req(input$distancia_grupo, input$distancia_produto)

    distancia_volume_matriz_2050(
      pasta = pasta,
      grupo = input$distancia_grupo,
      produto_chave = input$distancia_produto
    )
  })

  distancia_rotulo_recorte <- reactive({
    d <- distancia_categoria_unica()

    if (input$distancia_produto != "Todos" && nrow(d)) {
      z <- d[!is.na(d$produto) & nzchar(d$produto), , drop = FALSE]
      if (nrow(z)) {
        return(paste0(
          z$produto[1],
          " · ",
          z$grupo[1]
        ))
      }
    }

    if (input$distancia_grupo != "Todos") {
      descricao <- unname(distancia_grupos[input$distancia_grupo])
      if (length(descricao) && !is.na(descricao)) {
        return(paste0(input$distancia_grupo, " · ", descricao))
      }
      return(input$distancia_grupo)
    }

    "Selecione um grupo de carga ou produto"
  })

  output$distancia_metricas <- renderUI({
    ids <- selecionados()
    r <- distancia_resultado()
    d <- distancia_categoria_unica()
    volume <- distancia_volume_2050()
    ref_id <- referencia()
    cad <- cadastro_atual()
    ref_nome <- cad$nome[match(ref_id, cad$cenario_id)]
    rotulo_recorte <- distancia_rotulo_recorte()

    cards <- lapply(ids, function(id) {
      nome_cenario <- cad$nome[match(id, cad$cenario_id)]
      estado <- r$estados[r$estados$cenario_id == id, , drop = FALSE]

      if (!nrow(estado) || estado$status != "Disponível") {
        return(div(
          class = "metric distancia-card",
          div(class = "label-text", nome_cenario),
          div(class = "value", "Sem DistMed"),
          div(class = "distancia-card-main-label", "Distância média percorrida"),
          div(
            class = "distancia-card-info",
            div(tags$strong("Recorte: "), rotulo_recorte),
            div(tags$strong("Volume da matriz 2050: "), distancia_formatar_volume(volume$valor_t)),
            div(tags$strong("Referência: "), ref_nome),
            div(tags$strong("Comparação: "), "indisponível até esta versão ter DistMed")
          )
        ))
      }

      z <- d[d$cenario_id == id, , drop = FALSE]

      if (!nrow(z) || !is.finite(z$distancia_km[1])) {
        texto <- if (
          input$distancia_grupo == "Todos" &&
          input$distancia_produto == "Todos"
        ) "Selecione um grupo ou produto" else "Sem valor"

        return(div(
          class = "metric distancia-card",
          div(class = "label-text", nome_cenario),
          div(class = "value", texto),
          div(class = "distancia-card-main-label", "Distância média percorrida"),
          div(
            class = "distancia-card-info",
            div(tags$strong("Recorte: "), rotulo_recorte),
            div(tags$strong("Volume da matriz 2050: "), distancia_formatar_volume(volume$valor_t)),
            div(tags$strong("Referência: "), ref_nome)
          )
        ))
      }

      dif_txt <- distancia_formatar_km(z$diferenca_km[1], sinal = TRUE)
      var_txt <- distancia_formatar_pct(z$variacao_pct[1], sinal = TRUE)

      # Para a própria referência deixamos explicitamente zero.
      if (identical(as.character(id), as.character(ref_id))) {
        dif_txt <- "0,0 km"
        var_txt <- "0,0%"
      }

      div(
        class = "metric primary distancia-card",
        div(class = "label-text", nome_cenario),
        div(
          class = "value",
          distancia_formatar_km(z$distancia_km[1])
        ),
        div(class = "distancia-card-main-label", "Distância média percorrida"),
        div(
          class = "distancia-card-info",
          div(tags$strong("Recorte: "), rotulo_recorte),
          div(tags$strong("Volume da matriz 2050: "), distancia_formatar_volume(volume$valor_t)),
          div(tags$strong("Referência: "), ref_nome),
          div(tags$strong("Diferença da distância: "), dif_txt),
          div(tags$strong("Variação da distância: "), var_txt)
        )
      )
    })

    do.call(div, c(list(class = "metric-grid"), cards))
  })

  output$distancia_total_ui <- renderUI({
    d <- distancia_principal()
    req(nrow(d))

    if (
      input$distancia_grupo == "Todos" &&
      input$distancia_produto == "Todos"
    ) {
      return(div(
        class = "insight",
        "O DistMed não possui um total geral. Selecione um grupo de carga ou produto para comparar uma única distância média entre as versões."
      ))
    }

    z <- d[is.finite(d$distancia_km), , drop = FALSE]
    if (!nrow(z)) {
      return(div(class = "insight", "Sem valor disponível neste recorte."))
    }

    plotOutput("distancia_total_plot", height = "330px")
  })

  output$distancia_total_plot <- renderPlot({
    d <- distancia_principal()
    d <- d[is.finite(d$distancia_km), , drop = FALSE]
    validate(need(nrow(d), "Sem distância disponível."))

    d$cenario_id <- factor(d$cenario_id, levels = selecionados())
    nomes <- setNames(cadastro_atual()$nome, cadastro_atual()$cenario_id)
    paleta <- setNames(cadastro_atual()$cor, cadastro_atual()$cenario_id)

    ggplot2::ggplot(
      d,
      ggplot2::aes(x = cenario_id, y = distancia_km, fill = cenario_id)
    ) +
      ggplot2::geom_col(width = .62, show.legend = FALSE) +
      ggplot2::geom_text(
        ggplot2::aes(
          label = paste0(
            formatC(
              distancia_km,
              format = "f", digits = 1,
              big.mark = ".", decimal.mark = ","
            ),
            " km"
          )
        ),
        vjust = -0.35,
        size = 3.8
      ) +
      ggplot2::scale_x_discrete(labels = nomes[selecionados()], drop = FALSE) +
      ggplot2::scale_fill_manual(values = paleta) +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0, .12))
      ) +
      ggplot2::labs(x = NULL, y = "Distância média percorrida (km)") +
      tema_pnl()
  })

  distancia_detalhe <- reactive({
    req(input$distancia_detalhamento)

    r <- distancia_resultado()

    d <- distancia_recortar(
      dados = r$dados,
      cadastro = cadastro_atual(),
      ids = selecionados(),
      grupo = input$distancia_grupo,
      produto = "Todos",
      nivel = input$distancia_detalhamento,
      modo = "Todos"
    )

    distancia_comparar(d, referencia())
  })

  output$distancia_detalhe_ui <- renderUI({
    d <- distancia_detalhe()
    if (!nrow(d) || !any(is.finite(d$distancia_km))) {
      return(div(class = "insight", "Sem dados para a comparação detalhada."))
    }

    plotOutput("distancia_detalhe_plot", height = "480px")
  })

  output$distancia_detalhe_plot <- renderPlot({
    d <- distancia_detalhe()
    d <- d[is.finite(d$distancia_km), , drop = FALSE]
    validate(need(nrow(d), "Sem dados."))

    # Seleciona categorias de maior amplitude entre as versões.
    amp <- aggregate(
      distancia_km ~ categoria,
      data = d,
      FUN = function(x) diff(range(x, na.rm = TRUE))
    )
    amp <- amp[order(-amp$distancia_km), , drop = FALSE]

    top_n <- min(input$distancia_top, nrow(amp))
    cats <- head(amp$categoria, top_n)
    d <- d[d$categoria %in% cats, , drop = FALSE]

    d$categoria <- factor(d$categoria, levels = rev(cats))
    d$cenario_id <- factor(d$cenario_id, levels = selecionados())

    nomes <- setNames(cadastro_atual()$nome, cadastro_atual()$cenario_id)
    paleta <- setNames(cadastro_atual()$cor, cadastro_atual()$cenario_id)

    ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = categoria,
        y = distancia_km,
        fill = cenario_id
      )
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = .8, preserve = "single"),
        width = .68,
        na.rm = TRUE
      ) +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(
        values = paleta,
        breaks = selecionados(),
        labels = nomes[selecionados()]
      ) +
      ggplot2::labs(
        x = NULL,
        y = "Distância média percorrida (km)",
        fill = NULL
      ) +
      tema_pnl()
  })

  output$distancia_tabela <- DT::renderDT({
    d <- distancia_principal()

    if (
      input$distancia_grupo == "Todos" &&
      input$distancia_produto == "Todos"
    ) {
      d <- distancia_detalhe()
    }

    if (!nrow(d)) return(DT::datatable(data.frame()))

    tabela <- data.frame(
      Cenário = d$cenario,
      Nível = ifelse(d$nivel == "grupo", "Grupo de carga", "Produto"),
      Grupo = d$grupo,
      Produto = ifelse(d$nivel == "produto", d$produto, ""),
      `Distância média (km)` = round(d$distancia_km, 2),
      `Referência (km)` = round(d$referencia_km, 2),
      `Diferença (km)` = round(d$diferenca_km, 2),
      `Variação (%)` = round(d$variacao_pct, 2),
      Leitura = d$leitura,
      check.names = FALSE
    )

    DT::datatable(
      tabela,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 12, scrollX = TRUE)
    )
  })

  output$distancia_csv <- downloadHandler(
    filename = function() {
      paste0("distancia_media_", Sys.Date(), ".csv")
    },
    content = function(file) {
      d <- distancia_principal()
      if (
        input$distancia_grupo == "Todos" &&
        input$distancia_produto == "Todos"
      ) {
        d <- distancia_detalhe()
      }
      write.csv2(d, file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
    }
  )

  output$distancia_cobertura <- DT::renderDT({
    e <- distancia_resultado()$estados

    tabela <- data.frame(
      Cenário = e$cenario,
      Status = e$status,
      Fonte = ifelse(
        e$status == "Disponível",
        "NETWORK · DISTMED_*",
        ""
      ),
      Unidade = ifelse(e$status == "Disponível", "km", ""),
      Observação = e$observacao,
      check.names = FALSE
    )

    DT::datatable(
      tabela,
      rownames = FALSE,
      options = list(dom = "t", scrollX = TRUE)
    )
  })

  # Saídas mantidas apenas para compatibilidade com a UI anterior.
  output$distancia_produtos_auditoria <- DT::renderDT({
    DT::datatable(
      data.frame(
        Informação = "Os produtos são lidos diretamente de DISTMED_<produto>."
      ),
      rownames = FALSE,
      options = list(dom = "t")
    )
  })

  output$distancia_totais_auditoria <- DT::renderDT({
    DT::datatable(
      data.frame(
        Informação = "Não existe DISTMED_TOTAL; nenhuma média geral é estimada."
      ),
      rownames = FALSE,
      options = list(dom = "t")
    )
  })

  # Estado retornado por compatibilidade com o app principal.
  # O painel atual não precisa usar este objeto para renderizar a aba.
  list(
    resultado = distancia_resultado,
    disponiveis = distancia_disponiveis
  )
}

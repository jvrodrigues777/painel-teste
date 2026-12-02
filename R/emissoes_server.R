registrar_emissoes <- function(input, output, session, selecionados, referencia, cadastro, revisao, pasta) {
  ids <- shiny::reactive(cadastro()$cenario_id[cadastro()$cenario_id %in% selecionados()])
  ref <- shiny::reactive({
    if (!length(ids())) return(NA_character_)
    r <- referencia()
    if (length(r) && r %in% ids()) r else ids()[1]
  })
  grupo <- shiny::reactive(if (is.null(input$emissoes_grupo) || !input$emissoes_grupo %in% names(emissoes_grupos)) "Todos" else input$emissoes_grupo)
  modo <- shiny::reactive(if (is.null(input$emissoes_modo) || !input$emissoes_modo %in% names(emissoes_cores)) "Todos" else input$emissoes_modo)
  resultados <- shiny::reactive({ shiny::req(identical(input$pagina, "emissoes")); revisao(); emissoes_ler_resultados(pasta, cadastro(), ids()) })
  totais <- shiny::reactive(emissoes_comparar(emissoes_resumir(resultados()$dados, ids(), cadastro(), grupo(), modo()), ref()))
  modais <- shiny::reactive(emissoes_comparar(emissoes_resumir(resultados()$dados, ids(), cadastro(), grupo(), modo(), TRUE), ref()))
  roscas_ids <- shiny::reactive({
    n <- if (identical(input$emissoes_nroscas, "3")) 3L else 2L
    z <- c(input$emissoes_rosca_a, input$emissoes_rosca_b, if (n == 3L) input$emissoes_rosca_c)
    unique(z[z %in% ids() & nzchar(z)])
  })
  atualizar_roscas <- function(limpar = FALSE) {
    d <- cadastro(); escolhidos <- ids()
    ref_padrao <- if (exists("cenario_referencia_padrao", inherits = TRUE)) cenario_referencia_padrao else "base_13a"
    preferidos <- c(if (ref_padrao %in% escolhidos) ref_padrao else ref(), escolhidos)
    preferidos <- unique(preferidos[preferidos %in% escolhidos])
    usados <- character()
    for (i in seq_along(c("a", "b", "c"))) {
      sufixo <- c("a", "b", "c")[i]
      nome <- paste0("emissoes_rosca_", sufixo)
      atuais <- if (limpar) NULL else input[[nome]]
      disponiveis <- setdiff(preferidos, usados)
      escolha <- if (length(atuais) && atuais %in% disponiveis) atuais else if (length(disponiveis)) disponiveis[1] else ""
      usados <- c(usados, escolha)
      escolhas <- setNames(disponiveis, d$nome[match(disponiveis, d$cenario_id)])
      # B/C podem ficar sem versão quando apenas uma/duas foram selecionadas.
      if (i > 1L) escolhas <- c("Sem versão" = "", escolhas)
      shiny::updateSelectInput(session, nome, choices = escolhas, selected = escolha)
    }
  }
  shiny::observeEvent(list(ids(), ref(), input$emissoes_rosca_a, input$emissoes_rosca_b, input$emissoes_rosca_c),
    atualizar_roscas(), ignoreNULL = FALSE)
  shiny::observeEvent(input$emissoes_limpar, {
    shiny::updateSelectInput(session, "emissoes_grupo", selected = "Todos")
    shiny::updateSelectInput(session, "emissoes_modo", selected = "Todos")
    shiny::updateRadioButtons(session, "emissoes_nroscas", selected = "2")
    atualizar_roscas(TRUE)
  })

  output$emissoes_status <- shiny::renderUI({
    if (!length(ids())) return(div(class = "insight", "Selecione as versões que deseja analisar na aba Início."))
    e <- resultados()$estados
    problema <- e[e$status != "Disponível", , drop = FALSE]
    incompletos <- totais()[totais()$status == "Incompleto", , drop = FALSE]
    div(class = "insight",
      p("Recorte: ", grupo(), " · ", modo(), ". Referência: ", cadastro()$nome[match(ref(), cadastro()$cenario_id)], "."),
      if (nrow(problema)) tagList(p("Execute o script 14 com o painel parado para preparar ou atualizar os resultados:"),
        tags$ul(lapply(seq_len(nrow(problema)), function(i) tags$li(strong(problema$cenario[i]), ": ", problema$observacao[i])))),
      if (nrow(incompletos)) p("Total incompleto em: ", paste(incompletos$cenario, collapse = ", "),
        ". A parcela conhecida e as pendências estão na cobertura; esses totais não entram nas comparações."),
      if (!nrow(problema) && !nrow(incompletos)) p("Resultados preparados disponíveis para todas as versões do recorte."))
  })
  output$emissoes_metricas <- shiny::renderUI({
    z <- totais()
    if (!nrow(z)) return(NULL)
    d <- cadastro()
    div(class = "emissoes-metricas", lapply(seq_len(nrow(z)), function(i) {
      x <- z[i, , drop = FALSE]
      classe <- if (is.finite(x$diferenca_tco2e) && x$diferenca_tco2e < 0) "reducao" else if (is.finite(x$diferenca_tco2e) && x$diferenca_tco2e > 0) "aumento" else ""
      delta <- if (x$cenario_id == ref() && is.finite(x$emissao_tco2e)) "Referência da comparação" else if (is.finite(x$diferenca_tco2e))
        paste0("Δ ", emissoes_num(x$diferenca_tco2e), " tCO₂e · ", if (is.finite(x$variacao_pct)) paste0(emissoes_num(x$variacao_pct), "%") else "Referência zero") else x$status
      div(class = "emissoes-metrica", style = paste0("--cor-cenario:", d$cor[match(x$cenario_id, d$cenario_id)]),
        h4(x$cenario), div(class = "emissoes-valor", emissoes_valor(x$emissao_tco2e)),
        div(class = paste("emissoes-delta", classe), delta),
        if (x$status == "Incompleto") div(class = "emissoes-delta", "Parcela conhecida: ", emissoes_valor(x$emissao_conhecida)))
    }))
  })
  output$emissoes_total_ui <- shiny::renderUI(emissoes_saida_grafico("emissoes_total_plot",
    paste0(max(310, min(1000, 55 * length(ids()) + 80)), "px")))
  output$emissoes_total_plot <- if (plotly_disponivel) plotly::renderPlotly(emissoes_barras(totais(), cadastro(), ids(), FALSE, TRUE)) else
    shiny::renderPlot(emissoes_barras(totais(), cadastro(), ids()))
  output$emissoes_modal_plot <- if (plotly_disponivel) plotly::renderPlotly(emissoes_barras(modais(), cadastro(), ids(), TRUE, TRUE)) else
    shiny::renderPlot(emissoes_barras(modais(), cadastro(), ids(), TRUE))
  output$emissoes_roscas <- shiny::renderUI({
    escolhidos <- roscas_ids()
    if (!length(escolhidos)) return(p(class = "sub", "Escolha as versões acima do gráfico."))
    d <- cadastro()
    div(class = paste("emissoes-roscas", if (length(escolhidos) == 3) "tres" else ""),
      lapply(seq_along(escolhidos), function(i) {
        id <- escolhidos[i]
        ano <- d$ano_matriz[match(id, d$cenario_id)]
        ano <- if (!length(ano) || is.na(ano) || !nzchar(trimws(ano))) "Ano do cenário não informado" else paste("Ano do cenário:", ano)
        div(class = "emissoes-rosca", h4(d$nome[match(id, d$cenario_id)]),
          p(class = "emissoes-rosca-sub", ano), emissoes_saida_grafico(paste0("emissoes_rosca_", i), "300px"))
      }))
  })
  for (i in 1:3) local({
    j <- i
    desenhar <- function(interativo = FALSE) {
      escolhidos <- roscas_ids()
      shiny::req(length(escolhidos) >= j)
      d <- modais(); d <- d[d$cenario_id == escolhidos[j], , drop = FALSE]
      emissoes_rosca(d, interativo)
    }
    output[[paste0("emissoes_rosca_", j)]] <- if (plotly_disponivel) plotly::renderPlotly(desenhar(TRUE)) else shiny::renderPlot(desenhar())
  })
  tabela <- shiny::reactive({
    d <- rbind(totais(), modais())
    if (!nrow(d)) return(data.frame())
    data.frame(Cenário = d$cenario, Categoria = d$categoria,
      `Emissão (tCO2e)` = d$emissao_tco2e, `Referência (tCO2e)` = d$referencia_tco2e,
      `Diferença (tCO2e)` = d$diferenca_tco2e, `Variação (%)` = d$variacao_pct,
      `Parcela conhecida (tCO2e)` = d$emissao_conhecida, `Fatores: cobertura do TKU conhecido (%)` = d$cobertura_tku_pct,
      `Ocorrências sem TKU` = d$linhas_tku_pendente, `Ocorrências sem emissão` = d$linhas_emissao_pendente,
      Cobertura = d$status, Leitura = d$leitura, check.names = FALSE)
  })
  output$emissoes_tabela <- DT::renderDT({
    d <- tabela()
    t <- dt_pnl(d)
    if (nrow(d)) DT::formatRound(t, names(d)[vapply(d, is.numeric, logical(1))], digits = 2,
      mark = ".", dec.mark = ",") else t
  })
  output$emissoes_cobertura <- DT::renderDT({
    e <- resultados()$estados
    if (!nrow(e)) return(dt_pnl(data.frame()))
    d <- totais()
    m <- match(e$cenario_id, d$cenario_id)
    df_cob <- data.frame(
      Cenário = e$cenario, Arquivo = e$status, Preparado = e$preparado_em,
      `Cobertura do recorte` = d$status[m], `Parcela conhecida (tCO2e)` = d$emissao_conhecida[m],
      `Fatores: TKU conhecido coberto (%)` = d$cobertura_tku_pct[m],
      `Ocorrências sem TKU` = d$linhas_tku_pendente[m], `Ocorrências sem emissão` = d$linhas_emissao_pendente[m],
      Observação = e$observacao, check.names = FALSE
    )
    if (any(is.finite(e$links))) df_cob$`Links na fonte` <- e$links
    if (any(is.finite(e$links_desconsiderados))) df_cob$`Links desconsiderados` <- e$links_desconsiderados
    if (any(is.finite(e$total_divergente))) df_cob$`Links com T_TOTAL divergente` <- e$total_divergente
    dt_pnl(df_cob)
  })
  auditoria <- shiny::reactive({
    d <- resultados()$auditoria
    if (!nrow(d)) return(d)
    # Desconsiderados permanecem acessíveis mesmo quando um modo está filtrado.
    d <- d[(grupo() == "Todos" | d$grupo == grupo()) & (modo() == "Todos" | d$modo == modo() | !d$incluido), , drop = FALSE]
    col_aud <- function(nm, alt = NULL, padrao = NA_real_) {
      if (nm %in% names(d)) return(d[[nm]])
      if (!is.null(alt) && alt %in% names(d)) return(d[[alt]])
      rep(padrao, nrow(d))
    }
    data.frame(
      Cenário = col_aud("cenario", padrao = ""),
      GTYPE = col_aud("gtype", padrao = ""),
      Modo = col_aud("modo", padrao = ""),
      Grupo = col_aud("grupo", padrao = ""),
      Incluído = col_aud("incluido", padrao = TRUE),
      Links = col_aud("n_links"),
      `TKU conhecido` = col_aud("tku_conhecido", alt = "tku"),
      `Emissão conhecida (tCO2e)` = col_aud("emissao_conhecida", alt = "emissao_tco2e"),
      `TKU com fator válido` = col_aud("tku_coberto", alt = "tku"),
      `Ocorrências sem TKU` = col_aud("linhas_tku_pendente"),
      `Ocorrências sem emissão` = col_aud("linhas_emissao_pendente"),
      `Carga inválida` = col_aud("carga_invalida"),
      `Comprimento inválido` = col_aud("comprimento_invalido"),
      `Fator inválido` = col_aud("fator_invalido"),
      `Fator ausente` = col_aud("fator_ausente"),
      `Fator anômalo` = col_aud("fator_anomalo"),
      check.names = FALSE
    )
  })
  output$emissoes_auditoria <- DT::renderDT(dt_pnl(auditoria()))
  output$emissoes_csv <- shiny::downloadHandler(filename = function() "emissoes_comparativo.csv", content = function(arquivo) {
    d <- tabela()
    if (nrow(d)) {
      d$`Grupo do recorte` <- grupo(); d$`Modo do recorte` <- modo()
      d$`Cenário de referência` <- cadastro()$nome[match(ref(), cadastro()$cenario_id)]
      d$Critério <- emissoes_criterio
    }
    write.csv2(d, arquivo, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  })
  output$emissoes_auditoria_csv <- shiny::downloadHandler(filename = function() "emissoes_auditoria.csv",
    content = function(arquivo) write.csv2(auditoria(), arquivo, row.names = FALSE, fileEncoding = "UTF-8", na = ""))
  invisible(list(ids = ids, resultados = resultados, totais = totais, modais = modais,
    roscas_ids = roscas_ids, tabela = tabela, auditoria = auditoria, atualizar_roscas = atualizar_roscas))
}

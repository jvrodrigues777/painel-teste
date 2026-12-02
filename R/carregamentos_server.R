# Mantem os seletores em um estado valido durante as atualizacoes do navegador.
carregamentos_par_estavel <- function(ids, esquerda = "", direita = "", referencia = "", anterior = character()) {
  ids <- unique(as.character(ids)); ids <- ids[!is.na(ids) & nzchar(ids)]
  if (!length(ids)) return(character())
  escolher <- function(candidatos, permitidos) {
    candidatos <- as.character(candidatos)
    candidatos <- candidatos[!is.na(candidatos) & candidatos %in% permitidos]
    if (length(candidatos)) candidatos[1] else permitidos[1]
  }
  a <- escolher(c(esquerda, anterior[1], referencia, ids), ids)
  livres <- setdiff(ids, a)
  if (!length(livres)) return(a)
  b <- escolher(c(direita, anterior[2], livres), livres)
  c(a, b)
}

# Registra a ultima mensagem enviada. Um eco do mesmo estado nao gera nova mensagem.
carregamentos_select_mudou <- function(memoria, id, escolhas, selecionado) {
  estado <- list(escolhas = escolhas, selecionado = as.character(selecionado))
  if (exists(id, memoria, inherits = FALSE) && identical(memoria[[id]], estado)) return(FALSE)
  memoria[[id]] <- estado
  TRUE
}

# Cache limitado e exclusivo desta sessao; nao altera os PNGs preparados.
carregamentos_memoria_imagem <- function(limite = 4L) {
  valores <- list(); ordem <- character()
  function(chave, criar) {
    if (chave %in% ordem) {
      ordem <<- c(setdiff(ordem, chave), chave)
      return(valores[[chave]])
    }
    valor <- criar()
    valores[[chave]] <<- valor
    ordem <<- c(ordem, chave)
    while (length(ordem) > limite) {
      valores[[ordem[1]]] <<- NULL
      ordem <<- ordem[-1]
    }
    valor
  }
}

registrar_carregamentos <- function(input, output, session, selecionados, referencia,
  cadastro, revisao, fundo_mapa, pasta) {
  val <- function(id, padrao = "Todos") {
    a <- input[[id]]
    if (is.null(a) || !length(a)) return(padrao)
    x <- as.character(a[1])
    # selectInput/selectizeInput pode ficar temporariamente "" enquanto
    # suas escolhas são atualizadas. Para filtros categóricos isso deve
    # significar o valor padrão ("Todos"), e não um filtro vazio.
    if ((!length(x) || is.na(x) || !nzchar(trimws(x))) && nzchar(padrao)) return(padrao)
    x
  }
  memoria_select <- new.env(parent = emptyenv())
  ultimo_par <- character()
  atualizar_select <- function(id, escolhas, selecionado, selectize = FALSE) {
    if (!carregamentos_select_mudou(memoria_select, id, escolhas, selecionado)) return(invisible(FALSE))
    atual <- shiny::isolate(input[[id]])
    # So congela quando o navegador precisa confirmar um valor diferente.
    # Atualizar apenas opcoes/rotulos com o mesmo valor nao deve suspender outputs.
    if (!identical(as.character(atual), as.character(selecionado)))
      shiny::freezeReactiveValue(input, id)
    if (selectize) shiny::updateSelectizeInput(session, id, choices = escolhas,
      selected = selecionado, server = TRUE) else
      shiny::updateSelectInput(session, id, choices = escolhas, selected = selecionado)
    invisible(TRUE)
  }
  nome_c <- function(id) {
    n <- as.character(cadastro()$nome[match(id, cadastro()$cenario_id)])
    ruim <- is.na(n) | !nzchar(n)
    n[ruim] <- id[ruim]
    n
  }
  resultado <- reactive({
    req(identical(input$pagina, "carregamentos"))
    revisao()
    manifestos_carregamentos(pasta, selecionados())
  })
  manifestos <- reactive(resultado()$dados)
  produtos <- reactive({
    req(identical(input$pagina, "carregamentos")); revisao()
    p <- produtos_rede_ferro(pasta)
    if (any(vapply(manifestos(), function(m) "P_CAMV" %in% m$campos$campo, logical(1))) &&
        !"CAMV" %in% p$produto_id) {
      novo <- p[1, , drop = FALSE]
      novo[1, ] <- NA
      novo$produto_id <- "CAMV"; novo$produto <- "Caminhões vazios"; novo$perfil <- "CAMV"
      p <- rbind(p, novo)
    }
    p
  })
  campo <- reactive({
    g <- val("carregamento_grupo"); p <- val("carregamento_produto")
    cad <- produtos()
    if (p != "Todos" && p %in% cad$produto_id &&
        (g == "Todos" || cad$perfil[match(p, cad$produto_id)] == g)) return(paste0("P_", p))
    if (g == "Todos") "TOTAL" else paste0("G_", g)
  })
  contexto <- reactive({
    f <- campo()
    rotulo <- if (startsWith(f, "P_")) produtos()$produto[match(substring(f, 3), produtos()$produto_id)] else
      if (startsWith(f, "G_")) paste("Total", substring(f, 3)) else "Carregamento total"
    paste(rotulo, val("carregamento_modo"), val("carregamento_sentido"), sep = " · ")
  })
  mapas_ids <- reactive({
    ids <- selecionados()
    if (!length(ids)) { ultimo_par <<- character(); return(character()) }
    par <- carregamentos_par_estavel(ids,
      val("carregamento_mapa_a", ""), val("carregamento_mapa_b", ""),
      referencia(), ultimo_par)
    ultimo_par <<- par
    par
  })
  atualizar_mapas <- function() {
    ids <- selecionados(); atuais <- isolate(mapas_ids())
    anteriores <- character()
    for (i in 1:2) {
      livres <- setdiff(ids, anteriores)
      a <- if (i <= length(atuais)) atuais[i] else ""
      escolhas <- if (length(livres)) setNames(livres, nome_c(livres)) else c("Sem outra versão selecionada" = "")
      atualizar_select(c("carregamento_mapa_a", "carregamento_mapa_b")[i], escolhas, a)
      anteriores <- c(anteriores, a)
    }
  }
  observeEvent(list(selecionados(), cadastro(), input$referencia), atualizar_mapas(), ignoreInit = FALSE)
  observeEvent(input$carregamento_mapa_a, atualizar_mapas())
  quantidade_mapas <- reactiveVal(0L)
  observeEvent(mapas_ids(), quantidade_mapas(length(mapas_ids())), ignoreInit = FALSE)
  observeEvent(list(produtos(), input$carregamento_grupo), {
    p <- produtos(); g <- val("carregamento_grupo")
    if (g != "Todos") p <- p[p$perfil == g, , drop = FALSE]
    p <- p[order(p$produto), , drop = FALSE]
    atual <- isolate(val("carregamento_produto"))
    if (!atual %in% c("Todos", p$produto_id)) atual <- "Todos"
    atualizar_select("carregamento_produto",
      c("Todos" = "Todos", setNames(p$produto_id, p$produto)), atual)
  }, ignoreInit = FALSE)
  observeEvent(manifestos(), {
    tipos <- sort(unique(unlist(lapply(manifestos(), function(m) m$tipos), use.names = FALSE)))
    atual <- isolate(val("carregamento_tipo"))
    if (!atual %in% c("Todos", tipos)) atual <- "Todos"
    atualizar_select("carregamento_tipo", c("Todos", tipos), atual, selectize = TRUE)
  })
  observeEvent(input$carregamento_limpar, {
    for (id in c("carregamento_modo", "carregamento_grupo", "carregamento_produto", "carregamento_sentido"))
      updateSelectInput(session, id, selected = "Todos")
    updateSelectizeInput(session, "carregamento_tipo", selected = "Todos")
    updateTextInput(session, "carregamento_nome", value = "")
    updateSelectInput(session, "carregamento_visao", selected = "volume")
    updateSelectInput(session, "carregamento_cobertura", selected = "95")
    updateCheckboxInput(session, "carregamento_empreendimentos", value = FALSE)
    session$sendCustomMessage("pnlCarregamentosBrasil", list())
  })
  observeEvent(input$carregamento_modo, {
    if (val("carregamento_modo") != "Todos" && val("carregamento_formato", "salvo") == "salvo")
      updateSelectInput(session, "carregamento_formato", selected = "interativo")
  }, ignoreInit = TRUE)
  observeEvent(input$carregamento_formato, {
    if (identical(input$carregamento_formato, "salvo")) {
      updateTextInput(session, "carregamento_nome", value = "")
      updateSelectizeInput(session, "carregamento_tipo", selected = "Todos")
      updateSelectInput(session, "carregamento_sentido", selected = "Todos")
      updateSelectInput(session, "carregamento_visao", selected = "volume")
      updateCheckboxInput(session, "carregamento_empreendimentos", value = FALSE)
    }
  })
  observeEvent(list(input$carregamento_formato, revisao()), {
    salvo <- val("carregamento_formato", "salvo") == "salvo"
    cat <- if (salvo) ler_catalogo_mapas_carregamento(pasta) else NULL
    coberturas <- if (salvo && !is.null(cat) && nrow(cat$arquivos))
      sort(unique(cat$arquivos$cobertura)) else c(95L, 100L)
    escolhas <- c("95% das passagens" = "95", "Fluxos acima de 0,1 t (detalhado)" = "100")
    escolhas <- escolhas[escolhas %in% as.character(coberturas)]
    if (!length(escolhas)) escolhas <- c("95% das passagens" = "95", "Fluxos acima de 0,1 t (detalhado)" = "100")
    atual <- isolate(val("carregamento_cobertura", "95"))
    if (!atual %in% escolhas) atual <- unname(escolhas[1])
    atualizar_select("carregamento_cobertura", escolhas, atual)
  })
  filtros_brutos <- reactive(list(campo = campo(), modo = val("carregamento_modo"),
    nome = val("carregamento_nome", ""), tipo = val("carregamento_tipo"), sentido = val("carregamento_sentido")))
  filtros <- shiny::debounce(filtros_brutos, 300)
  empreendimentos <- reactive({
    revisao()
    arquivo <- file.path(pasta, "01_cadastros", "empreendimentos.csv")
    if (!file.exists(arquivo)) return(data.frame())
    e <- ler_csv(arquivo, ";")
    checar_colunas(e, c("cenario_id", "nome", "no", "fromno", "tono"), "Cadastro de empreendimentos")
    e <- e[is.na(e$cenario_id) | !nzchar(e$cenario_id) | e$cenario_id %in% selecionados(), , drop = FALSE]
    completos <- !is.na(e$no) & nzchar(e$no) & !is.na(e$fromno) & nzchar(e$fromno) & !is.na(e$tono) & nzchar(e$tono)
    e$chave_direcional <- ifelse(completos, paste(e$no, e$fromno, e$tono, sep = "|"), "")
    e
  })
  partes <- reactive({
    ms <- manifestos(); ids <- mapas_ids()
    if (!length(ms) || !length(ids)) return(list())
    f <- filtros()
    dados <- lapply(ms[intersect(unique(c(ids, referencia())), names(ms))],
      function(m) do.call(recorte_carregamento, c(list(m = m), f)))
    ref <- dados[[referencia()]]
    out <- list()
    for (id in intersect(ids, names(dados))) {
      a <- dados[[id]]
      r <- if (is.null(ref)) a[FALSE, , drop = FALSE] else ref
      d <- comparar_carregamento(a, r, id, referencia(), campo() %in% ms[[id]]$campos$campo,
        referencia() %in% names(ms) && campo() %in% ms[[referencia()]]$campos$campo)
      if (nrow(d)) {
        e <- empreendimentos()
        if (nrow(e)) e <- e[!is.na(e$cenario_id) & e$cenario_id == id & nzchar(e$chave_direcional), , drop = FALSE]
        nomes <- if (nrow(e)) vapply(split(e$nome, e$chave_direcional), function(x) paste(unique(texto(x, "")), collapse = "; "), character(1)) else character()
        d$empreendimento <- texto(unname(nomes[match(d$chave, names(nomes))]), "")
        if (!isTRUE(input$carregamento_empreendimentos)) d$empreendimento <- ""
      }
      out[[id]] <- d
    }
    out
  })
  diferencas <- reactive(identical(val("carregamento_visao", "volume"), "diferenca"))
  chaves_mapa <- reactive({
    if (val("carregamento_cobertura", "95") == "100") {
      ids <- character()
      for (d in partes()) if (nrow(d)) {
        v <- if (diferencas()) abs(d$diferenca) else d$valor
        ok <- d$no_recorte & d$com_geometria &
          (diferencas() | d$presente) & is.finite(v) & v > 0.1
        ids <- union(ids, d$chave[ok])
      }
    } else ids <- selecionar_95_carregamento(partes(), .95, diferencas())
    if (isTRUE(input$carregamento_empreendimentos)) for (d in partes())
      if (nrow(d)) ids <- union(ids, d$chave[nzchar(d$empreendimento) & d$no_recorte & d$com_geometria])
    ids
  })
  escala <- reactive(maximo_carregamento(partes(), chaves_mapa(), diferencas()))
  fundo <- reactive({ revisao(); fundo_carregamentos(fundo_mapa(), pasta) })
  resumo <- reactive({
    f <- filtros()
    do.call(resumir_carregamentos, c(list(manifestos = manifestos(), ids = selecionados()), f))
  })
  mapas_salvos <- reactive({
    req(identical(input$pagina, "carregamentos"))
    revisao()
    cat <- ler_catalogo_mapas_carregamento(pasta)
    out <- lapply(mapas_ids(), function(id) {
      if (nzchar(trimws(val("carregamento_nome", ""))) || val("carregamento_tipo") != "Todos" ||
          val("carregamento_sentido") != "Todos" || diferencas() || isTRUE(input$carregamento_empreendimentos))
        return(list(disponivel = FALSE, mensagem = "Limpe os filtros detalhados para abrir um mapa preparado, ou escolha outro formato."))
      consultar_mapa_carregamento(cat, manifestos(), id, campo(), "Todos",
        val("carregamento_cobertura", "95"), nome_c(id),
        texto(cadastro()$ano_matriz[match(id, cadastro()$cenario_id)], "Ano a confirmar"))
    })
    setNames(out, mapas_ids())
  })
  output$carregamento_status <- renderUI({
    if (!length(selecionados())) return(div(class = "insight", "Selecione versões na página inicial."))
    r <- resultado()
    problemas <- c(r$problemas, r$avisos)
    faltantes <- names(r$dados)[!vapply(r$dados, function(m) campo() %in% m$campos$campo, logical(1))]
    div(class = "insight", strong(contexto()),
      if (length(problemas)) lapply(names(problemas), function(id) p(nome_c(id), " · ", problemas[id])),
      if (length(faltantes)) p("Campo indisponível em: ", paste(nome_c(faltantes), collapse = ", ")),
      if (length(r$dados)) p(length(r$dados), " redes preparadas · valores em toneladas · cores por GTYPE do script enviado."),
      if (val("carregamento_formato", "salvo") == "salvo") p("Mapas preparados: um PNG por carga e cenário, com os modos juntos e diferenciados por cor. Detalhes individuais são gerados apenas no download."))
  })
  # Os containers permanecem montados ao trocar a carga ou os cenarios.
  # So titulos e imagens internos mudam, evitando desmontar/recriar os outputs.
  output$carregamento_mapas <- renderUI({
    quantidade <- quantidade_mapas()
    div(class = paste("port-map-grid", if (quantidade == 2L) "two" else "one"),
      lapply(seq_len(quantidade), function(i) {
        div(class = "port-map-card", h4(textOutput(paste0("carregamento_titulo_", i), inline = TRUE)),
          p(class = "sub", textOutput(paste0("carregamento_contexto_", i), inline = TRUE)),
          if (!plotly_disponivel || val("carregamento_formato", "salvo") != "interativo")
            uiOutput(paste0("carregamento_imagem_", i), class = "carregamento-imagem") else
            saida_mapa_portos(paste0("carregamento_mapa_", i), "720px"),
          div(class = "pnl-map-actions",
            tags$button(type = "button", class = "btn btn-default pnl-map-expand",
              onclick = "window.pnlToggleMapaAmplo(this)", icon("expand"), "Ampliar mapa"),
            downloadButton(paste0("carregamento_png_", i), "Baixar PNG detalhado")))
      }))
  })
  for (i in 1:2) local({
    ii <- i
    output[[paste0("carregamento_titulo_", ii)]] <- renderText({
      ids <- mapas_ids(); req(length(ids) >= ii); nome_c(ids[ii])
    })
    output[[paste0("carregamento_contexto_", ii)]] <- renderText({
      ids <- mapas_ids(); req(length(ids) >= ii)
      ano <- texto(cadastro()$ano_matriz[match(ids[ii], cadastro()$cenario_id)], "Ano a confirmar")
      paste(contexto(), ano, sep = " · ")
    })
    memoria_imagem <- carregamentos_memoria_imagem(4L)
    desenho <- reactive({
      ids <- mapas_ids(); req(length(ids) >= ii)
      id <- ids[ii]; d <- partes()[[id]]
      if (is.null(d)) d <- data.frame()
      mensagem <- if (!id %in% names(manifestos())) "Rede ainda não preparada" else
        if (!campo() %in% manifestos()[[id]]$campos$campo) "Campo indisponível nesta versão" else NULL
      list(d = d, id = id, mensagem = mensagem)
    })
    output[[paste0("carregamento_mapa_", ii)]] <- if (plotly_disponivel) plotly::renderPlotly({
      req(val("carregamento_formato", "imagem") == "interativo")
      z <- desenho()
      mapa_carregamento(z$d, manifestos(), chaves_mapa(), escala(), fundo(),
        nome_c(z$id), nome_c(referencia()), contexto(), diferencas(), z$mensagem)
    }) else NULL
    gerar_imagem <- function(z) {
      arquivo <- tempfile(fileext = ".png")
      on.exit(unlink(arquivo), add = TRUE)
      gravar_png_carregamento(arquivo, z$d, manifestos(), chaves_mapa(), escala(), fundo(),
        paste(nome_c(z$id), contexto(), sep = " · "), diferencas(), z$mensagem)
      base64enc::dataURI(file = arquivo, mime = "image/png")
    }
    imagem_contexto <- reactive({
      req(identical(input$pagina, "carregamentos"))
      ids <- mapas_ids(); req(length(ids) >= ii)
      id <- ids[ii]
      ms <- manifestos()
      fontes <- lapply(ms[intersect(unique(c(ids, referencia())), names(ms))],
        function(m) list(assinatura = m$assinatura, geracao = m$geracao))
      chave <- digest::digest(list(id = id, ids = ids, referencia = referencia(),
        filtros = filtros(), fontes = fontes, cobertura = val("carregamento_cobertura", "95"),
        diferencas = diferencas(), formato = val("carregamento_formato", "salvo"),
        empreendimentos = isTRUE(input$carregamento_empreendimentos), revisao = revisao(),
        nomes_anos = cadastro()[cadastro()$cenario_id %in% ids, c("cenario_id", "nome", "ano_matriz"), drop = FALSE]))
      memoria_imagem(chave, function() {
        if (val("carregamento_formato", "salvo") == "salvo") {
          a <- mapas_salvos()[[id]]
          if (!isTRUE(a$disponivel)) message("[Carregamentos · ", id,
            "] PNG salvo indisponivel: ", a$mensagem,
            " Imagem do recorte sera gerada uma vez para esta selecao.")
        }
        gerar_imagem(desenho())
      })
    })
    output[[paste0("carregamento_imagem_", ii)]] <- renderUI({
      req(!plotly_disponivel || val("carregamento_formato", "salvo") != "interativo")
      tryCatch({
        if (val("carregamento_formato", "salvo") == "salvo") {
          id <- mapas_ids()[ii]; req(length(id), !is.na(id))
          a <- mapas_salvos()[[id]]
          if (!isTRUE(a$disponivel)) {
            return(div(class = "carregamento-salvo",
              tags$img(src = imagem_contexto(), class = "carregamento-png", alt = paste(nome_c(id), contexto()))))
          }
          url <- url_mapa_carregamento(pasta, a$registro)
          return(div(class = "carregamento-salvo", tags$img(src = url, class = "carregamento-png",
            alt = paste(nome_c(id), contexto())),
            tags$a(href = url, target = "_blank", rel = "noopener", class = "btn btn-default",
              icon("expand"), " Abrir imagem ampliada")))
        }
        id <- mapas_ids()[ii]; req(length(id), !is.na(id))
        tags$img(src = imagem_contexto(), class = "carregamento-png",
          alt = paste(nome_c(id), contexto()))
      }, error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          id <- isolate(mapas_ids())[ii]
          erro <- registrar_erro_carregamento(e, pasta, id, campo(), "imagem")
          div(class = "carregamento-erro", strong("Não foi possível desenhar este mapa."),
            p(substr(erro$mensagem, 1, 2000)),
            if (!is.null(erro$arquivo)) p("Detalhes em 03_comparacoes/diagnostico_mapas_carregamento.log.") else
              p("Confira a mensagem completa no Console do RStudio."))
        })
    })
    output[[paste0("carregamento_png_", ii)]] <- downloadHandler(
      filename = function() paste0("carregamento_", desenho()$id, "_", campo(), "_",
        gsub("[^a-zA-Z0-9]", "_", val("carregamento_exportar_modo")), "_", Sys.Date(), ".png"),
      content = function(file) {
        z <- desenho()
        validate(need(nrow(z$d), "Sem rede disponível para exportar."))
        modo_exportar <- val("carregamento_exportar_modo")
        # O arquivo detalhado respeita o modo de exportação, mas não depende
        # de um PNG individual pré-gerado para essa combinação.
        d <- z$d
        if (modo_exportar != "Todos") d$no_recorte <- d$no_recorte & d$modo == modo_exportar
        ds <- list(d)
        if (val("carregamento_cobertura", "95") == "100") {
          v <- if (diferencas()) abs(d$diferenca) else d$valor
          ok <- d$no_recorte & d$com_geometria & (diferencas() | d$presente) &
            is.finite(v) & v > 0.1
          chaves <- unique(d$chave[ok])
        } else chaves <- selecionar_95_carregamento(ds, .95, diferencas())
        maximo <- maximo_carregamento(ds, chaves, diferencas())
        gravar_png_carregamento(file, d, manifestos(), chaves, maximo, fundo(),
          paste(nome_c(z$id), contexto(), "Modo: ", modo_exportar, sep = " · "),
          diferencas(), z$mensagem, largura = 12, altura = 8, dpi = 300)
      })
  })
  output$carregamento_legenda <- renderUI({
    if (val("carregamento_formato", "salvo") == "salvo") {
      a <- Filter(function(x) isTRUE(x$disponivel), mapas_salvos())
      if (!length(a)) return(legenda_carregamento(escala(), diferencas()))
      catalogo_atual <- ler_catalogo_mapas_carregamento(pasta)
      if (identical(catalogo_atual$estilo, "102"))
        return(div(class = "map-legend",
          "Padrão 102: cores por modo e volume em milhões de toneladas. Cada imagem traz sua própria escala na legenda."))
      maximos <- unique(vapply(a, function(x) x$registro$escala_max[1], numeric(1)))
      validate(need(length(maximos) == 1L, "Atualize o lote: as escalas dos mapas selecionados diferem."))
      return(legenda_carregamento(maximos[1]))
    }
    legenda_carregamento(escala(), diferencas())
  })
  output$carregamento_cobertura_info <- renderUI({
    if (val("carregamento_formato", "salvo") == "salvo") return(div(class = "insight",
      lapply(names(mapas_salvos()), function(id) {
        a <- mapas_salvos()[[id]]; if (!isTRUE(a$disponivel)) return(NULL)
        d <- a$registro
        p(strong(nome_c(id)), " · ", d$links_exibidos, " linhas selecionadas com valor",
          if (is.finite(d$cobertura_pct)) paste0(" · ", num(d$cobertura_pct, 1), "% das passagens disponíveis com geometria"),
          " · ", d$sem_valor, " registros sem valor · ", d$sem_geometria, " sem geometria de linha")
      })))
    ps <- partes(); if (!length(ps)) return(NULL)
    div(class = "insight", lapply(names(ps), function(id) {
      d <- ps[[id]]; if (!nrow(d)) return(p(nome_c(id), " · sem links no recorte"))
      v <- if (diferencas()) abs(d$diferenca) else d$valor
      elegivel <- d$no_recorte & (diferencas() | d$presente)
      ok <- elegivel & d$com_geometria & is.finite(v)
      exibido <- ok & d$chave %in% chaves_mapa()
      total <- sum(v[ok]); cobertura <- if (total > 0) 100*sum(v[exibido])/total else NA_real_
      p(strong(nome_c(id)), " · ", sum(exibido), " linhas selecionadas com valor",
        if (is.finite(cobertura)) paste0(" · ", num(cobertura, 1), "% ",
          if (diferencas()) "da diferença absoluta disponível com geometria" else "das passagens disponíveis com geometria"),
        paste0(" · ", sum(elegivel & !is.finite(v)), " registros sem valor",
          " · ", sum(elegivel & !d$com_geometria), " sem geometria de linha"))
    }))
  })
  output$carregamento_metricas <- renderUI({
    z <- resumo()
    ref_padrao <- if (exists("cenario_referencia_padrao", inherits = TRUE)) cenario_referencia_padrao else "base_13a"
    div(class = "metric-grid", lapply(selecionados(), function(id) {
      a <- if (nrow(z)) z[z$cenario_id == id, , drop = FALSE] else z
      valido <- nrow(a) > 0 && any(is.finite(a$maximo))
      div(class = paste("metric", if (id == ref_padrao) "blue" else "primary"),
        div(class = "label-text", nome_c(id)),
        div(class = "value", if (valido) paste(num(max(a$maximo, na.rm = TRUE)/1e6, 3), "mi t") else "Sem dado"),
        div(class = "detail", if (valido) paste("Máximo disponível ·", sum(a$com_fluxo), "links com fluxo ·", sum(a$ausentes), "sem valor") else "Confira a preparação e o campo"))
    }))
  })
  altura <- reactive(if (nrow(resumo())) max(400L, 150L + 22L*sum(resumo()$links > 0)) else 400L)
  output$carregamento_plot_ui <- renderUI(saida_grafico_portos("carregamento_plot", paste0(altura(), "px")))
  grafico <- function() {
    z <- resumo(); validate(need(nrow(z), "Sem carregamentos preparados neste recorte."))
    z <- z[z$links > 0 & is.finite(z$maximo), , drop = FALSE]
    validate(need(nrow(z), "Sem valores disponíveis."))
    z$cenario <- factor(nome_c(z$cenario_id), levels = rev(nome_c(selecionados())))
    z$tooltip <- paste(z$cenario, z$modo, paste(num(z$maximo, 2), "t"),
      paste(z$com_fluxo, "links com fluxo ·", z$ausentes, "sem valor"), sep = " · ")
    ggplot2::ggplot(z, ggplot2::aes(x = modo, y = maximo/1e6, fill = cenario, text = tooltip)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(.8), width = .7) +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(values = setNames(cadastro()$cor, cadastro()$nome),
        breaks = nome_c(selecionados()), drop = FALSE) +
      ggplot2::labs(x = NULL, y = "Carregamento máximo disponível (milhões de t)", fill = NULL) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "bottom", panel.grid.major.y = ggplot2::element_blank())
  }
  output$carregamento_plot <- if (plotly_disponivel) plotly::renderPlotly({
    w <- plotly::ggplotly(grafico(), tooltip = "text", height = altura())
    plotly::config(w, displaylogo = FALSE)
  }) else renderPlot(grafico())
  tabela <- reactive({
    ds <- partes(); ds <- ds[vapply(ds, nrow, integer(1)) > 0]
    if (!length(ds)) return(data.frame())
    d <- do.call(rbind, ds)
    data.frame(Cenário = nome_c(d$cenario_id), "Nome da linha" = d$nome, Modo = d$modo,
      GTYPE = d$gtype, LINK_TYPE = d$tipo, NO = d$no, FROMNODENO = d$from, TONODENO = d$to,
      TYPENO = d$typeno, "Comprimento geométrico (km)" = d$km_geometria,
      "Carregamento (t)" = d$valor, "Referência (t)" = d$valor_referencia,
      "Diferença (t)" = d$diferenca, "Variação (%)" = d$variacao_pct,
      "Presente nesta rede" = d$presente, "Presente na referência" = d$presente_referencia,
      "No recorte nesta versão" = d$no_recorte, "Com geometria de linha" = d$com_geometria,
      Leitura = d$leitura, Campo = campo(), "Nome da referência" = nome_c(d$referencia_id),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  output$carregamento_tabela <- DT::renderDT(dt_pnl(if (nrow(tabela())) tabela() else data.frame(Informação = "Sem links neste recorte")), server = TRUE)
  output$carregamento_csv <- downloadHandler(
    filename = function() paste0("rede_carregamentos_", campo(), "_", Sys.Date(), ".csv"),
    content = function(file) write.csv2(tabela(), file, row.names = FALSE, fileEncoding = "UTF-8", na = ""))
  output$carregamento_empreendimentos_status <- renderUI({
    e <- empreendimentos()
    if (!nrow(e)) return(p("O cadastro está sem empreendimentos aplicáveis às versões selecionadas."))
    associados <- sum(nzchar(e$chave_direcional) & !is.na(e$cenario_id) & nzchar(e$cenario_id))
    p(nrow(e), "registros ·", associados, "com cenário e chave direcional preenchidos. Um vínculo só é desenhado se o link existir no recorte da rede.")
  })
  output$carregamento_empreendimentos_tabela <- DT::renderDT(dt_pnl(
    if (nrow(empreendimentos())) empreendimentos() else data.frame(Informação = "Cadastre em 01_cadastros/empreendimentos.csv")))
  message("[Carregamentos] Servidor estabilidade-v1: seletores estaveis e cache de imagens por sessao.")
  invisible(list(resultado = resultado, manifestos = manifestos, campo = campo, mapas_ids = mapas_ids,
    partes = partes, resumo = resumo, chaves_mapa = chaves_mapa, escala = escala, tabela = tabela,
    mapas_salvos = mapas_salvos))
}

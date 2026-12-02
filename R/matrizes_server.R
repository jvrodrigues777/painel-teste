matriz_com_numero <- function(x, casas = 2L) {
  ifelse(is.finite(x), formatC(x, digits = casas, format = "f", big.mark = ".", decimal.mark = ","), "Sem dado")
}

matriz_rotulos_zonas <- function(z) {
  if (!nrow(z)) return(character())
  paste0(z$zona_nome, " · ", z$uf, " [", z$zona_id, "]")
}

matriz_mapa <- function(d, id, cor, maximo, fundo, mensagem) {
  w <- mapa_portuario(d, id, cor, maximo, fundo, "matrizes", mensagem)
  # Inclui Fernando de Noronha no enquadramento inicial e mantém o zoom
  # independente das abas Portos e Ferrovias.
  w <- plotly::layout(w, xaxis = list(range = c(-75, -30)))
  w$jsHooks$render <- NULL
  htmlwidgets::onRender(w, "function(el,x){if(window.pnlVincularMapaMatrizes) window.pnlVincularMapaMatrizes(el);}")
}

matriz_anexar_resumo <- function(r, id, nome, zonas = NULL, produtos = NULL) {
  r$cenario_id <- rep(id, nrow(r)); r$cenario <- rep(nome, nrow(r))
  if (!is.null(zonas)) {
    j <- match(r$zona_id, zonas$zona_id)
    for (campo in setdiff(names(zonas), "zona_id")) r[[campo]] <- zonas[[campo]][j]
  }
  if (!is.null(produtos)) {
    j <- match(r$produto_id, produtos$produto_id)
    r$produto <- produtos$produto[j]; r$grupo_carga <- produtos$grupo_carga[j]
  }
  r
}

matriz_tabela_resumo <- function(r, por_zona = TRUE) {
  if (!nrow(r)) return(data.frame(Informação = "Sem registros neste recorte"))
  d <- data.frame(Cenário = r$cenario, check.names = FALSE)
  if (por_zona) {
    d$Zona <- r$zona_nome; d$ID <- r$zona_id; d$UF <- r$uf; d$Tipo <- r$tipo_zona
    d$`Com localização geográfica` <- ifelse(is.finite(r$latitude) & is.finite(r$longitude), "Sim", "Não")
    if ("municipios" %in% names(r)) d$`Municípios no recorte` <- r$municipios
    if ("zonas_agregadas" %in% names(r)) d$`Zonas da matriz no recorte` <- r$zonas_agregadas
  } else { d$Produto <- r$produto; d$`Grupo de carga` <- r$grupo_carga }
  d$`2023 disponível (t)` <- round(r$ton_2023, 2)
  d$`2050 disponível (t)` <- round(r$ton_2050, 2)
  d$`2023 dos registros comparáveis (t)` <- round(r$comum_2023, 2)
  d$`2050 dos registros comparáveis (t)` <- round(r$comum_2050, 2)
  d$`Diferença comparável (t)` <- round(r$diferenca_t, 2)
  d$`Variação comparável (%)` <- round(r$variacao_pct, 2)
  d$Registros <- r$registros; d$`Registros comparáveis` <- r$comparaveis
  d$`Sem 2023` <- r$ausentes_2023; d$`Sem 2050` <- r$ausentes_2050
  d
}

matriz_texto_hover <- function(d, lado, contexto = NULL) {
  esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  v <- function(x) paste0(matriz_com_numero(x), " t")
  vapply(seq_len(nrow(d)), function(i) {
    variacao <- if (!is.finite(d$comum_2023[i])) "Variação: sem dados comparáveis" else
      if (d$comum_2023[i] == 0 && d$comum_2050[i] > 0) "Variação: novo fluxo" else
      paste0("Variação 2023 → 2050: ", matriz_com_numero(d$variacao_pct[i]), "%")
    paste0("<b>", esc(d$zona_nome[i]), " · ", esc(d$uf[i]), "</b><br>",
      if (lado == "origem") "Origem / produção" else "Destino / atração", "<br>",
      "2023: ", v(d$ton_2023[i]), "<br>",
      "2050: ", v(d$ton_2050[i]), "<br><b>", variacao, "</b>")
  }, character(1))
}

matriz_grafico_produtos <- function(r, cad, top = "12", altura = 580L) {
  if (!nrow(r)) return(plotly::plot_ly())
  dados <- do.call(rbind, lapply(c(2023L, 2050L), function(ano) {
    d <- r; d$ano <- ano; d$valor <- d[[paste0("ton_", ano)]]
    d$ausentes <- d[[paste0("ausentes_", ano)]]; d
  }))
  ord <- aggregate(ifelse(is.finite(dados$valor), dados$valor, 0), list(produto = dados$produto), sum)
  ord <- ord$produto[order(ord$x, decreasing = TRUE)]
  if (top != "todos") ord <- head(ord, as.integer(top))
  w <- plotly::plot_ly(height = altura)
  esc <- function(x) as.character(htmltools::htmlEscape(x))
  for (id in cad$cenario_id[cad$cenario_id %in% unique(dados$cenario_id)]) {
    for (ano in c(2023L, 2050L)) {
      d <- dados[dados$cenario_id == id & dados$ano == ano & dados$produto %in% ord, , drop = FALSE]
      d <- d[order(match(d$produto, ord)), , drop = FALSE]
      if (!nrow(d) || all(is.na(d$cenario_id))) next
      cor <- cad$cor[match(id, cad$cenario_id)]
      tooltip <- paste0("<b>", esc(d$produto), "</b><br>", esc(d$grupo_carga), "<br>",
        if (length(unique(dados$cenario_id)) == 1L) paste0(ano, "<br>") else paste0(esc(cad$nome[match(id, cad$cenario_id)]), " · ", ano, "<br>"),
        matriz_com_numero(d$valor), " t", ifelse(d$ausentes > 0, paste0(" · parcial: ", d$ausentes, " registros ausentes"), ""))
      w <- plotly::add_trace(w, x = d$valor / 1e6, y = d$produto, type = "bar", orientation = "h",
        name = if (length(unique(dados$cenario_id)) == 1L) as.character(ano) else paste(cad$nome[match(id, cad$cenario_id)], ano, sep = " · "), text = tooltip, hoverinfo = "text",
        marker = list(color = cor, line = list(color = cor, width = 1)), opacity = if (ano == 2023L) .45 else .95,
        inherit = FALSE)
    }
  }
  w <- plotly::layout(w, barmode = "group",
    xaxis = list(title = "Milhões de toneladas disponíveis", rangemode = "tozero"),
    yaxis = list(title = "", categoryorder = "array", categoryarray = rev(ord), automargin = TRUE),
    margin = list(l = 12, r = 18, t = 8, b = 85),
    legend = list(orientation = "h", x = 0, y = -.13), plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff",
    hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#252c49")))
  plotly::config(w, displaylogo = FALSE, toImageButtonOptions = list(format = "png", filename = "matrizes_produtos_2023_2050"))
}

registrar_matrizes <- function(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, pasta) {
  nome <- function(id) cadastro()$nome[match(id, cadastro()$cenario_id)]
  valor <- function(id, padrao = "Todos") { z <- input[[id]]; if (is.null(z) || !length(z)) padrao else z }
  multi <- function(id) {
    z <- as.character(input[[id]])
    z <- z[!is.na(z) & nzchar(z) & z != "Todos"]
    unique(z)
  }
  resultado <- reactive({
    req(identical(input$pagina, "matrizes"))
    revisao()
    withProgress(message = "Carregando resumos das matrizes", value = 0, matriz_carregar_rapido(pasta, selecionados()))
  })
  geografia <- reactive({revisao();matriz_geo_regioes(pasta)})
  zonas <- reactive({
    revisao()
    ids <- unique(unlist(lapply(resultado()$dados, function(x) x$zona_ids), use.names = FALSE))
    matriz_zonas(pasta, ids)
  })
  produtos <- reactive({
    partes <- lapply(resultado()$dados, function(x) x$produtos)
    if (!length(partes)) return(data.frame(produto_id = character(), produto = character(), grupo_carga = character()))
    d <- unique(do.call(rbind, partes)); d[order(d$produto), , drop = FALSE]
  })
  atualizar <- function(id, vals, nomes = vals, zona = FALSE, multiplo = FALSE) {
    vals <- as.character(vals)
    nomes <- as.character(nomes)

    if (multiplo) {
      atual <- as.character(isolate(input[[id]]))
      atual <- atual[!is.na(atual) & nzchar(atual) & atual != "Todos"]
      atual <- intersect(atual, vals)
      updateSelectizeInput(
        session, id,
        choices = setNames(vals, nomes),
        selected = atual,
        server = TRUE
      )
      return(invisible(NULL))
    }

    escolhas <- c("Todos" = "Todos", setNames(vals, nomes))
    atual <- isolate(input[[id]])
    if (is.null(atual) || length(atual) != 1L || !atual %in% unname(escolhas)) atual <- "Todos"
    if (zona) updateSelectizeInput(session, id, choices = escolhas, selected = atual, server = TRUE) else
      updateSelectInput(session, id, choices = escolhas, selected = atual)
  }
  observeEvent(list(produtos(), zonas()), {
    atualizar("matriz_grupo", sort(unique(produtos()$grupo_carga)), multiplo = TRUE)
    u <- sort(unique(zonas()$uf)); atualizar("matriz_uf_o", u, multiplo = TRUE); atualizar("matriz_uf_d", u, multiplo = TRUE)
    niveis <- c("Região Geográfica Imediata"="imediata")
    if (any(is.finite(zonas()$latitude)&is.finite(zonas()$longitude))) niveis <- c(niveis,"Município / zona"="municipio")
    atual <- isolate(input$matriz_nivel);if(is.null(atual)||!atual %in% niveis)atual<-"imediata"
    updateSelectInput(session,"matriz_nivel",choices=niveis,selected=atual)
  }, ignoreInit = FALSE)
  observeEvent(list(produtos(), input$matriz_grupo), {
    d <- produtos()
    grupos <- multi("matriz_grupo")

    if (length(grupos)) {
      d <- d[d$grupo_carga %in% grupos, , drop = FALSE]
    }

    # Produtos explicitamente selecionados continuam visíveis mesmo que
    # estejam fora dos grupos marcados, permitindo combinações entre grupos.
    atuais <- multi("matriz_produto")
    if (length(atuais)) {
      extras <- produtos()[produtos()$produto_id %in% atuais, , drop = FALSE]
      d <- unique(rbind(d, extras))
    }

    atualizar(
      "matriz_produto",
      d$produto_id,
      paste0(d$produto, " · ", d$grupo_carga),
      multiplo = TRUE
    )
  }, ignoreInit = FALSE)
  # O índice de zonas é calculado uma vez por mudança da matriz, e não
  # revarre milhões de linhas sempre que o usuário altera uma UF.
  zonas_disponiveis <- reactive({
    dados <- resultado()$dados
    list(
      origem = unique(unlist(lapply(dados, function(x) x$origens), use.names = FALSE)),
      destino = unique(unlist(lapply(dados, function(x) x$destinos), use.names = FALSE))
    )
  })
  for (lado in c("origem", "destino")) local({
    l <- lado; campo_uf <- if (l == "origem") "matriz_uf_o" else "matriz_uf_d"
    observeEvent(list(zonas(), zonas_disponiveis(), input[[campo_uf]]), {
      z <- zonas()
      z <- z[z$zona_id %in% zonas_disponiveis()[[l]], , drop = FALSE]
      u <- multi(campo_uf)
      if (length(u)) z <- z[z$uf %in% u, , drop = FALSE]
      z <- z[order(z$zona_nome, z$uf), , drop = FALSE]
      atualizar(paste0("matriz_", l), z$zona_id, matriz_rotulos_zonas(z), multiplo = TRUE)
    }, ignoreInit = FALSE)
  })
  observeEvent(input$matriz_limpar, {
    updateSelectizeInput(session, "matriz_grupo", selected = character(0))
    updateSelectizeInput(session, "matriz_produto", selected = character(0))
    for (id in c("matriz_uf_o", "matriz_uf_d")) updateSelectizeInput(session, id, selected = character(0))
    updateSelectizeInput(session,"matriz_mercado",selected=character(0))
    for (id in c("matriz_origem", "matriz_destino")) updateSelectizeInput(session, id, selected = character(0))
    session$sendCustomMessage("pnlMatrizesBrasil", list())
  })
  par <- reactive({
    ids <- selecionados(); a <- valor("matriz_mapa_a", "")
    if (!a %in% ids) a <- if (!length(ids)) "" else if (referencia() %in% names(resultado()$dados)) referencia() else
      if (length(resultado()$dados)) names(resultado()$dados)[1] else referencia()
    outros <- setdiff(ids, a); b <- valor("matriz_mapa_b", "")
    if (!b %in% outros) b <- if (length(outros)) outros[1] else ""
    c(a, b)
  })
  observeEvent(list(selecionados(), input$referencia, input$matriz_mapa_a, resultado()), {
    ids <- selecionados(); p <- par(); outros <- setdiff(ids, p[1])
    updateSelectInput(session, "matriz_mapa_a", choices = if (length(ids)) setNames(ids, nome(ids)) else c("Sem versão selecionada" = ""), selected = p[1])
    updateSelectInput(session, "matriz_mapa_b", choices = if (length(outros)) setNames(outros, nome(outros)) else c("Sem outra versão" = ""), selected = p[2])
  }, ignoreInit = FALSE)
  # Sem filtros, gráficos e mapas usam os resumos compactos pré-calculados.
  # Somente a seleção de atributos carrega a matriz OD completa.
  tem_filtros <- reactive({
    any(vapply(c("matriz_grupo", "matriz_produto", "matriz_uf_o", "matriz_uf_d",
      "matriz_origem", "matriz_destino"), function(id) length(multi(id)) > 0L, logical(1))) ||
      length(multi("matriz_mercado")) > 0L
  })
  dados_completos <- reactive({
    if (!tem_filtros()) return(NULL)
    withProgress(message = "Aplicando filtros à matriz OD", value = 0,
      matriz_carregar(pasta, names(resultado()$dados))$dados)
  })
  recortes <- reactive({
    if (!tem_filtros()) return(list())
    lapply(dados_completos(), function(m) matriz_recortar_mercado(matriz_recortar(m, zonas(), multi("matriz_grupo"), multi("matriz_produto"),
      multi("matriz_uf_o"), multi("matriz_uf_d"), multi("matriz_origem"), multi("matriz_destino")), zonas(), multi("matriz_mercado")))
  })
  juntar <- function(partes) if (length(partes)) do.call(rbind, partes) else data.frame()
  resumo_cenario <- function(id, nivel) {
    if (tem_filtros()) {
      r <- matriz_resumir(recortes()[[id]], if (nivel == "total") character() else
        if (nivel == "origem") "mun_origem" else if (nivel == "destino") "mun_destino" else "produto_id")
    } else r <- resultado()$dados[[id]]$resumos[[nivel]]
    r
  }
  totais <- reactive(juntar(lapply(names(resultado()$dados), function(id)
    matriz_anexar_resumo(resumo_cenario(id, "total"), id, nome(id)))))
  por_zona <- reactive({
    lado <- valor("matriz_lado", "origem")
    juntar(lapply(names(resultado()$dados), function(id) {
      r <- resumo_cenario(id, lado)
      names(r)[names(r) == paste0("mun_", lado)] <- "zona_id"
      matriz_anexar_resumo(r, id, nome(id), zonas = zonas())
    }))
  })
  por_localidade <- reactive({
    d <- por_zona()
    if (valor("matriz_nivel", "imediata") == "imediata") matriz_agrupar_regioes(d, geografia()) else d
  })
  por_produto <- reactive(juntar(lapply(names(resultado()$dados), function(id)
    matriz_anexar_resumo(resumo_cenario(id, "produto"), id, nome(id),
      produtos = resultado()$dados[[id]]$produtos))))
  mapas <- reactive({
    p <- par()
    if (valor("matriz_comparacao", "anos") == "anos") list(ids = rep(p[1], 2), anos = c(2023L, 2050L)) else
      list(ids = p, anos = rep(as.integer(valor("matriz_ano_mapas", "2050")), 2))
  })
  locais_mapa <- reactive({
    m <- mapas();matriz_selecionar_mapa(por_localidade(),m$ids,m$anos,as.numeric(valor("matriz_cobertura","95"))/100)
  })
  fundo_matrizes <- reactive({
    f <- fundo_mapa();e <- geografia()$fundo
    if (!nrow(e)) return(f)
    e$group <- e$group + if(nrow(f))max(f$group) else 0
    rbind(f,e)
  })
  # Limite visual aplicado ao volume agregado por região, separadamente por ano.
  minimo_mapa <- reactive({
    v <- suppressWarnings(as.numeric(valor("matriz_min_t", "10")))
    if (length(v) != 1L || !is.finite(v) || v < 0) 10 else v
  })
  locais_visiveis_mapa <- reactive({
    d <- por_localidade(); m <- mapas(); ids95 <- locais_mapa(); lim <- minimo_mapa()
    lapply(seq_along(m$ids), function(i) {
      z <- d[d$cenario_id == m$ids[i], , drop = FALSE]
      if (!nrow(z)) return(character())
      v <- z[[paste0("ton_", m$anos[i])]]
      unique(z$zona_id[z$zona_id %in% ids95 & is.finite(v) & v > lim &
        is.finite(z$latitude) & is.finite(z$longitude)])
    })
  })
  visual <- reactive({
    d <- por_localidade(); if (!nrow(d)) return(d)
    d$tooltip <- matriz_texto_hover(d, valor("matriz_lado", "origem"))
    m <- mapas(); exibidos <- locais_visiveis_mapa()
    juntar(lapply(c(2023L, 2050L), function(a) {
      z <- d; z$cenario_id <- paste(z$cenario_id, a, sep = "_"); z$valor <- z[[paste0("ton_", a)]]
      pares <- which(m$anos == a)
      chaves <- if (length(pares)) unique(unlist(lapply(pares, function(k)
        paste(m$ids[k], exibidos[[k]], sep = "|")), use.names = FALSE)) else character()
      mostrar <- paste(d$cenario_id, d$zona_id, sep = "|") %in% chaves
      z$latitude[!mostrar] <- NA_real_; z$longitude[!mostrar] <- NA_real_
      z$tooltip <- paste0("<b>Mapa ", a, "</b><br>", z$tooltip); z
    }))
  })
  escala <- reactive({
    d <- visual(); m <- mapas()
    if (!nrow(d)) return(0)
    v <- d$valor[d$cenario_id %in% paste(m$ids, m$anos, sep = "_") & is.finite(d$latitude) & is.finite(d$longitude) & is.finite(d$valor)]
    if (length(v)) max(v) else 0
  })
  output$matriz_status <- renderUI({
    d <- totais()
    avisos <- list()
    if (nrow(d) && any(d$ausentes_2023 > 0 | d$ausentes_2050 > 0)) {
      avisos[[length(avisos) + 1L]] <- div(class = "insight",
        "Há volumes ausentes neste recorte. Os totais mostram o volume disponível; a variação considera somente os registros com os dois anos.")
    }
    if (valor("matriz_nivel", "imediata") == "imediata" && length(geografia()$problemas)) {
      avisos[[length(avisos) + 1L]] <- div(class = "insight", paste(geografia()$problemas, collapse = " · "))
    }
    if (!length(avisos)) return(NULL)
    do.call(tagList, avisos)
  })
  output$matriz_metricas <- renderUI({
    d <- totais(); if (!nrow(d)) return(NULL)

    # A aba representa uma única matriz de demanda com os anos 2023 e 2050.
    # Por isso os cartões destacam os anos, sem repetir o nome do cenário.
    z <- d[1, ]
    diferenca <- z$ton_2050 - z$ton_2023

    div(class = "metric-grid matriz-grid",
      div(class = "metric blue",
        div(class = "label-text", "Matriz 2023"),
        div(class = "value", paste(matriz_com_numero(z$ton_2023 / 1e6), "mi t")),
        div(class = "detail", "Volume total disponível")),
      div(class = "metric primary",
        div(class = "label-text", "Matriz 2050"),
        div(class = "value", paste(matriz_com_numero(z$ton_2050 / 1e6), "mi t")),
        div(class = "detail", "Volume total disponível")),
      div(class = "metric",
        div(class = "label-text", "Diferença 2050 − 2023"),
        div(class = "value",
          if (is.finite(diferenca))
            paste0(if (diferenca > 0) "+" else "", matriz_com_numero(diferenca / 1e6), " mi t")
          else "Sem comparação"),
        div(class = "detail",
          if (is.finite(z$variacao_pct))
            paste0(if (z$variacao_pct > 0) "+" else "", matriz_com_numero(z$variacao_pct), "%")
          else if (is.finite(z$comum_2023) && z$comum_2023 == 0 && z$comum_2050 > 0)
            "Novo fluxo"
          else
            "Variação percentual indisponível"))
    )
  })
  output$matriz_legenda <- renderUI(legenda_bolinhas(escala()))
  for (k in 1:2) local({
    n <- k; sufixo <- if (n == 1L) "a" else "b"
    output[[paste0("matriz_titulo_mapa_", sufixo)]] <- renderUI({
      m <- mapas(); id <- m$ids[n]
      div(class = "matriz-map-title", if (nzchar(id)) paste(m$anos[n], if (valor("matriz_lado", "origem") == "origem") "Produção" else "Atração", sep = " · ") else "Selecione outra versão no início")
    })
    if (plotly_disponivel) output[[paste0("matriz_mapa_", n)]] <- plotly::renderPlotly({
      m <- mapas(); id <- m$ids[n]; d <- visual()
      if (!nrow(d)) d <- data.frame(cenario_id = character(), latitude = numeric(), longitude = numeric(), valor = numeric(), tooltip = character())
      msg <- if (!nzchar(id)) "Selecione outra versão no início" else if (!id %in% names(resultado()$dados)) "Matriz desta versão ainda indisponível" else
        if (!any(d$cenario_id == paste(id, m$anos[n], sep = "_") & is.finite(d$latitude) & is.finite(d$longitude)))
          if(!length(locais_visiveis_mapa()[[n]])&&valor("matriz_cobertura","95")=="95") "Sem volume positivo ou localização para a seleção de 95%" else "Sem locais com ponto/vínculo neste recorte" else NULL
      cor <- cadastro()$cor[match(id, cadastro()$cenario_id)]; if (is.na(cor)) cor <- "#929BD3"
      if (valor("matriz_comparacao", "anos") == "anos" && n == 2L) cor <- "#13B3A3"
      w <- matriz_mapa(d, paste(id, m$anos[n], sep = "_"), cor, escala(), fundo_matrizes(), msg)
      plotly::config(w, toImageButtonOptions = list(format = "png", filename = paste0("matriz_", id, "_", m$anos[n], "_", valor("matriz_lado", "origem"))))
    })
  })
  altura <- reactive({
    d <- por_produto(); n <- length(unique(d$produto)); top <- valor("matriz_top", "12")
    if (top != "todos") n <- min(n, as.integer(top))
    max(450L, 150L + n * max(36L, 16L * 2L * length(resultado()$dados)))
  })
  output$matriz_grafico <- renderUI(saida_grafico_portos("matriz_produtos_plot", paste0(altura(), "px")))
  if (plotly_disponivel) output$matriz_produtos_plot <- plotly::renderPlotly({
    d <- por_produto(); validate(need(nrow(d), "Sem dados neste recorte."))
    matriz_grafico_produtos(d, cadastro(), valor("matriz_top", "12"), altura())
  }) else output$matriz_produtos_plot <- renderPlot({
    validate(need(FALSE, "Instale plotly para habilitar a comparação interativa."))
  })
  # Tabelas grandes não são mais renderizadas na sessão.
  # Os resumos completos continuam disponíveis exclusivamente nos downloads abaixo.
  output$matriz_download_zonas <- downloadHandler(filename = function() paste0("matrizes_", valor("matriz_lado", "origem"), "_2023_2050.csv"),
    content = function(file) matriz_gravar_csv(matriz_tabela_resumo(por_localidade()), file))
  output$matriz_download_produtos <- downloadHandler(filename = function() "matrizes_produtos_2023_2050.csv",
    content = function(file) matriz_gravar_csv(matriz_tabela_resumo(por_produto(), FALSE), file))
  output$matriz_fontes_tabela <- renderUI({
    f <- resultado()$fontes
    tagList(lapply(seq_len(nrow(f)), function(i) p(class = "matriz-nota", strong(nome(f$cenario_id[i])), " · ", f$nome_matriz[i], tags$br(), f$arquivo_rds[i])))
  })
  invisible(list(resultado = resultado, zonas = zonas, geografia=geografia, recortes = recortes, totais = totais, por_zona = por_zona, por_localidade=por_localidade,
    por_produto = por_produto, visual = visual, locais_mapa=locais_mapa, mapas = mapas))
}

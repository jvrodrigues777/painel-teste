registrar_ferrovias_rede <- function(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, pasta) {
  nome <- function(id) cadastro()$nome[match(id, cadastro()$cenario_id)]
  produtos <- reactive({ req(identical(input$pagina, "ferrovias")); revisao(); produtos_rede_ferro(pasta) })

  # Divisas estaduais - base sf do app ou malha local opcional.
  # Não utiliza geobr, internet nem dados em tempo de execução externos.
  pnl_ufs <- reactive({
    revisao()
    if (!requireNamespace("sf", quietly = TRUE)) return(NULL)
    fundo <- tryCatch(fundo_mapa(), error = function(e) NULL)
    candidatos <- list()
    if (inherits(fundo, "sf") || inherits(fundo, "sfc")) {
      candidatos[[length(candidatos) + 1L]] <- fundo
    } else if (is.list(fundo)) {
      for (nm in c("estados", "ufs", "UF", "dados", "malha_uf", "limites_estaduais")) {
        x <- fundo[[nm]]
        if (inherits(x, "sf") || inherits(x, "sfc")) {
          candidatos[[length(candidatos) + 1L]] <- x
        }
      }
    }
    # Usa apenas malhas locais ou configuradas (sem acesso externo em tempo de execução).
    arquivos <- if (exists("caminhos_ufs_locais", mode = "function")) {
      caminhos_ufs_locais(pasta)
    } else {
      origem <- Sys.getenv("PNL2050_UFS", unset = "")
      unique(c(
        if (nzchar(origem)) origem else character(),
        file.path(pasta, "01_cadastros", c(
          "estados.geojson", "BR_UF_2022.gpkg", "BR_UF_2022.shp",
          "estados.gpkg", "limites_estaduais.gpkg"
        ))
      ))
    }
    validar_ufs <- function(z) {
      tryCatch({
        geom <- sf::st_geometry(z)
        if (length(geom) < 20L || length(geom) > 35L || is.na(sf::st_crs(geom))) NULL
        else {
          gg <- sf::st_transform(geom, 4326)
          bb <- sf::st_bbox(gg)
          # Rejeita continentes e mapas-múndi: exige extensão brasileira.
          if (bb["xmin"] < -76 || bb["xmax"] > -28 ||
              bb["ymin"] < -35 || bb["ymax"] > 7) NULL else gg
        }
      }, error = function(e) NULL)
    }
    for (z in candidatos) {
      g <- validar_ufs(z)
      if (!is.null(g)) return(g)
    }
    for (arq in arquivos[nzchar(arquivos)]) {
      if (!file.exists(arq)) next
      z <- tryCatch(sf::st_read(arq, quiet = TRUE), error = function(e) NULL)
      if (!is.null(z)) {
        g <- validar_ufs(z)
        if (!is.null(g)) return(g)
      }
    }
    NULL
  })

  redes_resultado <- reactive({
    req(identical(input$pagina, "ferrovias"))
    revisao()
    withProgress(message = "Carregando redes ferroviárias", value = 0,
      carregar_redes_ferro(pasta, selecionados()))
  })
  redes <- reactive(redes_resultado()$redes)
  saff_resultado <- reactive({
    req(identical(input$pagina, "ferrovias"), identical(input$rede_ferro_analise, "saff"))
    revisao()
    z <- tryCatch(withProgress(message = "Carregando a malha independente do SAFF", value = 0,
      carregar_saff_independente(pasta, produtos())), error = function(e) e)
    if (inherits(z, "error")) list(dados = NULL, problema = conditionMessage(z)) else list(dados = z, problema = NULL)
  })
  lista_saff <- reactive({ req(identical(input$pagina, "ferrovias")); revisao(); lista_ferrovias_saff(pasta) })

  valor_input <- function(id) selecoes_ferro(input[[id]])
  rotulo_selecao <- function(x, vazio = "Todos") if (!length(x)) vazio else paste(x, collapse = ", ")
  campo <- reactive({
    campo_volume_ferro(valor_input("rede_ferro_grupo"), valor_input("rede_ferro_produto"), produtos())
  })
  contexto <- reactive({
    p <- valor_input("rede_ferro_produto")
    nomes_produtos <- produtos()$produto[match(p, produtos()$produto_id)]
    paste(rotulo_selecao(valor_input("rede_ferro_grupo")),
          rotulo_selecao(nomes_produtos, "Todos os produtos"),
          rotulo_selecao(valor_input("rede_ferrovia")),
          rotulo_selecao(valor_input("rede_ferro_sentido")), sep = " · ")
  })
  observar_escolhas <- function(id, valores, rotulos = valores) {
    escolhas <- setNames(valores, rotulos)
    atual <- intersect(selecoes_ferro(isolate(input[[id]])), unname(escolhas))
    updateSelectizeInput(session, id, choices = escolhas, selected = atual)
  }
  observeEvent(list(redes(), lista_saff()), {
    fs <- sort(unique(c(unlist(lapply(redes(), function(r) r$links$ferrovia), use.names = FALSE), lista_saff())))
    observar_escolhas("rede_ferrovia", fs)
  }, ignoreInit = FALSE)
  observeEvent(list(produtos(), input$rede_ferro_grupo), {
    d <- produtos()
    g <- valor_input("rede_ferro_grupo")
    # Não restringir o cadastro ao grupo: seleção independente por produto.
    d <- d[order(d$produto), , drop = FALSE]
    observar_escolhas("rede_ferro_produto", d$produto_id, d$produto)
  }, ignoreInit = FALSE)
  observeEvent(input$rede_ferro_limpar, {
    for (id in c("rede_ferrovia", "rede_ferro_grupo", "rede_ferro_produto", "rede_ferro_sentido"))
      updateSelectizeInput(session, id, selected = character())
    updateSelectInput(session, "rede_ferro_exibir", selected = "volume")
    updateCheckboxInput(session, "rede_saff_alertas", value = FALSE)
    session$sendCustomMessage("pnlMapasBrasil", list())
  })
  observeEvent(input$ferro_estacao_limpar, {
    for (id in c("ferro_uf", "ferro_grupo", "ferro_sentido", "ferro_perfil", "ferro_nome")) updateSelectInput(session, id, selected = "Todos")
    updateSelectInput(session, "ferro_visao", selected = "ferrovia")
  })
  par_mapas <- reactive({
    ids <- selecionados()
    if (!length(ids)) return(c("", ""))
    a <- input$rede_ferro_mapa_a
    if (is.null(a) || !a %in% ids) a <- referencia()
    outros <- setdiff(ids, a)
    b <- input$rede_ferro_mapa_b
    if (is.null(b) || !b %in% outros) b <- if (length(outros)) outros[1] else ""
    c(a, b)
  })
  atualizar_par <- function() {
    ids <- selecionados(); par <- par_mapas(); outros <- setdiff(ids, par[1])
    updateSelectInput(session, "rede_ferro_mapa_a", choices = setNames(ids, nome(ids)), selected = par[1])
    updateSelectInput(session, "rede_ferro_mapa_b", choices = if (length(outros)) setNames(outros, nome(outros)) else c("Sem outra versão selecionada" = ""), selected = par[2])
  }
  observeEvent(list(selecionados(), cadastro(), input$referencia), atualizar_par(), ignoreInit = FALSE)
  observeEvent(input$rede_ferro_mapa_a, atualizar_par())

  comparacao <- reactive({
    req(length(selecionados()))
    comparar_links_ferro(redes(), selecionados(), referencia(), cadastro(), campo(),
                         valor_input("rede_ferrovia"), valor_input("rede_ferro_sentido"))
  })
  visual <- reactive({
    d <- hover_links_ferro(comparacao(), contexto(), nome(referencia()))
    if (!nrow(d)) return(d)

    esc <- function(x)
      as.character(htmltools::htmlEscape(as.character(x)))

    d$tooltip <- vapply(seq_len(nrow(d)), function(i) {
      z <- d[i, , drop = FALSE]

      tu <- if (is.finite(z$valor))
        paste0(num(z$valor / 1e6, 2), " mi t")
      else
        "Sem dado"

      diferenca <- if (is.finite(z$diferenca)) {
        sinal <- if (z$diferenca > 0) "+" else ""
        valor_dif <- paste0(sinal, num(z$diferenca / 1e6, 2), " mi t")

        if (is.finite(z$variacao_pct))
          paste0(valor_dif, " · ", num(z$variacao_pct, 2), "%")
        else
          valor_dif
      } else {
        "Sem comparação"
      }

      paste0(
        "<b>", esc(z$ferrovia), "</b><br>",
        "<b>TU:</b> ", tu, "<br>",
        "<b>Diferença vs. ", esc(nome(referencia())), ":</b> ", diferenca
      )
    }, character(1))

    d
  })
  resumo_ferrovias <- reactive(resumir_ferrovias_modelo(comparacao(), redes(), selecionados(), referencia(), cadastro(), campo()))
  altura_ferrovias <- reactive(max(460L, 160L + length(unique(resumo_ferrovias()$ferrovia)) * max(52L, 22L * length(selecionados()))))
  output$rede_ferro_status <- renderUI({
    req(identical(input$pagina, "ferrovias"))
    if (!length(selecionados())) return(div(class = "insight", "Selecione ao menos uma versão na página inicial."))
    res <- redes_resultado()
    problemas <- if (length(res$problemas)) lapply(names(res$problemas), function(id) p(strong(nome(id)), " · ", res$problemas[id]))
    disponivel <- vapply(res$redes, function(r) campo_disponivel_ferro(r, campo()), logical(1))
    div(class = "insight", strong(contexto()), problemas,
      if (any(!disponivel)) p(paste("Campo ausente neste recorte:", paste(nome(names(disponivel)[!disponivel]), collapse = ", "))),
      if (!plotly_disponivel) p("Instale plotly para habilitar mapas e informações ao passar o mouse."),
      if (length(res$redes)) paste(length(res$redes), "redes disponíveis · GTYPE = 2 · TU em toneladas."))
  })
  output$rede_ferro_metricas <- renderUI({
    d <- comparacao()
    if (!nrow(d)) return(NULL)
    div(class = "metric-grid", lapply(selecionados(), function(id) {
      z <- d[d$cenario_id == id & !is.na(d$no_recorte) & d$no_recorte, , drop = FALSE]
      
      # Correção: Soma ignorando NAs e verifica se o resultado é finito
      soma_tku <- if(nrow(z) > 0) sum(z$tku, na.rm = TRUE) else NA_real_
      valido <- nrow(z) > 0 && is.finite(soma_tku)
      
      # Para o detalhe, conta apenas links com fluxo > 0 (ignorando NA)
      links_fluxo <- if(nrow(z) > 0) sum(z$valor > 0, na.rm = TRUE) else 0
      
      div(class = paste("metric", if (id == "base_13a") "blue" else "primary"),
          div(class = "label-text", nome(id)),
          div(class = "value", if (valido) paste(num(soma_tku/1e9, 2), "bi TKU") else "Sem dados completos"),
          div(class = "detail", if (valido) paste("TKU geométrico ·", links_fluxo, "links físicos com fluxo") else "Confira a disponibilidade da rede/produto"))
    }))
  })
  output$rede_ferro_legenda <- renderUI(legenda_links_ferro(escala_mapa_ferro(visual(), par_mapas(), identical(input$rede_ferro_exibir, "diferenca")), identical(input$rede_ferro_exibir, "diferenca")))
  tabela <- function(d) {
    if (!nrow(d)) return(data.frame(Informação = "Sem trechos disponíveis neste recorte"))
    data.frame(Cenário = d$cenario, Link = d$no, `Nó 1` = d$from, `Nó 2` = d$to, Ferrovia = d$ferrovia,
      LINK_NAME = d$link_name, LINK_TYPE = d$link_type, `TU (t)` = round(d$valor, 2),
      `TU referência (t)` = round(d$valor_referencia, 2), `Diferença (t)` = round(d$diferenca, 2),
      `Variação (%)` = round(d$variacao_pct, 2), `TKU geométrico` = round(d$tku, 2),
      `Comprimento (km)` = round(d$km, 3), Leitura = d$leitura, check.names = FALSE)
  }
  desenhar_grafico <- function(d, cad, ids, interativo, altura) {
    validate(need(nrow(d) && any(is.finite(d$valor)), "Nenhum dado comparável neste recorte. Confira a disponibilidade e a cobertura."))
    if (interativo) grafico_portos_interativo(d, cad, ids, altura, 12L) else grafico_comparativo(d, cad, ids, 1e6, "Milhões de toneladas", 12L)
  }
  output$rede_ferro_grafico <- renderUI(saida_grafico_portos("rede_ferro_plot", paste0(altura_ferrovias(), "px")))
  output$rede_ferro_plot <- if (plotly_disponivel) plotly::renderPlotly(grafico_ferrovias_modelo(resumo_ferrovias(), cadastro(), selecionados(), TRUE, altura_ferrovias())) else renderPlot(grafico_ferrovias_modelo(resumo_ferrovias(), cadastro(), selecionados(), FALSE))
  tabela_ferrovias <- function(d) {
    if (!nrow(d)) return(data.frame(Informação = "Sem ferrovias disponíveis neste recorte"))
    data.frame(Ferrovia = d$ferrovia, Cenário = d$cenario, `TU máximo (t)` = round(d$valor, 2),
      `TU máximo da referência (t)` = round(d$valor_referencia, 2), `Diferença (t)` = round(d$diferenca, 2),
      `Variação (%)` = round(d$variacao_pct, 2), Trechos = d$links, `Trechos com fluxo` = d$links_com_fluxo,
      Leitura = d$leitura, check.names = FALSE)
  }
  output$rede_ferro_resumo_download <- downloadHandler(filename = function() paste0("ferrovias_tu_maximo_", Sys.Date(), ".csv"),
    content = function(file) write.csv2(tabela_ferrovias(resumo_ferrovias()), file, row.names = FALSE, fileEncoding = "UTF-8", na = ""))
  output$rede_ferro_download <- downloadHandler(filename = function() paste0("ferrovias_links_", Sys.Date(), ".csv"),
    content = function(file) write.csv2(tabela(comparacao()), file, row.names = FALSE, fileEncoding = "UTF-8", na = ""))

  saff_filtro <- reactive({
    res <- saff_resultado(); req(!is.null(res$dados))
    grupo <- valor_input("rede_ferro_grupo")
    produto <- valor_input("rede_ferro_produto")
    ferrovia <- valor_input("rede_ferrovia")
    exato <- recorte_saff_ferro(res$dados, grupo, produto, ferrovia)
    # O cadastro SAFF nem sempre possui correspondência no nível de produto.
    # Nesse caso, não apresenta zero como se fosse fluxo observado nulo:
    # mantém o recorte do grupo de carga e informa a cobertura no cabeçalho.
    if (length(produto) && !length(exato)) {
      grupo_idx <- recorte_saff_ferro(res$dados, grupo, character(), ferrovia)
      if (length(grupo_idx)) return(list(indices = grupo_idx, fallback_grupo = TRUE, produto = produto))
    }
    list(indices = exato, fallback_grupo = FALSE, produto = produto)
  })
  saff_indices <- reactive(saff_filtro()$indices)
  saff_alocacao <- reactive({
    res <- saff_resultado(); req(!is.null(res$dados))
    rede_carregamento_saff(res$dados, saff_indices(), isTRUE(input$rede_saff_alertas))
  })
  cadastro_saff <- reactive({
    d <- cadastro(); a <- d[1, , drop = FALSE]
    a$cenario_id <- "saff_observado"; a$nome <- "SAFF 2023"; a$cor <- "#C58B2D"; a$ano_matriz <- "2023"
    rbind(a, d)
  })
  saff_linhas <- reactive({
    res <- saff_resultado(); req(!is.null(res$dados))
    ctx <- contexto()
    visual_saff_independente(res$dados, saff_alocacao(), ctx, valor_input("rede_ferrovia"))
  })
  saff_visual <- reactive({
    # União para apresentação: as duas malhas não precisam coincidir, e nenhum
    # trecho do modelo é cortado pela disponibilidade do SAFF.
    m <- visual(); res <- saff_resultado()
    if (is.null(res$dados)) return(m)
    partes <- list(saff_linhas(), m)
    campos <- unique(unlist(lapply(partes, names)))
    partes <- lapply(partes, function(z) {
      for (k in setdiff(campos, names(z))) z[[k]] <- rep(NA, nrow(z))
      z[, campos, drop = FALSE]
    })
    do.call(rbind, partes)
  })
  saff_resumo <- reactive({
    res <- saff_resultado(); req(!is.null(res$dados))
    resumo_od_saff(res$dados, saff_indices())
  })
  observeEvent(list(selecionados(), cadastro()), {
    ids <- selecionados()
    atual <- isolate(input$rede_saff_comparar)
    if (is.null(atual) || !atual %in% ids) atual <- if (length(ids)) ids[1] else ""
    updateSelectInput(session, "rede_saff_comparar",
      choices = if (length(ids)) setNames(ids, nome(ids)) else c("Nenhuma versão selecionada" = ""),
      selected = atual)
  }, ignoreInit = FALSE)

  saff_comparacao_tu <- reactive({
    obs <- saff_resumo()
    id <- input$rede_saff_comparar
    req(nzchar(id), nrow(obs))

    mod <- resumo_ferrovias()
    if (is.data.frame(mod) && nrow(mod) && "cenario_id" %in% names(mod)) {
      mod <- mod[mod$cenario_id == id, , drop = FALSE]
    } else {
      mod <- data.frame(ferrovia = character(), valor = numeric(), stringsAsFactors = FALSE)
    }

    obs_cats <- if ("categoria" %in% names(obs)) as.character(obs$categoria) else character()
    mod_cats <- if ("ferrovia" %in% names(mod)) as.character(mod$ferrovia) else character()
    categorias <- sort(unique(c(obs_cats, mod_cats)))
    if (!length(categorias)) return(data.frame())

    obs_v <- if (nrow(obs) && all(c("valor", "categoria") %in% names(obs))) {
      as.numeric(obs$valor[match(categorias, obs$categoria)])
    } else rep(NA_real_, length(categorias))
    mod_v <- if (nrow(mod) && all(c("valor", "ferrovia") %in% names(mod))) {
      as.numeric(mod$valor[match(categorias, mod$ferrovia)])
    } else rep(NA_real_, length(categorias))
    dif <- mod_v - obs_v
    pct <- ifelse(is.finite(obs_v) & obs_v > 0, 100 * dif / obs_v, NA_real_)
    nome_cen <- nome(id)
    if (length(nome_cen) != 1L || is.na(nome_cen) || !nzchar(nome_cen)) nome_cen <- id

    data.frame(
      ferrovia = categorias,
      saff = obs_v,
      modelo = mod_v,
      diferenca = dif,
      variacao_pct = pct,
      cenario_id = rep(id, length(categorias)),
      cenario = rep(nome_cen, length(categorias)),
      stringsAsFactors = FALSE
    )
  })

  grafico_saff_tu <- function(interativo = TRUE) {
    d <- saff_comparacao_tu()
    validate(need(nrow(d), "Sem ferrovias disponíveis para esta comparação."))
    d <- d[order(-pmax(ifelse(is.finite(d$saff), d$saff, 0), ifelse(is.finite(d$modelo), d$modelo, 0))), , drop = FALSE]
    d$ferrovia <- factor(d$ferrovia, levels = rev(d$ferrovia))
    cor_modelo <- texto(cadastro()$cor[match(d$cenario_id[1], cadastro()$cenario_id)], "#929BD3")
    fmt_dif <- function(x, pct) {
      if (!is.finite(x)) return("Diferença indisponível")
      a <- paste0(if (x > 0) "+" else "", num(x / 1e6, 2), " mi t")
      if (is.finite(pct)) paste0(a, " · ", if (pct > 0) "+" else "", num(pct, 2), "%") else paste0(a, " · base SAFF zero/ausente")
    }
    d$hover <- vapply(seq_len(nrow(d)), function(i)
      paste0("<b>", htmltools::htmlEscape(as.character(d$ferrovia[i])), "</b><br>Diferença modelo − SAFF: ",
        fmt_dif(d$diferenca[i], d$variacao_pct[i])), character(1))

    if (interativo) {
      w <- plotly::plot_ly()
      if (any(is.finite(d$saff))) {
        w <- plotly::add_bars(w, y = d$ferrovia, x = d$saff / 1e6, orientation = "h",
          name = "SAFF 2023", marker = list(color = COR_REFERENCIA_SAFF), text = d$hover, hoverinfo = "text")
      }
      if (any(is.finite(d$modelo))) {
        w <- plotly::add_bars(w, y = d$ferrovia, x = d$modelo / 1e6, orientation = "h",
          name = d$cenario[1], marker = list(color = cor_modelo), text = d$hover, hoverinfo = "text")
      }
      w <- plotly::layout(w, barmode = "group", xaxis = list(title = "TU (milhões de toneladas)", rangemode = "tozero"),
        yaxis = list(title = "", automargin = TRUE), legend = list(orientation = "h", x = 0, y = -.10),
        margin = list(l = 120, r = 25, b = 80, t = 15), paper_bgcolor = "white", plot_bgcolor = "white")
      return(plotly::config(w, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d")))
    }

    long <- rbind(
      data.frame(ferrovia = d$ferrovia, serie = "SAFF 2023", valor = d$saff / 1e6),
      data.frame(ferrovia = d$ferrovia, serie = d$cenario[1], valor = d$modelo / 1e6)
    )
    ggplot2::ggplot(long, ggplot2::aes(y = ferrovia, x = valor, fill = serie)) +
      ggplot2::geom_col(position = "dodge", na.rm = TRUE) +
      ggplot2::scale_fill_manual(values = c("SAFF 2023" = COR_REFERENCIA_SAFF, setNames(cor_modelo, d$cenario[1]))) +
      ggplot2::labs(x = "TU (milhões de toneladas)", y = NULL) + tema_pnl()
  }

  saff_comparacao_tku <- reactive({
    obs <- saff_resumo()
    id <- input$rede_saff_comparar
    req(nzchar(id), nrow(obs))

    mod_links <- comparacao()
    if (is.data.frame(mod_links) && nrow(mod_links) &&
        all(c("cenario_id", "presente", "no_recorte") %in% names(mod_links))) {
      mod_links <- mod_links[
        mod_links$cenario_id == id &
        mod_links$presente %in% TRUE &
        mod_links$no_recorte %in% TRUE,
        ,
        drop = FALSE
      ]
    } else {
      mod_links <- data.frame()
    }

    if (nrow(mod_links)) {
      mod <- aggregate(
        tku ~ ferrovia,
        mod_links,
        function(x) if (all(is.finite(x))) sum(x) else NA_real_
      )
    } else {
      mod <- data.frame(ferrovia = character(), tku = numeric(), stringsAsFactors = FALSE)
    }

    categorias <- sort(unique(c(
      as.character(obs$categoria),
      as.character(mod$ferrovia)
    )))
    if (!length(categorias)) return(data.frame())

    obs_v <- if (nrow(obs) && all(c("tku", "categoria") %in% names(obs))) {
      as.numeric(obs$tku[match(categorias, obs$categoria)])
    } else rep(NA_real_, length(categorias))
    mod_v <- if (nrow(mod) && all(c("tku", "ferrovia") %in% names(mod))) {
      as.numeric(mod$tku[match(categorias, mod$ferrovia)])
    } else rep(NA_real_, length(categorias))
    dif <- mod_v - obs_v
    pct <- ifelse(is.finite(obs_v) & obs_v > 0, 100 * dif / obs_v, NA_real_)
    nome_cen <- nome(id)
    if (length(nome_cen) != 1L || is.na(nome_cen) || !nzchar(nome_cen)) nome_cen <- id

    data.frame(
      ferrovia = categorias,
      saff = obs_v,
      modelo = mod_v,
      diferenca = dif,
      variacao_pct = pct,
      cenario_id = rep(id, length(categorias)),
      cenario = rep(nome_cen, length(categorias)),
      stringsAsFactors = FALSE
    )
  })

  grafico_saff_tku <- function(interativo = TRUE) {
    d <- saff_comparacao_tku()
    validate(need(nrow(d), "Sem ferrovias disponíveis para esta comparação."))

    d <- d[
      order(-pmax(
        ifelse(is.finite(d$saff), d$saff, 0),
        ifelse(is.finite(d$modelo), d$modelo, 0)
      )),
      ,
      drop = FALSE
    ]

    d$ferrovia <- factor(d$ferrovia, levels = rev(d$ferrovia))
    cor_modelo <- texto(
      cadastro()$cor[match(d$cenario_id[1], cadastro()$cenario_id)],
      "#929BD3"
    )

    fmt_dif <- function(x, pct) {
      if (!is.finite(x)) return("Diferença indisponível")
      a <- paste0(
        if (x > 0) "+" else "",
        num(x / 1e9, 2),
        " bi TKU"
      )
      if (is.finite(pct))
        paste0(
          a, " · ",
          if (pct > 0) "+" else "",
          num(pct, 2), "%"
        )
      else
        a
    }

    d$hover <- vapply(seq_len(nrow(d)), function(i)
      paste0(
        "<b>", htmltools::htmlEscape(as.character(d$ferrovia[i])), "</b><br>",
        "Diferença modelo − SAFF: ",
        fmt_dif(d$diferenca[i], d$variacao_pct[i])
      ),
      character(1)
    )

    if (interativo) {
      w <- plotly::plot_ly()
      if (any(is.finite(d$saff))) {
        w <- plotly::add_bars(
          w,
          y = d$ferrovia,
          x = d$saff / 1e9,
          orientation = "h",
          name = "SAFF 2023",
          marker = list(color = COR_REFERENCIA_SAFF),
          text = d$hover,
          hoverinfo = "text"
        )
      }
      if (any(is.finite(d$modelo))) {
        w <- plotly::add_bars(
          w,
          y = d$ferrovia,
          x = d$modelo / 1e9,
          orientation = "h",
          name = d$cenario[1],
          marker = list(color = cor_modelo),
          text = d$hover,
          hoverinfo = "text"
        )
      }
      w <- plotly::layout(
        w,
        barmode = "group",
        xaxis = list(title = "TKU (bilhões)", rangemode = "tozero"),
        yaxis = list(title = "", automargin = TRUE),
        legend = list(orientation = "h", x = 0, y = -.10),
        margin = list(l = 120, r = 25, b = 80, t = 15),
        paper_bgcolor = "white",
        plot_bgcolor = "white"
      )
      return(
        plotly::config(
          w,
          displaylogo = FALSE,
          modeBarButtonsToRemove = c("select2d", "lasso2d")
        )
      )
    }

    long <- rbind(
      data.frame(
        ferrovia = d$ferrovia,
        serie = "SAFF 2023",
        valor = d$saff / 1e9
      ),
      data.frame(
        ferrovia = d$ferrovia,
        serie = d$cenario[1],
        valor = d$modelo / 1e9
      )
    )

    ggplot2::ggplot(
      long,
      ggplot2::aes(y = ferrovia, x = valor, fill = serie)
    ) +
      ggplot2::geom_col(position = "dodge", na.rm = TRUE) +
      ggplot2::scale_fill_manual(
        values = c(
          "SAFF 2023" = COR_REFERENCIA_SAFF,
          setNames(cor_modelo, d$cenario[1])
        )
      ) +
      ggplot2::labs(x = "TKU (bilhões)", y = NULL) +
      tema_pnl()
  }

  output$rede_saff_plot_tku <- if (plotly_disponivel)
    plotly::renderPlotly(grafico_saff_tku(TRUE))
  else
    renderPlot(grafico_saff_tku(FALSE))

  output$rede_saff_status <- renderUI({
    res <- saff_resultado()
    if (!is.null(res$problema)) {
      return(div(class = "insight", strong("SAFF 2023 indisponível: "), res$problema))
    }
    NULL
  })
  output$rede_saff_metricas <- renderUI({
    a <- saff_alocacao()

    valores <- c(
      paste0(num(a$total_od / 1e6, 2), " mi t"),
      paste0(num(a$tku_od / 1e9, 2), " bi TKU")
    )

    rotulos <- c(
      "TU observado SAFF",
      "TKU observado SAFF"
    )

    div(
      class = "metric-grid",
      lapply(seq_along(valores), function(i)
        div(
          class = "metric observado",
          div(class = "label-text", rotulos[i]),
          div(class = "value", valores[i])
        )
      )
    )
  })
  output$rede_saff_legenda <- renderUI(legenda_links_ferro(escala_mapa_ferro(saff_visual(), c("saff_observado", par_mapas())), saff = TRUE))
  output$rede_saff_plot_tu <- if (plotly_disponivel) plotly::renderPlotly(grafico_saff_tu(TRUE)) else renderPlot(grafico_saff_tu(FALSE))
  auditoria_saff <- reactive({
    res <- saff_resultado(); req(!is.null(res$dados))
    d <- res$dados$fluxos[saff_indices(), , drop = FALSE]
    campos <- c("fluxo_id", "ano", "ferrovia", "produto", "grupo_carga", "produto_id", "associacao_produto", "estacao_origem", "uf_origem", "estacao_destino", "uf_destino", "tu", "tku", "distancia_saff_km", "status_rota", "distancia_rota_km", "cobertura_geometria_pct", "revisar_distancia", "revisar_conexao", "tem_caminho")
    d[, intersect(campos, names(d)), drop = FALSE]
  })
  output$rede_saff_trechos_download <- downloadHandler(
    filename = function() paste0("saff_2023_trechos_", Sys.Date(), ".csv"),
    content = function(file) {
      z <- saff_linhas()
      tabela_trechos <- data.frame(
        Ferrovia = z$ferrovia, Trecho = z$link_name,
        Origem = z$estacao_origem, Destino = z$estacao_destino,
        `TU no trecho (t)` = round(z$valor, 2),
        `Extensão (km)` = round(z$km, 2), check.names = FALSE)
      write.csv2(tabela_trechos, file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
    }
  )
  output$rede_saff_estacoes_download <- downloadHandler(
    filename = function() paste0("saff_2023_cadastro_trechos_", Sys.Date(), ".csv"),
    content = function(file) {
      res <- saff_resultado(); req(!is.null(res$dados))
      write.csv2(res$dados$trechos, file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
    }
  )
  output$rede_saff_download <- downloadHandler(filename = function() paste0("saff_2023_auditoria_malha_propria_", Sys.Date(), ".csv"),
    content = function(file) write.csv2(auditoria_saff(), file, row.names = FALSE, fileEncoding = "UTF-8", na = ""))
  titulo_mapa <- function(id, observado = FALSE) {
    if (!nzchar(id)) return(h4("Selecione outra versão no início"))
    ano <- if (observado) "2023" else cadastro()$ano_matriz[match(id, cadastro()$cenario_id)]
    tagList(h4(if (observado) "SAFF 2023 · malha própria" else nome(id)), p(class = "map-subtitle", paste(ano, contexto(), sep = " · ")))
  }
  output$rede_ferro_titulo_1 <- renderUI(titulo_mapa(par_mapas()[1]))
  output$rede_ferro_titulo_2 <- renderUI(titulo_mapa(par_mapas()[2]))
  output$rede_saff_titulo_1 <- renderUI(titulo_mapa("saff_observado", TRUE))
  output$rede_saff_titulo_2 <- renderUI(titulo_mapa(par_mapas()[1]))
  output$rede_saff_titulo_3 <- renderUI(titulo_mapa(par_mapas()[2]))
  desenhar_mapa <- function(saff = FALSE, pos = 1L) {
    ids <- if (saff) c("saff_observado", par_mapas()) else par_mapas()
    id <- ids[pos]
    d <- if (saff) saff_visual() else visual()
    r <- if (id == "saff_observado") { res <- saff_resultado(); if (is.null(res$dados)) NULL else saff_alocacao()$rede } else redes()[[id]]
    cor <- if (id == "saff_observado") "#C58B2D" else texto(cadastro()$cor[match(id, cadastro()$cenario_id)], "#929BD3")
    dif <- !saff && identical(input$rede_ferro_exibir, "diferenca")
    # Se d for nulo ou vazio, tenta usar a malha inteira (r$links) para o fundo
    if(is.null(d) || !nrow(d)) {
      msg <- "Sem fluxo para o filtro GSA, exibindo malha base."
      # Você pode criar um d_fallback aqui se quiser mostrar a rede inteira
    } else {
      msg <- NULL
    }
     mapa_ferroviario(d, id, r, cor, escala_mapa_ferro(d, ids, dif), fundo_mapa(),
       if (saff) "ferro_saff" else "ferro_modelo", dif, msg, estados = pnl_ufs())
  }
  if (plotly_disponivel) {
    output$rede_ferro_mapa_1 <- plotly::renderPlotly(desenhar_mapa(FALSE, 1L))
    output$rede_ferro_mapa_2 <- plotly::renderPlotly(desenhar_mapa(FALSE, 2L))

    for (pos in 1:3) {
      local({
        indice <- pos
        output[[paste0("rede_saff_mapa_", indice)]] <- plotly::renderPlotly({
          req(identical(input$pagina, "ferrovias"),
              identical(input$rede_ferro_analise, "saff"))
          res <- saff_resultado()
          validate(need(is.null(res$problema), paste("SAFF 2023 indisponível:", res$problema)))
          desenhar_mapa(TRUE, indice)
        })
      })
    }
  }

  invisible(list(redes = redes, comparacao = comparacao, visual = visual, resumo_ferrovias = resumo_ferrovias, par_mapas = par_mapas,
    saff_resultado = saff_resultado, saff_alocacao = saff_alocacao, saff_visual = saff_visual, saff_linhas = saff_linhas, saff_resumo = saff_resumo, auditoria_saff = auditoria_saff))
}

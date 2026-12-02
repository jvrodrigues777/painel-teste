registrar_portos <- function(input, output, session, autenticado, selecionados,
                             referencia, cadastro, revisao,
                             fundo_mapa_resultado, fundo_mapa,
                             nome_cenario, aviso_dados, comparar,
                             pasta_cenarios) {
  filtros <- criar_atualizador_filtros(session, input)

  portos_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_resultados(selecionados(), "portos", pasta_cenarios)
  })

  antaq_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_antaq(arquivo_antaq, arquivo_pontos_antaq, arquivo_auditoria_antaq)
  })

  produtos_portuarios_resultado <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_cadastro_produtos_portuarios(arquivo_produtos_portuarios)
  })
  produtos_portuarios <- shiny::reactive(produtos_portuarios_resultado()$dados)

  antaq_produtos_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_antaq_produtos(arquivo_antaq_produtos)
  })

  portos_produtos_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_portos_produtos(selecionados(), pasta_cenarios, produtos_portuarios(), portos_resultados()$dados)
  })

  produto_selecionado <- shiny::reactive(length(selecao_multipla(input$porto_produto)) > 0L)
  portos_atuais <- shiny::reactive({
    if (!produto_selecionado()) return(portos_resultados()$dados)
    filtrar_porto_multi(portos_produtos_resultados()$dados, "produto_id", input$porto_produto)
  })

  localizacao_complexos <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_localizacao_complexos(arquivo_localizacao_complexos, arquivo_complexos)
  })

  associacao_complexos <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "portos"))
    revisao()
    carregar_associacao_complexos(arquivo_associacao_complexos)
  })
  portos_associados <- shiny::reactive(associar_modelo_complexos(portos_atuais(), associacao_complexos()$dados))

  output$porto_disponibilidade <- shiny::renderUI(aviso_dados(portos_resultados()))

  shiny::observeEvent(list(portos_resultados(), antaq_resultados(), input$porto_analise), {
    d <- associar_modelo_complexos(portos_resultados()$dados, associacao_complexos()$dados)
    a <- antaq_resultados()$dados
    filtros$multiplo("porto_uf", c(d$uf, a$uf))
    filtros$multiplo("porto_sentido", c(d$sentido, a$sentido))
    filtros$multiplo("porto_perfil", c(d$perfil, a$perfil))

    if (identical(input$porto_analise, "antaq")) {
      filtros$multiplo("porto_complexo", a$complexo_nome, label = "Complexo portuário")
    } else {
      filtros$multiplo("porto_complexo", d$porto_nome, label = "Porto município")
    }
  }, ignoreInit = FALSE)

  shiny::observeEvent(list(produtos_portuarios(), input$porto_perfil), {
    grupos <- selecao_multipla(input$porto_perfil)
    d <- produtos_portuarios()

    if (length(grupos)) {
      d <- d[d$perfil %in% grupos, , drop = FALSE]
    }

    # Mantém produtos já selecionados mesmo quando pertencem a outro grupo:
    # isso permite comparar, por exemplo, soja + minério simultaneamente.
    atuais <- selecao_multipla(shiny::isolate(input$porto_produto))
    if (length(atuais)) {
      extras <- produtos_portuarios()[produtos_portuarios()$produto_id %in% atuais, , drop = FALSE]
      d <- unique(rbind(d, extras))
    }

    filtros$multiplo(
      "porto_produto",
      d$produto_id,
      paste0(d$produto, " · ", d$perfil)
    )
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$porto_limpar, {
    for (id in c("porto_complexo", "porto_uf", "porto_sentido", "porto_perfil", "porto_produto")) {
      shiny::updateSelectizeInput(session, id, selected = character(0))
    }
    shiny::updateSelectInput(session, "porto_ranking_n", selected = "12")
    shiny::updateSelectInput(session, "porto_ranking_base", selected = "antaq_observado")
    session$sendCustomMessage("pnlMapasBrasil", list())
  })

  # ---------------------------------------------------------------------------
  # Ranking dos complexos portuários
  # ---------------------------------------------------------------------------
  shiny::observeEvent(list(selecionados(), referencia(), cadastro()), {
    ids <- selecionados()
    ref <- if (length(ids)) referencia() else ""

    rotulos <- if (length(ids)) nome_cenario(ids) else character()
    if (length(ids) && nzchar(ref)) {
      rotulos[ids == ref] <- paste0(rotulos[ids == ref], " (referência)")
    }

    escolhas_ranking <- c(
      "Movimentação ANTAQ 2023" = "antaq_observado",
      if (length(ids)) setNames(ids, rotulos) else character(),
      "Maior diferença absoluta" = "diferenca_referencia"
    )

    atual <- shiny::isolate(input$porto_ranking_base)
    if (is.null(atual) || !atual %in% unname(escolhas_ranking)) {
      atual <- "antaq_observado"
    }

    shiny::updateSelectInput(
      session, "porto_ranking_base",
      choices = escolhas_ranking,
      selected = atual
    )
  }, ignoreInit = FALSE)

  porto_ranking_limite <- shiny::reactive({
    x <- input$porto_ranking_n
    if (is.null(x) || identical(x, "Todos")) return(Inf)
    n <- suppressWarnings(as.integer(x))
    if (!is.finite(n) || n < 1L) 12L else n
  })

  porto_ranking_nome_base <- shiny::reactive({
    base <- input$porto_ranking_base
    if (is.null(base) || identical(base, "antaq_observado")) {
      return("movimentação observada na ANTAQ 2023")
    }
    if (identical(base, "diferenca_referencia")) {
      if (identical(input$porto_analise, "antaq")) {
        return("maior diferença absoluta em relação à ANTAQ 2023")
      }
      return(paste0("maior diferença absoluta em relação a ", nome_cenario(referencia())))
    }
    nome <- nome_cenario(base)
    if (!length(nome) || is.na(nome) || !nzchar(nome)) nome <- base
    paste0("movimentação em ", nome)
  })

  par_mapas <- shiny::reactive({
    ids <- selecionados()
    if (!length(ids)) return(c("", ""))
    a <- input$porto_mapa_a
    if (is.null(a) || !a %in% ids) a <- referencia()
    outros <- setdiff(ids, a)
    b <- input$porto_mapa_b
    if (is.null(b) || !b %in% outros) b <- if (length(outros)) outros[1] else ""
    c(a, b)
  })

  shiny::observeEvent(list(selecionados(), cadastro(), input$referencia), {
    par <- par_mapas(); ids <- selecionados()
    shiny::updateSelectInput(session, "porto_mapa_a", choices = setNames(ids, nome_cenario(ids)), selected = par[1])
    outros <- setdiff(ids, par[1])
    shiny::updateSelectInput(session, "porto_mapa_b",
      choices = if (length(outros)) setNames(outros, nome_cenario(outros)) else c("Sem outra versão selecionada" = ""),
      selected = par[2])
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$porto_mapa_a, {
    par <- par_mapas(); outros <- setdiff(selecionados(), par[1])
    shiny::updateSelectInput(session, "porto_mapa_b",
      choices = if (length(outros)) setNames(outros, nome_cenario(outros)) else c("Sem outra versão selecionada" = ""),
      selected = par[2])
  })

  porto_contexto <- shiny::reactive({
    grupos <- selecao_multipla(input$porto_perfil)
    produtos_ids <- selecao_multipla(input$porto_produto)

    grupo <- if (!length(grupos)) "Todos os grupos" else paste(grupos, collapse = ", ")

    produto <- if (!length(produtos_ids)) {
      "Todos os produtos"
    } else {
      nomes_prod <- produtos_portuarios()$produto[match(produtos_ids, produtos_portuarios()$produto_id)]
      nomes_prod[is.na(nomes_prod) | !nzchar(nomes_prod)] <- produtos_ids[is.na(nomes_prod) | !nzchar(nomes_prod)]
      paste(nomes_prod, collapse = ", ")
    }

    sentidos <- selecao_multipla(input$porto_sentido)
    sentido <- if (!length(sentidos)) "Todos os sentidos" else paste(sentidos, collapse = ", ")

    paste(grupo, produto, sentido, sep = " · ")
  })

  output$porto_produto_status <- shiny::renderUI({
    cadastro_erros <- produtos_portuarios_resultado()$problemas
    if (!produto_selecionado()) {
      if (!length(cadastro_erros)) return(NULL)
      return(div(class = "insight", strong("Produto indisponível neste momento. "),
        "Os gráficos por grupo de carga continuam disponíveis. ", paste(cadastro_erros, collapse = " · ")))
    }
    problemas <- portos_produtos_resultados()$problemas
    detalhes <- if (length(problemas)) lapply(names(problemas), function(id)
      p(strong(nome_cenario(id)), if (problemas[id] == "Ainda sem arquivo") "· volume por produto ainda não fornecido." else paste("·", problemas[id])))
    div(class = "insight", strong(porto_contexto()),
      "O filtro de produto usa o detalhamento ANTAQ recebido. Versões sem volume por produto ficam indisponíveis nesse recorte.", detalhes,
      lapply(c(cadastro_erros, antaq_produtos_resultados()$problemas), shiny::p))
  })

  output$porto_recursos_status <- shiny::renderUI({
    if (plotly_disponivel) return(NULL)
    div(class = "insight", strong("Mapas e informações interativas indisponíveis neste computador. "),
      "Os gráficos e tabelas continuam disponíveis. Execute o instalador de pacotes da atualização e reabra o painel para habilitar os mapas.")
  })

  # Versões do modelo = TODOS os portos disponíveis no modelo, por Porto Município.
  # A associação a complexo é usada apenas onde ela é necessária (mapa/ANTAQ).
  porto_recorte <- shiny::reactive({
    d <- portos_associados()
    d <- d[toupper(d$perfil) != "TOTAL", , drop = FALSE]
    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("porto_nome", "porto_complexo"))) {
      d <- filtrar_porto_multi(d, par[1], input[[par[2]]])
    }
    filtrar_porto_multi(d, "perfil", input$porto_perfil)
  })
  porto_filtrado <- shiny::reactive(porto_recorte())

  output$complexos_cobertura <- shiny::renderUI({
    if (!length(selecionados())) return(NULL)
    d <- porto_recorte()
    linhas <- lapply(selecionados(), function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      if (!nrow(z)) return(p(paste(nome_cenario(id), "· sem registros neste recorte.")))
      total <- sum(z$tu)
      pendente <- sum(z$tu[!nzchar(z$complexo_id)])
      p(strong(nome_cenario(id)), paste0(" · ", if (total > 0) paste0(num(100 * (total - pendente) / total, 1), "% do volume associado; ") else "",
        num(pendente / 1e6, 2), " mi t aguardando associação a complexo."))
    })
    div(class = "insight", lapply(associacao_complexos()$problemas, p), linhas,
      "Os gráficos por complexo usam os pontos associados. O detalhamento mantém todos os pontos do recorte e identifica as pendências.")
  })

  porto_comparacao <- shiny::reactive(comparar(somar_categorias(porto_filtrado(), "porto_nome", "tu")))

  porto_mapa_comparacao <- shiny::reactive({
    d <- porto_filtrado()
    d <- d[nzchar(d$complexo_id), , drop = FALSE]
    comparar(somar_categorias(d, "complexo_nome", "tu"))
  })

  antaq_recorte <- shiny::reactive({
    d <- if (produto_selecionado()) {
      filtrar_porto_multi(antaq_produtos_resultados()$dados, "produto_id", input$porto_produto)
    } else {
      antaq_resultados()$dados
    }
    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("complexo_nome", "porto_complexo"))) {
      d <- filtrar_porto_multi(d, par[1], input[[par[2]]])
    }
    filtrar_porto_multi(d, "perfil", input$porto_perfil)
  })

  antaq_comparacao <- shiny::reactive({
    a <- antaq_resultados()
    comparar_portos_antaq(antaq_recorte(), a$pontos, portos_associados(), selecionados(), cadastro())
  })
  antaq_resumo <- shiny::reactive(resumir_portos_antaq(antaq_comparacao(), selecionados(), cadastro()))
  antaq_exibicao <- shiny::reactive({
    r <- antaq_resumo()
    r$sem_comparacao <- !r$n_comuns && length(selecionados()) > 0 && nrow(antaq_recorte()) > 0
    if (r$sem_comparacao) {
      observado <- antaq_recorte()
      observado$cenario_id <- rep("antaq_observado", nrow(observado))
      r$grafico <- comparar_resultados(somar_categorias(observado, "complexo_nome", "tu"),
        c("antaq_observado", selecionados()), "antaq_observado", r$cadastro)
    }
    r
  })

  ranking_complexos_portos <- shiny::reactive({
    base <- input$porto_ranking_base
    if (is.null(base) || !nzchar(base)) base <- "antaq_observado"

    if (identical(base, "antaq_observado")) {
      d <- antaq_exibicao()$grafico
      d <- d[d$cenario_id == "antaq_observado", c("categoria", "valor"), drop = FALSE]
      criterio <- "valor"
    } else {
      d <- porto_comparacao()

      if (identical(base, "diferenca_referencia")) {
        if (identical(input$porto_analise, "antaq")) {
          a <- antaq_exibicao()$grafico
          a <- a[a$cenario_id != "antaq_observado", c("categoria", "diferenca"), drop = FALSE]

          if (nrow(a)) {
            a$valor <- abs(a$diferenca)
            d <- aggregate(valor ~ categoria, a, function(x) {
              x <- x[is.finite(x)]
              if (length(x)) max(x) else NA_real_
            })
          } else {
            d <- data.frame(categoria = character(), valor = numeric())
          }
        } else {
          d <- d[d$cenario_id != referencia(), c("categoria", "diferenca"), drop = FALSE]
          if (!nrow(d)) {
            d <- porto_comparacao()[, c("categoria", "diferenca"), drop = FALSE]
          }

          if (nrow(d)) {
            d$valor <- abs(d$diferenca)
            d <- aggregate(valor ~ categoria, d, function(x) {
              x <- x[is.finite(x)]
              if (length(x)) max(x) else NA_real_
            })
          } else {
            d <- data.frame(categoria = character(), valor = numeric())
          }
        }

        criterio <- "valor"
      } else {
        d <- d[d$cenario_id == base, c("categoria", "valor"), drop = FALSE]
        criterio <- "valor"
      }
    }

    if (!nrow(d)) return(character())

    categorias_todas <- unique(as.character(d$categoria))
    valores <- tapply(d[[criterio]], as.character(d$categoria), function(x) {
      x <- x[is.finite(x)]
      if (length(x)) max(x) else -Inf
    })

    ordem <- names(sort(valores, decreasing = TRUE))
    ordem <- c(ordem, setdiff(categorias_todas, ordem))
    ordem <- unique(ordem)

    limite <- porto_ranking_limite()
    if (is.finite(limite)) ordem <- head(ordem, limite)
    ordem
  })

  porto_ranking_texto <- shiny::reactive({
    n <- input$porto_ranking_n
    qtd <- if (is.null(n) || identical(n, "Todos")) {
      if (identical(input$porto_analise, "antaq")) "Todos os complexos" else "Todos os portos"
    } else {
      paste0("Top ", n, if (identical(input$porto_analise, "antaq")) " complexos" else " portos")
    }
    paste0(qtd, " por ", porto_ranking_nome_base(), ".")
  })

  output$portos_ranking_leitura <- shiny::renderUI({
    div(class = "insight",
      strong("Leitura do ranking: "),
      porto_ranking_texto(),
      " Os volumes exibidos continuam sendo os valores de cada versão selecionada.")
  })

  output$antaq_ranking_leitura <- shiny::renderUI({
    complemento <- if (identical(input$porto_ranking_base, "diferenca_referencia")) {
      " Os complexos são selecionados pela maior diferença absoluta entre os cenários escolhidos e a ANTAQ 2023. As barras continuam mostrando os volumes de cada versão."
    } else {
      " ANTAQ 2023 e os cenários do modelo são comparados nos mesmos complexos."
    }

    div(class = "insight",
      strong("Leitura do ranking: "),
      porto_ranking_texto(),
      complemento)
  })

  altura_ranking_portos <- shiny::reactive({
    n <- length(ranking_complexos_portos())
    max(560L, min(1600L, 150L + 34L * max(1L, n)))
  })

  output$portos_plot_container <- shiny::renderUI(
    saida_grafico_pnl("portos_plot", height = paste0(altura_ranking_portos(), "px"))
  )
  output$antaq_plot_container <- shiny::renderUI(
    saida_grafico_pnl("antaq_plot", height = paste0(max(620L, altura_ranking_portos()), "px"))
  )
  output$antaq_diferenca_plot_container <- shiny::renderUI(
    saida_grafico_pnl("antaq_diferenca_plot", height = paste0(max(620L, altura_ranking_portos()), "px"))
  )

  grafico_portos_ranking <- function(d, cadastro_grafico, ids, altura, interativo = TRUE) {
    categorias <- ranking_complexos_portos()

    shiny::validate(
      shiny::need(length(categorias) > 0, "Nenhum complexo disponível para este ranking."),
      shiny::need(any(is.finite(d$valor)), "Nenhum dado disponível neste recorte.")
    )

    d <- d[d$categoria %in% categorias & is.finite(d$valor), , drop = FALSE]
    categorias <- categorias[categorias %in% as.character(d$categoria)]

    shiny::validate(
      shiny::need(length(categorias) > 0 && nrow(d) > 0,
                  "Os complexos do ranking não têm dados disponíveis neste recorte.")
    )

    d$categoria <- factor(as.character(d$categoria), levels = rev(categorias))
    d$cenario_id <- factor(as.character(d$cenario_id), levels = rev(ids))

    paleta <- setNames(cadastro_grafico$cor, cadastro_grafico$cenario_id)
    rotulos <- setNames(cadastro_grafico$nome, cadastro_grafico$cenario_id)

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = categoria,
        y = valor / 1e6,
        fill = cenario_id,
        text = tooltip
      )
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        width = .65
      ) +
      ggplot2::scale_fill_manual(
        values = paleta,
        breaks = ids,
        labels = rotulos[ids]
      ) +
      ggplot2::coord_flip() +
      ggplot2::scale_x_discrete(labels = function(x)
        vapply(x, function(y) paste(strwrap(y, 34), collapse = "\n"), character(1))) +
      ggplot2::labs(x = NULL, y = "Milhões de toneladas") +
      tema_pnl()

    if (!interativo) return(p)
    pnl_ggplotly(p, cadastro_grafico, altura = altura, filename = "ranking_complexos_portuarios")
  }

  porto_visual <- shiny::reactive(preparar_portos_visuais(porto_mapa_comparacao(), localizacao_complexos()$dados,
    cadastro(), referencia(), porto_contexto(), "Portos associados exibidos no ponto de referência do complexo"))

  porto_grafico_visual <- shiny::reactive({
    d <- porto_comparacao()
    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    d$tooltip <- vapply(seq_len(nrow(d)), function(i) {
      valor <- if (is.finite(d$valor[i])) paste0(num(d$valor[i], 2), " t · ", num(d$valor[i] / 1e6, 2), " mi t") else "Sem dado"
      paste0("<b>", esc(d$categoria[i]), "</b><br>", esc(d$cenario[i]), "<br><b>Volume: ", valor, "</b>")
    }, character(1))
    d
  })

  antaq_visual <- shiny::reactive({
    r <- antaq_exibicao()
    escopo <- if (r$sem_comparacao) "Total observado filtrado · comparação com o modelo indisponível" else "Movimentação na cobertura comum das versões selecionadas"
    preparar_portos_visuais(r$grafico, localizacao_complexos()$dados, r$cadastro,
      "antaq_observado", porto_contexto(), escopo, if (r$sem_comparacao) NULL else r$tabela)
  })

  output$porto_localizacao_status <- shiny::renderUI({
    problemas <- c(localizacao_complexos()$problemas, fundo_mapa_resultado()$problemas)
    nomes <- unique(c(porto_filtrado()$complexo_nome, antaq_recorte()$complexo_nome))
    faltam <- setdiff(nomes, localizacao_complexos()$dados$complexo_nome)
    if (!length(problemas) && !length(faltam)) return(NULL)
    div(class = "insight", lapply(problemas, shiny::p), if (length(faltam)) paste("Complexos sem localização no mapa:", paste(faltam, collapse = ", "), ". Os volumes continuam nas tabelas."))
  })

  titulo_mapa <- function(id) {
    if (!nzchar(id)) return(div(class = "map-title", "Selecione outra versão no início"))
    nome <- if (id == "antaq_observado") "ANTAQ 2023" else nome_cenario(id)
    cor <- if (id == "antaq_observado") "#475569" else cadastro()$cor[match(id, cadastro()$cenario_id)]
    div(class = "map-title", span(class = "chip-dot", style = paste0("background:", cor)), strong(nome))
  }
  output$porto_titulo_1 <- shiny::renderUI(titulo_mapa(par_mapas()[1]))
  output$porto_titulo_2 <- shiny::renderUI(titulo_mapa(par_mapas()[2]))
  output$antaq_titulo_1 <- shiny::renderUI(titulo_mapa("antaq_observado"))
  output$antaq_titulo_2 <- shiny::renderUI(titulo_mapa(par_mapas()[1]))
  output$antaq_titulo_3 <- shiny::renderUI(titulo_mapa(par_mapas()[2]))
  output$porto_mapa_legenda <- shiny::renderUI(legenda_bolinhas(maximo_mapa_portos(porto_visual(), par_mapas())))
  output$antaq_mapa_legenda <- shiny::renderUI(legenda_bolinhas(maximo_mapa_portos(antaq_visual(), c("antaq_observado", par_mapas()))))

  desenhar_mapa <- function(antaq, posicao) {
    estado <- fundo_mapa_resultado()
    shiny::validate(shiny::need(!length(estado$problemas), paste(estado$problemas, collapse = " · ")))
    ids <- if (antaq) c("antaq_observado", par_mapas()) else par_mapas()
    id <- ids[posicao]
    if (!length(selecionados())) {
      return(mapa_portuario(data.frame(cenario_id = character(), latitude = numeric(), longitude = numeric()),
        "", "#929BD3", 0, fundo_mapa(), if (antaq) "antaq" else "modelo", "Selecione cenários na página inicial"))
    }
    d <- if (antaq) antaq_visual() else porto_visual()
    mensagem <- if (!nzchar(id)) "Selecione outra versão na página inicial" else NULL
    if (nzchar(id) && id != "antaq_observado" && !any(is.finite(d$valor[d$cenario_id == id]))) {
      mensagem <- if (produto_selecionado() && id %in% names(portos_produtos_resultados()$problemas)) {
        "Sem volume por produto nesta versão"
      } else {
        "Sem volume disponível neste recorte"
      }
    }
    cor <- if (id == "antaq_observado") "#475569" else texto(cadastro()$cor[match(id, cadastro()$cenario_id)], "#929BD3")
    mapa_portuario(d, id, cor, maximo_mapa_portos(d, ids), fundo_mapa(), if (antaq) "antaq" else "modelo", mensagem)
  }

  if (plotly_disponivel) {
    output$porto_mapa_1 <- plotly::renderPlotly(desenhar_mapa(FALSE, 1))
    output$porto_mapa_2 <- plotly::renderPlotly(desenhar_mapa(FALSE, 2))
    output$antaq_mapa_1 <- plotly::renderPlotly(desenhar_mapa(TRUE, 1))
    output$antaq_mapa_2 <- plotly::renderPlotly(desenhar_mapa(TRUE, 2))
    output$antaq_mapa_3 <- plotly::renderPlotly(desenhar_mapa(TRUE, 3))
  }

  output$antaq_disponibilidade <- shiny::renderUI({
    p <- antaq_resultados()$problemas
    if (length(p)) div(class = "insight", paste(p, collapse = " · ")) else NULL
  })

  output$antaq_cobertura <- shiny::renderUI({
    ids <- selecionados()
    if (!length(ids)) return(div(class = "insight", "Selecione ao menos um cenário no início."))
    r <- antaq_exibicao()
    anos <- texto(cadastro()$ano_matriz[match(ids, cadastro()$cenario_id)], "Não informado")
    periodo <- if (any(anos == "Não informado")) {
      "Informe o ano da matriz no cadastro dos cenários para interpretar a comparação temporal."
    } else {
      paste("Anos das matrizes:", paste(paste(nome_cenario(ids), anos, sep = " · "), collapse = "; "))
    }
    div(class = "insight",
      strong(paste0(r$n_comuns, " de ", r$n_total, " combinações de origem, perfil e sentido presentes em todas as versões selecionadas. ")),
      if (r$sem_comparacao) {
        "Mapa e gráfico mostram somente o total observado filtrado da ANTAQ. Os volumes e as diferenças do modelo ficam indisponíveis. "
      } else {
        "Mapas, gráfico e cartões somam essas combinações por complexo. A tabela mostra também o total observado e a cobertura comparável de cada complexo. "
      },
      periodo, " A referência observada é ANTAQ 2023.")
  })

  output$antaq_metricas <- shiny::renderUI({
    if (!length(selecionados())) return(NULL)
    r <- antaq_exibicao()
    ids <- c("antaq_observado", selecionados())
    volume_observado <- if (r$sem_comparacao) sum(antaq_recorte()$tu) else sum(r$observado$observado)
    div(class = "metric-grid", lapply(ids, function(id) {
      volume <- if (id == "antaq_observado") volume_observado else sum(r$comum$simulado[r$comum$cenario_id == id])
      div(class = paste("metric", if (id == cenario_referencia_padrao) "blue" else if (id == "antaq_observado") "observado" else "primary"),
        div(class = "label-text", if (id == "antaq_observado") "ANTAQ 2023" else nome_cenario(id)),
        div(class = "value", if (r$n_comuns || (r$sem_comparacao && id == "antaq_observado")) paste(num(volume / 1e6, 2), "mi t") else "Sem pares comparáveis"),
        div(class = "detail", if (r$sem_comparacao) "Total observado · modelo indisponível" else "Soma dos complexos na cobertura comum"))
    }))
  })

  desenhar_antaq_grafico <- function(interativo) {
    r <- antaq_exibicao()
    shiny::validate(shiny::need(r$n_comuns > 0 || r$sem_comparacao,
      "Não há pares presentes em todas as versões neste recorte. Confira a tabela de correspondências."))
    grafico_portos_ranking(
      antaq_visual(),
      r$cadastro,
      c("antaq_observado", selecionados()),
      max(620L, altura_ranking_portos()),
      interativo = interativo
    )
  }
  output$antaq_plot <- if (plotly_disponivel) plotly::renderPlotly(desenhar_antaq_grafico(TRUE)) else shiny::renderPlot(desenhar_antaq_grafico(FALSE))

  antaq_diferencas_visual <- shiny::reactive({
    r <- antaq_exibicao()

    shiny::validate(
      shiny::need(!isTRUE(r$sem_comparacao),
        "A diferença percentual exige pares comparáveis entre a ANTAQ 2023 e os cenários selecionados.")
    )

    categorias <- ranking_complexos_portos()
    ids <- selecionados()
    d <- r$grafico

    shiny::validate(
      shiny::need(length(ids) > 0, "Selecione ao menos um cenário no início."),
      shiny::need("variacao_pct" %in% names(d), "A variação percentual não está disponível para este recorte.")
    )

    d <- d[
      as.character(d$cenario_id) %in% ids &
        as.character(d$categoria) %in% categorias &
        is.finite(d$variacao_pct),
      , drop = FALSE
    ]

    shiny::validate(
      shiny::need(nrow(d) > 0, "Não há diferenças percentuais calculáveis neste recorte.")
    )

    categorias <- categorias[categorias %in% as.character(d$categoria)]
    d$categoria <- factor(as.character(d$categoria), levels = rev(categorias))
    d$cenario_id <- factor(as.character(d$cenario_id), levels = rev(ids))

    nomes_ids <- nome_cenario(ids)
    nomes_cenarios <- setNames(nomes_ids, ids)
    d$cenario_rotulo <- unname(nomes_cenarios[as.character(d$cenario_id)])
    sem_rot <- is.na(d$cenario_rotulo) | !nzchar(d$cenario_rotulo)
    d$cenario_rotulo[sem_rot] <- as.character(d$cenario_id)[sem_rot]

    d$rotulo_pct <- paste0(
      ifelse(d$variacao_pct > 0, "+", ""),
      format(round(d$variacao_pct, 1), decimal.mark = ",", trim = TRUE, nsmall = 1),
      "%"
    )

    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    sinal_mt <- ifelse(d$diferenca > 0, "+", "")
    d$tooltip_diferenca <- paste0(
      "<b>", esc(d$categoria), "</b>",
      "<br>Cenário: ", esc(d$cenario_rotulo),
      "<br>ANTAQ 2023: ", num(d$valor_referencia / 1e6, 2), " mi t",
      "<br>Modelo: ", num(d$valor / 1e6, 2), " mi t",
      "<br>Diferença: ", sinal_mt, num(d$diferenca / 1e6, 2), " mi t",
      "<br>Diferença relativa: ", esc(d$rotulo_pct)
    )

    d
  })

  grafico_antaq_diferencas <- function(interativo = TRUE) {
    d <- antaq_diferencas_visual()
    ids <- selecionados()
    cad <- cadastro()

    paleta <- setNames(cad$cor, cad$cenario_id)
    rotulos <- setNames(cad$nome, cad$cenario_id)

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = categoria,
        y = variacao_pct,
        fill = cenario_id,
        text = tooltip_diferenca
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = .55,
        colour = "#64748B"
      ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        width = .65
      ) +
      ggplot2::geom_text(
        ggplot2::aes(
          label = rotulo_pct,
          hjust = ifelse(variacao_pct >= 0, -0.12, 1.12)
        ),
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        size = 3.2,
        show.legend = FALSE
      ) +
      ggplot2::scale_fill_manual(
        values = paleta,
        breaks = ids,
        labels = rotulos[ids]
      ) +
      ggplot2::scale_y_continuous(
        labels = function(x) paste0(format(x, decimal.mark = ",", trim = TRUE), "%"),
        expand = ggplot2::expansion(mult = c(.18, .18))
      ) +
      ggplot2::coord_flip(clip = "off") +
      ggplot2::scale_x_discrete(labels = function(x)
        vapply(x, function(y) paste(strwrap(y, 34), collapse = "\n"), character(1))) +
      ggplot2::labs(x = NULL, y = "Diferença em relação à ANTAQ 2023 (%)") +
      tema_pnl() +
      ggplot2::theme(plot.margin = ggplot2::margin(8, 38, 8, 38))

    if (!interativo) return(p)
    pnl_ggplotly(p, cad, altura = max(620L, altura_ranking_portos()), filename = "diferenca_percentual_antaq")
  }

  output$antaq_diferenca_plot <- if (plotly_disponivel) {
    plotly::renderPlotly(grafico_antaq_diferencas(TRUE))
  } else {
    shiny::renderPlot(grafico_antaq_diferencas(FALSE))
  }

  output$antaq_tabela <- DT::renderDT(dt_pnl(antaq_resumo()$tabela))
  output$antaq_pontos_tabela <- DT::renderDT(dt_pnl(tabela_portos_antaq(antaq_comparacao())))
  output$antaq_auditoria <- DT::renderDT({
    d <- antaq_resultados()$auditoria
    dt_pnl(data.frame(Cobertura = d$motivo, `Registros de origem` = d$linhas,
      `Volume (t)` = round(as.numeric(d$tu), 2), check.names = FALSE), simples = TRUE)
  })

  output$porto_metricas <- shiny::renderUI({
    ids <- selecionados()
    if (!length(ids)) return(NULL)
    d <- porto_filtrado()
    div(class = "metric-grid", lapply(ids, function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      div(class = paste("metric", if (id == cenario_referencia_padrao) "blue" else "primary"),
        div(class = "label-text", nome_cenario(id)),
        div(class = "value", if (nrow(z)) paste(num(sum(z$tu) / 1e6, 2), "mi t") else "Sem registros"),
        div(class = "detail", if (nrow(z)) paste(length(unique(z$porto_nome[z$tu > 0])), "portos com fluxo no recorte") else "Neste recorte"))
    }))
  })

  desenhar_portos_grafico <- function(interativo) {
    shiny::validate(shiny::need(nrow(porto_filtrado()) > 0,
      if (produto_selecionado()) "As versões selecionadas ainda não têm volume portuário por este produto." else "Nenhum dado disponível neste recorte."))
    grafico_portos_ranking(
      porto_grafico_visual(),
      cadastro(),
      selecionados(),
      altura_ranking_portos(),
      interativo = interativo
    )
  }
  output$portos_plot <- if (plotly_disponivel) plotly::renderPlotly(desenhar_portos_grafico(TRUE)) else shiny::renderPlot(desenhar_portos_grafico(FALSE))

  output$portos_comparacao <- DT::renderDT({
    d <- tabela_comparativa(porto_comparacao())
    names(d)[1] <- "Porto município"
    dt_pnl(d)
  })

  output$portos_tabela <- DT::renderDT({
    d <- porto_recorte()
    d$cenario <- nome_cenario(d$cenario_id)
    ordem <- order(match(d$cenario_id, selecionados()), -d$tu)
    d <- d[ordem, , drop = FALSE]
    dt_pnl(data.frame(
      Cenário = d$cenario, Complexo = d$complexo_nome, `Porto no modelo` = d$porto_nome, UF = d$uf,
      `UF na prévia` = d$uf_original, `Município na origem` = d$municipio_modelo, Perfil = d$perfil, Sentido = d$sentido,
      Produto = if ("produto" %in% names(d)) d$produto else rep("Todos (total por grupo)", nrow(d)),
      `Volume (t)` = round(as.numeric(d$tu), 2), Associação = d$status_associacao, Fonte = d$fonte_associacao,
      NO = d$no, FROMNODENO = d$fromno, TONODENO = d$tono, check.names = FALSE
    ))
  })
}

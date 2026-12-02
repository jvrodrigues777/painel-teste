registrar_inicio <- function(input, output, session, autenticado, selecionados,
                             referencia, cadastro, revisao, tku_geral,
                             custos_estado, nome_cenario, pasta, pasta_cenarios) {
  disponibilidade <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "inicio"))
    revisao()
    status_cenarios(cadastro(), pasta_cenarios)
  })

  output$cadastro_tabela <- DT::renderDT({
    # cobertura-cenarios-v1: matriz e fatores da aba Cenarios do Excel.
    revisao()
    z <- compor_cobertura_cenarios(disponibilidade(), cadastro(), pasta)
    tabela_cobertura_cenarios(z)
  }, server = FALSE)

  output$resumo_inicio <- shiny::renderUI({
    ids <- selecionados()
    div(class = "inicio-stats",
      div(strong(nrow(cadastro())), span("cenários cadastrados")),
      div(strong(length(ids)), span("versões selecionadas")),
      div(strong(if (length(ids)) nome_cenario(referencia()) else "—"), span("referência das diferenças")))
  })

  output$inicio_referencia <- shiny::renderUI({
    ids <- selecionados()
    valor <- if (length(ids)) nome_cenario(referencia()) else "—"
    div(class = "ref-value", valor)
  })

  output$descritivos <- shiny::renderUI({
    ids <- selecionados()
    if (!length(ids)) return(p("Selecione uma ou mais versões para visualizar seus perfis."))

    limpar_home <- function(x) {
      x <- texto(x, "")
      ruim <- !nzchar(trimws(x)) |
        grepl("a completar|detalhamento a completar|hipóteses de custos|descrição a completar",
          x, ignore.case = TRUE)
      x[ruim] <- ""
      x
    }

    atributo_home <- function(rotulo, valor, icone) {
      valor <- limpar_home(valor)
      if (!nzchar(valor)) return(NULL)
      div(class = "home-version-attribute",
        span(class = "home-version-attribute-icon", icon(icone)),
        div(
          span(class = "home-version-attribute-label", rotulo),
          span(class = "home-version-attribute-value", valor)
        )
      )
    }

    div(class = "home-version-grid", lapply(ids, function(id) {
      d <- cadastro()[cadastro()$cenario_id == id, , drop = FALSE]
      desc <- limpar_home(d$descricao)

      atributos <- if (id == cenario_referencia_padrao) {
        tagList(
          atributo_home("Papel", "Referência das comparações", "bullseye"),
          atributo_home("Uso", "Indicadores e rede de referência", "layer-group")
        )
      } else {
        tagList(
          if ("empreendimentos" %in% names(d)) atributo_home("Empreendimentos", d$empreendimentos, "route"),
          if ("ajustes_rede" %in% names(d)) atributo_home("Rede", d$ajustes_rede, "project-diagram"),
          if ("matriz" %in% names(d)) atributo_home("Matriz", d$matriz, "table"),
          if ("custos" %in% names(d)) atributo_home("Custos", d$custos, "coins")
        )
      }

      div(class = "home-version-card",
        style = paste0("--scenario-color:", d$cor, ";"),
        div(class = "home-version-accent"),
        div(class = "home-version-head",
          div(
            div(class = "home-version-kicker",
              if (id == referencia()) "CENÁRIO DE REFERÊNCIA" else "CENÁRIO COMPARATIVO"),
            h4(d$nome)
          ),
          span(class = "home-version-status",
            if (id == referencia()) "Referência" else "Comparação")
        ),
        if (nzchar(desc)) p(class = "home-version-desc", desc),
        div(class = "home-version-attributes", atributos),
        if ("ano_matriz" %in% names(d) && nzchar(limpar_home(d$ano_matriz)))
          div(class = "home-version-footer", icon("calendar-alt"),
            paste("Matriz", limpar_home(d$ano_matriz)))
      )
    }))
  })

  # Compartilha a leitura executiva entre os cards e o resumo rápido da Home.
  resumo_executivo <- shiny::reactive({
    erros <- character()
    tku <- tryCatch(tku_geral(), error = function(e) {
      erros <<- c(erros, paste("TKU:", conditionMessage(e)))
      data.frame()
    })
    custo <- tryCatch(custos_estado$resultados()$geral, error = function(e) {
      erros <<- c(erros, paste("Custos:", conditionMessage(e)))
      data.frame()
    })
    list(tku = tku, custo = custo, erros = erros)
  })

  output$inicio_resultados <- shiny::renderUI({
    ids <- selecionados()
    if (!length(ids)) return(NULL)

    res <- resumo_executivo()
    tku <- res$tku
    custo <- res$custo

    nome <- function(id) nome_cenario(id)
    cor <- function(id) cadastro()$cor[match(id, cadastro()$cenario_id)]

    valores_tku <- setNames(rep(NA_real_, length(ids)), ids)
    valores_custo <- setNames(rep(NA_real_, length(ids)), ids)
    valores_unit <- setNames(rep(NA_real_, length(ids)), ids)

    for (id in ids) {
      zt <- tku[tku$cenario_id == id, , drop = FALSE]
      if (nrow(zt) && is.finite(zt$valor[1])) valores_tku[id] <- zt$valor[1]

      zc <- custo[custo$cenario_id == id, , drop = FALSE]
      if (nrow(zc)) {
        if (is.finite(zc$custo[1])) valores_custo[id] <- zc$custo[1]
        if (is.finite(zc$custo_por_tku[1])) valores_unit[id] <- zc$custo_por_tku[1]
      }
    }

    ref <- referencia()
    ref_tku <- valores_tku[ref]
    ref_custo <- valores_custo[ref]
    ref_unit <- valores_unit[ref]

    pct <- function(v, base) {
      if (!is.finite(v) || !is.finite(base) || base == 0) return("—")
      x <- 100 * (v / base - 1)
      paste0(if (x > 0) "+" else "", num(x, 1), "%")
    }

    fmt_tku <- function(x) if (is.finite(x)) paste0(num(x / 1e12, 3), " tri") else "—"
    fmt_custo <- function(x) if (is.finite(x)) paste0("R$ ", num(x / 1e9, 1), " bi") else "—"
    fmt_unit <- function(x) if (is.finite(x)) paste0("R$ ", num(x, 4), "/TKU") else "—"

    linha <- function(id, principal, variacao) {
      div(class = paste("home-ranking-row", if (id == ref) "reference" else ""),
        div(class = "home-ranking-name",
          span(class = "home-ranking-dot", style = paste0("background:", cor(id))),
          span(nome(id))
        ),
        div(class = "home-ranking-numbers",
          strong(principal),
          tags$small(if (id == ref) "Referência" else variacao)
        )
      )
    }

    ids_tku <- ids[is.finite(valores_tku[ids])]
    ids_custo <- ids[is.finite(valores_custo[ids])]
    ids_unit <- ids[is.finite(valores_unit[ids])]

    maior_tku <- if (length(ids_tku)) ids_tku[which.max(valores_tku[ids_tku])] else NA_character_
    menor_custo <- if (length(ids_custo)) ids_custo[which.min(valores_custo[ids_custo])] else NA_character_
    menor_unit <- if (length(ids_unit)) ids_unit[which.min(valores_unit[ids_unit])] else NA_character_

    card <- function(classe, icone, titulo, destaque, linhas) {
      div(class = paste("home-comparison-card", classe),
        div(class = "home-comparison-card-head",
          span(class = "home-comparison-icon", icon(icone)),
          div(
            div(class = "home-comparison-label", titulo),
            div(class = "home-comparison-highlight", destaque)
          )
        ),
        div(class = "home-ranking-list", linhas)
      )
    }

    div(class = "home-executive-results",
      if (length(res$erros)) div(class = "insight", strong("Aviso ao carregar indicadores: "),
        paste(res$erros, collapse = " · ")),
      div(class = "home-section-head split",
        div(
          h3("Indicadores comparativos"),
          p("Resultados das versões selecionadas em uma única leitura.")
        ),
        span(class = "home-reference-chip", icon("bullseye"),
          paste("Referência:", nome(ref)))
      ),
      div(class = "home-comparison-grid",
        card("tku", "chart-line", "Trabalho de transporte",
          if (!is.na(maior_tku)) paste("Maior TKU ·", nome(maior_tku)) else "TKU total",
          lapply(ids, function(id)
            linha(id, fmt_tku(valores_tku[id]), pct(valores_tku[id], ref_tku)))),
        card("cost", "coins", "Custo total",
          if (!is.na(menor_custo)) paste("Menor custo ·", nome(menor_custo)) else "Custo total",
          lapply(ids, function(id)
            linha(id, fmt_custo(valores_custo[id]), pct(valores_custo[id], ref_custo)))),
        card("unit", "tachometer-alt", "Custo unitário",
          if (!is.na(menor_unit)) paste("Menor R$/TKU ·", nome(menor_unit)) else "Custo por TKU",
          lapply(ids, function(id)
            linha(id, fmt_unit(valores_unit[id]), pct(valores_unit[id], ref_unit))))
      )
    )
  })

  output$inicio_leitura <- shiny::renderUI({
    ids <- selecionados()
    if (!length(ids)) return(p("Selecione ao menos um cenário."))

    res <- resumo_executivo()
    tku <- res$tku
    custo <- res$custo

    item <- function(icone, titulo, texto_item) {
      div(class = "home-insight-item",
        span(class = "home-insight-icon", icon(icone)),
        div(strong(titulo), span(texto_item))
      )
    }

    itens <- list(
      item("bullseye", "Referência da comparação", nome_cenario(referencia()))
    )

    zt <- tku[tku$cenario_id %in% ids & is.finite(tku$valor), , drop = FALSE]
    if (nrow(zt)) {
      id <- zt$cenario_id[which.max(zt$valor)]
      itens[[length(itens) + 1L]] <- item("chart-line", "Maior trabalho de transporte",
        paste0(nome_cenario(id), " · ", num(max(zt$valor) / 1e12, 3), " tri TKU"))
    }

    if (nrow(custo) && all(c("cenario_id", "custo_por_tku") %in% names(custo))) {
      zc <- custo[custo$cenario_id %in% ids & is.finite(custo$custo_por_tku), , drop = FALSE]
      if (nrow(zc)) {
        id <- zc$cenario_id[which.min(zc$custo_por_tku)]
        itens[[length(itens) + 1L]] <- item("tachometer-alt", "Menor custo unitário",
          paste0(nome_cenario(id), " · R$ ", num(min(zc$custo_por_tku), 4), "/TKU"))
      }
    }

    div(class = "home-insight-grid", itens)
  })
}

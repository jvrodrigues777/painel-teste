registrar_metodo <- function(input, output, session, autenticado, selecionados,
                             revisao, nome_cenario, pasta_cenarios) {
  auditoria_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "metodo"))
    revisao()
    carregar_resultados(selecionados(), "auditoria_tku", pasta_cenarios)
  })

  pendencias_resultados <- shiny::reactive({
    shiny::req(isTRUE(autenticado()), identical(input$pagina, "metodo"))
    revisao()
    carregar_resultados(selecionados(), "ferrovias_pendencias", pasta_cenarios)
  })

  output$auditoria_tabela <- DT::renderDT({
    d <- auditoria_resultados()$dados
    d <- d[order(match(d$cenario_id, selecionados())), , drop = FALSE]
    r <- data.frame(
      Cenário = nome_cenario(d$cenario_id),
      `Links no arquivo` = d$n_links_arquivo,
      `Links considerados` = d$n_links_considerados,
      `Links descartados` = d$n_links_descartados,
      `TKU total` = d$tku_total,
      `Soma por produto` = d$soma_tku_produtos,
      `Soma por grupo` = d$soma_tku_grupos,
      check.names = FALSE
    )
    dt_pnl(r, simples = TRUE)
  })

  output$pendencias_tabela <- DT::renderDT({
    res <- pendencias_resultados()
    d <- res$dados
    ids <- selecionados()
    r <- data.frame(
      Cenário = nome_cenario(ids),
      `Registros com fluxo` = vapply(ids, function(id) {
        if (id %in% names(res$problemas)) return(NA_integer_)
        sum(d$cenario_id == id & d$tu > 0)
      }, integer(1)),
      check.names = FALSE
    )
    dt_pnl(r, simples = TRUE)
  })
}

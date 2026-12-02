# ============================================================
# custos_graficos.R
# Painel PNL 2050
# Gráficos de custos para N cenários.
# ============================================================

custos_fmt <- function(x, casas = 2L) {
  z <- formatC(x, format = "f", digits = casas,
               big.mark = ".", decimal.mark = ",")
  z[!is.finite(x)] <- "—"
  z
}

custos_escala <- function(x) {
  x <- abs(x[is.finite(x)])
  m <- if (length(x)) max(x) else 0

  if (m >= 1e12) return(list(div = 1e12, unidade = "R$ trilhões"))
  if (m >= 1e9)  return(list(div = 1e9, unidade = "R$ bilhões"))
  if (m >= 1e6)  return(list(div = 1e6, unidade = "R$ milhões"))
  list(div = 1, unidade = "R$")
}

grafico_custos_cenarios <- function(
    d, cadastro, ids,
    valor = "custo",
    categoria = "categoria",
    ylab = NULL,
    maximo = NULL,
    interativo = FALSE,
    altura = 400L,
    filename = "custos_pnl"
) {
  shiny::validate(
    shiny::need(nrow(d) > 0, "Sem dados de custos neste recorte.")
  )

  d <- d[d$cenario_id %in% ids, , drop = FALSE]

  shiny::validate(
    shiny::need(nrow(d) > 0, "Sem dados de custos neste recorte.")
  )

  if (identical(valor, "custo")) {
    esc <- custos_escala(d[[valor]])
    d$valor_plot <- d[[valor]] / esc$div
    if (is.null(ylab)) ylab <- esc$unidade
  } else {
    d$valor_plot <- d[[valor]]
    if (is.null(ylab)) ylab <- "R$/TKU"
  }

  if (!is.null(maximo) &&
      length(unique(d[[categoria]])) > maximo) {
    cats <- unique(d[[categoria]])

    peso <- vapply(cats, function(cat) {
      z <- d$diferenca_custo[d[[categoria]] == cat]
      z <- abs(z[is.finite(z)])
      if (length(z)) max(z) else 0
    }, numeric(1))

    cats <- cats[order(peso, decreasing = TRUE)]
    cats <- head(cats, maximo)
    d <- d[d[[categoria]] %in% cats, , drop = FALSE]
  }

  nomes <- setNames(cadastro$nome, cadastro$cenario_id)
  cores <- setNames(cadastro$cor, cadastro$cenario_id)

  d$cenario_nome <- unname(nomes[d$cenario_id])
  d$cenario_nome <- factor(
    d$cenario_nome,
    levels = unname(nomes[ids])
  )

  if (isTRUE(interativo)) {
    esc_html <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    d$tooltip <- if (identical(valor, "custo")) {
      paste0(
        "<b>", esc_html(d[[categoria]]), "</b><br>",
        esc_html(d$cenario_nome), "<br>",
        "<b>", esc_html(ylab), ": ", custos_fmt(d$valor_plot, 2), "</b><br>",
        "Custo/TKU: R$ ", custos_fmt(d$custo_por_tku, 4), "<br>",
        "Variação custo: ", custos_fmt(d$variacao_custo_pct, 1), "%"
      )
    } else {
      paste0(
        "<b>", esc_html(d[[categoria]]), "</b><br>",
        esc_html(d$cenario_nome), "<br>",
        "<b>Custo/TKU: R$ ", custos_fmt(d$valor_plot, 4), "</b><br>",
        "Variação: ", custos_fmt(d$variacao_custo_por_tku_pct, 1), "%"
      )
    }
    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = .data[[categoria]],
        y = valor_plot,
        fill = cenario_nome,
        text = tooltip
      )
    )
  } else {
    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = .data[[categoria]],
        y = valor_plot,
        fill = cenario_nome
      )
    )
  }

  p <- p +
    ggplot2::geom_col(
      position = ggplot2::position_dodge(width = .76),
      width = .68
    ) +
    ggplot2::scale_fill_manual(
      values = unname(cores[ids]),
      drop = FALSE
    ) +
    ggplot2::labs(
      x = NULL,
      y = ylab,
      fill = NULL
    ) +
    tema_pnl() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 35,
        hjust = 1
      )
    )

  if (isTRUE(interativo)) {
    return(pnl_ggplotly(
      p, cadastro,
      altura = altura,
      filename = filename,
      legend_y = -0.22,
      traceorder = "normal"
    ))
  }
  p
}

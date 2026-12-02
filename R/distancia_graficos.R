distancia_num <- function(x, casas = 2L) {
  z <- formatC(x, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")
  z[!is.finite(x)] <- "—"
  z
}
distancia_barra <- function(d, cadastro, ids, detalhado = FALSE, maximo = 12L, interativo = FALSE) {
  shiny::validate(shiny::need(nrow(d) && any(is.finite(d$distancia_km)),
    "Não há comprimento médio disponível neste recorte. Confira a cobertura dos carregamentos."))
  categorias <- unique(d$categoria)
  if (detalhado && length(categorias) > maximo) {
    pesos <- vapply(categorias, function(c) {
      z <- d[d$categoria == c, ]; v <- abs(z$diferenca_km[is.finite(z$diferenca_km)])
      if (length(v)) max(v) else 0
    }, numeric(1))
    if (!any(pesos > 0)) pesos <- vapply(categorias, function(c) {
      z <- d$distancia_km[d$categoria == c & is.finite(d$distancia_km)]
      if (length(z)) max(z) else 0
    }, numeric(1))
    categorias <- categorias[order(pesos, decreasing = TRUE)][seq_len(maximo)]
  }
  d <- d[d$categoria %in% categorias & is.finite(d$distancia_km), , drop = FALSE]
  nomes <- setNames(cadastro$nome, cadastro$cenario_id)
  paleta <- setNames(cadastro$cor, cadastro$cenario_id)
  linha_tku <- if ("tku" %in% names(d) && any(is.finite(d$tku))) {
    paste0("<br>TKU: ", distancia_num(d$tku, 0), " t·km")
  } else ""
  linha_carga <- if ("carregamento_links_t" %in% names(d) && any(is.finite(d$carregamento_links_t))) {
    paste0("<br>Carregamento nos links: ", distancia_num(d$carregamento_links_t), " t")
  } else ""
  d$hover <- paste0(
    d$cenario, "<br>", d$categoria, " · ", d$ano,
    "<br>Modo: ", unname(distancia_modos[d$modo]),
    "<br>Comprimento médio dos links: ", distancia_num(d$distancia_km), " km",
    linha_tku, linha_carga,
    "<br>Diferença: ", distancia_num(d$diferenca_km), " km",
    "<br>Variação: ", distancia_num(d$variacao_pct), "%"
  )
  if (interativo) {
    p <- plotly::plot_ly()
    if (detalhado) {
      for (id in ids) {
        z <- d[d$cenario_id == id, ]
        if (nrow(z)) p <- plotly::add_bars(p, x = z$distancia_km, y = z$categoria, orientation = "h",
          name = nomes[[id]], marker = list(color = paleta[[id]]), text = z$hover, hoverinfo = "text")
      }
      rotulos <- vapply(rev(categorias), function(x) paste(strwrap(x, 32), collapse = "<br>"), character(1))
      p <- plotly::layout(p, barmode = "group", yaxis = list(title = "", categoryorder = "array", categoryarray = rev(categorias),
        tickmode = "array", tickvals = rev(categorias), ticktext = rotulos, automargin = TRUE),
        legend = list(orientation = "h", x = 0, y = -.14))
    } else {
      p <- plotly::add_bars(p, x = d$distancia_km, y = d$cenario, orientation = "h",
        marker = list(color = unname(paleta[d$cenario_id])), text = d$hover, hoverinfo = "text", showlegend = FALSE)
      p <- plotly::layout(p, yaxis = list(title = "", categoryorder = "array", categoryarray = unname(nomes[rev(ids)]), automargin = TRUE))
    }
    p <- plotly::layout(p, xaxis = list(title = "Comprimento médio ponderado (km)", rangemode = "tozero"),
      margin = list(l = if (detalhado) 160 else 125, r = 20, b = 80, t = 15), plot_bgcolor = "white", paper_bgcolor = "white")
    return(plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d"),
      toImageButtonOptions = list(format = "png", filename = "distancia_media_links_PNL2050")))
  }
  d$cenario_id <- factor(d$cenario_id, levels = rev(ids))
  d$categoria <- factor(d$categoria, levels = rev(categorias))
  if (detalhado) {
    p <- ggplot2::ggplot(d, ggplot2::aes(categoria, distancia_km, fill = cenario_id)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .65) +
      ggplot2::scale_x_discrete(labels = function(x) vapply(x, function(v) paste(strwrap(v, 32), collapse = "\n"), character(1)))
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(cenario_id, distancia_km, fill = cenario_id)) +
      ggplot2::geom_col(width = .6, show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = distancia_num(distancia_km)), hjust = -.08, size = 3.5) +
      ggplot2::scale_x_discrete(labels = nomes) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .15)))
  }
  p + ggplot2::coord_flip(clip = "off") + ggplot2::scale_fill_manual(values = paleta, breaks = ids, labels = nomes[ids]) +
    ggplot2::labs(x = NULL, y = "Comprimento médio ponderado (km)") + tema_pnl()
}

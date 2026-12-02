emissoes_num <- function(x, casas = 2L) {
  z <- formatC(x, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")
  z[!is.finite(x)] <- "—"
  z
}

emissoes_valor <- function(x) {
  if (length(x) != 1L || !is.finite(x)) return("Sem total completo")
  if (x >= 1e6) paste(emissoes_num(x / 1e6, 3), "MtCO₂e") else paste(emissoes_num(x), "tCO₂e")
}

emissoes_escala <- function(x) {
  x <- x[is.finite(x)]
  m <- if (length(x)) max(x) else 0
  if (m >= 1e6) list(divisor = 1e6, unidade = "Milhões de tCO₂e") else if (m >= 1e4)
    list(divisor = 1e3, unidade = "Mil tCO₂e") else list(divisor = 1, unidade = "tCO₂e")
}

emissoes_barras <- function(d, cadastro, ids, modal = FALSE, interativo = FALSE) {
  shiny::validate(shiny::need(nrow(d) && any(is.finite(d$emissao_tco2e)), "Sem total completo para desenhar neste recorte. Consulte a cobertura abaixo."))
  ids <- ids[ids %in% d$cenario_id[is.finite(d$emissao_tco2e)]]
  d <- d[is.finite(d$emissao_tco2e), , drop = FALSE]
  nomes <- setNames(cadastro$nome, cadastro$cenario_id)
  paleta <- setNames(cadastro$cor, cadastro$cenario_id)
  escala <- emissoes_escala(d$emissao_tco2e)
  d$valor <- d$emissao_tco2e / escala$divisor
  d$hover <- paste0(d$cenario, if (modal) paste0("<br>", d$categoria) else "", "<br>",
    emissoes_valor_vetor(d$emissao_tco2e), "<br>Diferença: ", emissoes_num(d$diferenca_tco2e),
    " tCO₂e<br>Variação: ", emissoes_num(d$variacao_pct), "%<br>", d$leitura)
  if (interativo) {
    p <- plotly::plot_ly()
    if (modal) {
      for (id in ids) {
        z <- d[d$cenario_id == id, , drop = FALSE]
        p <- plotly::add_bars(p, x = z$categoria, y = z$valor, name = nomes[[id]],
          marker = list(color = paleta[[id]]), text = z$hover, hoverinfo = "text")
      }
      p <- plotly::layout(p, barmode = "group", xaxis = list(title = "", categoryorder = "array", categoryarray = names(emissoes_cores)),
        yaxis = list(title = escala$unidade, rangemode = "tozero"), legend = list(orientation = "h", x = 0, y = -.18),
        margin = list(l = 65, r = 25, b = 110, t = 25), paper_bgcolor = "white", plot_bgcolor = "white")
    } else {
      p <- plotly::add_bars(p, x = d$valor, y = d$cenario, orientation = "h",
        marker = list(color = unname(paleta[d$cenario_id])), text = d$hover, hoverinfo = "text", showlegend = FALSE)
      p <- plotly::layout(p, xaxis = list(title = escala$unidade, rangemode = "tozero"),
        yaxis = list(title = "", categoryorder = "array", categoryarray = unname(nomes[rev(ids)]), automargin = TRUE),
        margin = list(l = 125, r = 30, b = 60, t = 15), paper_bgcolor = "white", plot_bgcolor = "white")
    }
    return(plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d")))
  }
  d$cenario_id <- factor(d$cenario_id, levels = if (modal) ids else rev(ids))
  if (modal) {
    d$categoria <- factor(d$categoria, levels = names(emissoes_cores))
    p <- ggplot2::ggplot(d, ggplot2::aes(categoria, valor, fill = cenario_id)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .65) +
      ggplot2::labs(x = NULL, y = escala$unidade)
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(cenario_id, valor, fill = cenario_id)) +
      ggplot2::geom_col(width = .6, show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = emissoes_num(valor)), hjust = -.08, size = 3.5) +
      ggplot2::coord_flip(clip = "off") + ggplot2::scale_x_discrete(labels = nomes) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, .18))) +
      ggplot2::labs(x = NULL, y = escala$unidade)
  }
  p + ggplot2::scale_fill_manual(values = paleta, breaks = ids, labels = nomes[ids]) + tema_pnl()
}

emissoes_valor_vetor <- function(x) vapply(x, emissoes_valor, character(1))

emissoes_rosca <- function(d, interativo = FALSE) {
  shiny::validate(shiny::need(nrow(d) && all(is.finite(d$emissao_tco2e)), "Dados incompletos. Veja a cobertura e as pendências na tabela."))
  total <- emissoes_soma(d$emissao_tco2e)
  shiny::validate(shiny::need(is.finite(total) && total > 0, "Emissão zero no recorte: não há participação percentual a calcular."))
  z <- d[d$emissao_tco2e > 0, , drop = FALSE]
  z$participacao <- 100 * z$emissao_tco2e / total
  z$hover <- paste0(z$categoria, "<br>", emissoes_valor_vetor(z$emissao_tco2e), "<br>", emissoes_num(z$participacao, 1), "% do recorte")
  if (interativo) {
    p <- plotly::plot_ly(z, labels = ~categoria, values = ~emissao_tco2e, type = "pie", hole = .63,
      sort = FALSE, direction = "clockwise", marker = list(colors = unname(emissoes_cores[z$categoria]),
        line = list(color = "white", width = 3)), text = ~hover, hoverinfo = "text",
      textinfo = "percent", textposition = "inside", insidetextfont = list(color = "white", size = 13), showlegend = FALSE)
    p <- plotly::layout(p, annotations = list(list(x = .5, y = .5, text = paste0("<b>", emissoes_valor(total), "</b>"),
      showarrow = FALSE, font = list(size = 14, color = "#20364B"))),
      margin = list(l = 15, r = 15, b = 15, t = 15), paper_bgcolor = "white")
    return(plotly::config(p, displaylogo = FALSE, displayModeBar = FALSE))
  }
  z$categoria <- factor(z$categoria, levels = names(emissoes_cores))
  ggplot2::ggplot(z, ggplot2::aes(x = 2, y = emissao_tco2e, fill = categoria)) +
    ggplot2::geom_col(width = 1, color = "white", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(participacao >= 4, paste0(emissoes_num(participacao, 1), "%"), "")),
      position = ggplot2::position_stack(vjust = .5), color = "white", size = 4) +
    ggplot2::annotate("text", x = .1, y = 0, label = emissoes_valor(total), size = 4, color = "#20364B") +
    ggplot2::coord_polar(theta = "y") + ggplot2::xlim(.1, 2.5) +
    ggplot2::scale_fill_manual(values = emissoes_cores) + ggplot2::theme_void() +
    ggplot2::theme(legend.position = "none", plot.background = ggplot2::element_rect(fill = "white", color = NA))
}

# Cores permanentes das bases observadas de referência
COR_REFERENCIA_ANTAQ <- "#737B83"
COR_REFERENCIA_SAFF  <- "#B8BDC3"

cor_referencia_pnl <- function(id, cor_padrao = NA_character_) {
  if (identical(as.character(id), "antaq_observado")) return(COR_REFERENCIA_ANTAQ)
  if (identical(as.character(id), "saff_observado"))  return(COR_REFERENCIA_SAFF)
  cor_padrao
}

num <- function(x, casas = 1) formatC(x, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")

tema_pnl <- function() {
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
    legend.position = "bottom", legend.title = ggplot2::element_blank(),
    axis.title = ggplot2::element_text(color = "#607688"),
    axis.text = ggplot2::element_text(color = "#385366"),
    plot.margin = ggplot2::margin(10, 18, 10, 10),
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.grid.major.x = ggplot2::element_line(color = "#eef0f8"))
}

priorizar_categorias <- function(d, maximo = 12L) {
  # Maior mudança em qualquer cenário contra a referência; se só há uma
  # versão ou não há diferença comparável, a prioridade é o volume.
  z <- split(d, d$categoria)
  p <- vapply(z, function(x) {
    dif <- abs(x$diferenca[is.finite(x$diferenca)])
    if (length(dif)) max(dif) else 0
  }, numeric(1))
  if (!any(p > 0)) p <- vapply(z, function(x) {
    v <- x$valor[is.finite(x$valor)]
    if (length(v)) max(v) else 0
  }, numeric(1))
  names(sort(p, decreasing = TRUE))[seq_len(min(maximo, length(p)))]
}

#' Saída gráfica adaptativa (Plotly quando disponível, plot estático caso contrário).
saida_grafico_pnl <- function(id, height = "360px") {
  if (isTRUE(plotly_disponivel)) {
    plotly::plotlyOutput(id, height = height)
  } else {
    shiny::plotOutput(id, height = height)
  }
}

#' Converte um objeto ggplot2 em Plotly com legenda legível e configuração padrão do painel.
pnl_ggplotly <- function(p, cadastro, altura = 560L, filename = "grafico_pnl",
                         legend_y = -0.12, traceorder = "reversed") {
  w <- plotly::ggplotly(p, tooltip = "text", height = altura)
  rotulos <- setNames(cadastro$nome, cadastro$cenario_id)
  for (i in seq_along(w$x$data)) {
    nome <- w$x$data[[i]]$name
    if (!is.null(nome) && nome %in% names(rotulos)) {
      w$x$data[[i]]$name <- unname(rotulos[nome])
    }
  }
  w <- plotly::layout(
    w,
    hoverlabel = list(
      bgcolor = "#ffffff",
      font = list(color = "#252c49", size = 12)
    ),
    legend = list(
      orientation = "h",
      x = 0,
      y = legend_y,
      traceorder = traceorder
    )
  )
  plotly::config(
    w,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "select2d", "lasso2d", "zoomIn2d",
      "zoomOut2d", "autoScale2d"
    ),
    toImageButtonOptions = list(
      format = "png",
      filename = filename
    )
  )
}

grafico_comparativo <- function(d, cadastro, ids, escala = 1e9,
                                unidade = "Bilhões de TKU", maximo = 12L,
                                estilo = "barras", interativo = FALSE,
                                altura = 460L, filename = "comparativo_pnl") {
  shiny::validate(shiny::need(any(is.finite(d$valor)), "Nenhum dado disponível neste recorte."))
  categorias <- priorizar_categorias(d, maximo)
  d <- d[d$categoria %in% categorias & is.finite(d$valor), , drop = FALSE]
  d$categoria <- factor(d$categoria, levels = rev(categorias))
  # Último nível fica acima dentro das barras horizontais.
  d$cenario_id <- factor(d$cenario_id, levels = rev(ids))
  paleta <- setNames(cadastro$cor, cadastro$cenario_id)
  if ("antaq_observado" %in% names(paleta)) paleta["antaq_observado"] <- COR_REFERENCIA_ANTAQ
  if ("saff_observado"  %in% names(paleta)) paleta["saff_observado"]  <- COR_REFERENCIA_SAFF
  rotulos <- setNames(cadastro$nome, cadastro$cenario_id)

  if (isTRUE(interativo)) {
    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    dif_txt <- ifelse(
      is.finite(d$diferenca),
      paste0(ifelse(d$diferenca > 0, "+", ""), num(d$diferenca / escala, 2), " (",
             ifelse(is.finite(d$variacao_pct),
                    paste0(ifelse(d$variacao_pct > 0, "+", ""), num(d$variacao_pct, 1), "%"),
                    esc(d$leitura)), ")"),
      esc(d$leitura)
    )
    d$tooltip <- paste0(
      "<b>", esc(d$categoria), "</b><br>",
      esc(d$cenario), "<br>",
      "<b>", num(d$valor / escala, 2), " ", esc(unidade), "</b><br>",
      "Diferença: ", dif_txt
    )
    p <- ggplot2::ggplot(d, ggplot2::aes(x = categoria, y = valor / escala, text = tooltip))
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = categoria, y = valor / escala))
  }

  if (estilo == "pontos") {
    p <- p + ggplot2::geom_point(ggplot2::aes(color = cenario_id),
      position = ggplot2::position_dodge(width = .65), size = 4.3) +
      ggplot2::scale_color_manual(values = paleta, breaks = ids, labels = rotulos[ids])
  } else {
    p <- p + ggplot2::geom_col(ggplot2::aes(fill = cenario_id),
      position = ggplot2::position_dodge(width = .78, preserve = "single"), width = .65) +
      ggplot2::scale_fill_manual(values = paleta, breaks = ids, labels = rotulos[ids])
  }
  p <- p + ggplot2::coord_flip() + ggplot2::scale_x_discrete(labels = function(x)
    vapply(x, function(y) paste(strwrap(y, 34), collapse = "\n"), character(1))) +
    ggplot2::labs(x = NULL, y = unidade) + tema_pnl()

  if (isTRUE(interativo)) {
    return(pnl_ggplotly(p, cadastro, altura = altura, filename = filename))
  }
  p
}

grafico_participacao <- function(d, cadastro, ids, interativo = FALSE,
                                 altura = 390L, filename = "participacao_modal_pnl") {
  shiny::validate(shiny::need(nrow(d) > 0 && any(d$valor > 0), "Sem TKU modal positivo para calcular participação."))
  d <- d[is.finite(d$valor), , drop = FALSE]
  totais <- aggregate(valor ~ cenario_id, d, sum)
  d <- merge(d, totais, by = "cenario_id", suffixes = c("", "_total"))
  d$participacao <- ifelse(d$valor_total > 0, 100 * d$valor / d$valor_total, NA_real_)
  d$cenario_id <- factor(d$cenario_id, levels = ids)
  rotulos <- setNames(cadastro$nome, cadastro$cenario_id)
  cores_modos <- c(
    "Rodoviário" = "#D37D0B",
    "Ferroviário" = "#008000",
    "Cabotagem" = "#2F5597",
    "Navegação interior" = "#5B9BD5",
    "Navegação Interior" = "#5B9BD5",
    "Hidroviário/Marítimo" = "#4F81BD",
    "Outro" = "gray50"
  )

  if (isTRUE(interativo)) {
    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    d$tooltip <- paste0(
      "<b>", esc(rotulos[as.character(d$cenario_id)]), "</b><br>",
      esc(d$categoria), "<br>",
      "<b>", num(d$participacao, 1), "%</b> (", num(d$valor / 1e9, 2), " bi TKU)"
    )
    p <- ggplot2::ggplot(d, ggplot2::aes(x = cenario_id, y = participacao, fill = categoria, text = tooltip))
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = cenario_id, y = participacao, fill = categoria))
  }

  p <- p +
    ggplot2::geom_col(width = .6, na.rm = TRUE) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(participacao >= 8, paste0(num(participacao), "%"), "")),
      position = ggplot2::position_stack(vjust = .5), size = 3.4, color = "white", na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = cores_modos) +
    ggplot2::scale_x_discrete(labels = rotulos[ids], drop = FALSE) +
    ggplot2::labs(x = NULL, y = "Participação no TKU modal (%)") + tema_pnl()

  if (isTRUE(interativo)) {
    w <- plotly::ggplotly(p, tooltip = "text", height = altura)
    w <- plotly::layout(
      w,
      hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#252c49", size = 12)),
      legend = list(orientation = "h", x = 0, y = -0.18)
    )
    return(plotly::config(
      w,
      displaylogo = FALSE,
      modeBarButtonsToRemove = c("select2d", "lasso2d", "zoomIn2d", "zoomOut2d", "autoScale2d"),
      toImageButtonOptions = list(format = "png", filename = filename)
    ))
  }
  p
}

tabela_comparativa <- function(d, escala = 1, unidade = "t", casas = 2L) {
  data.frame(Categoria = d$categoria, Cenário = d$cenario,
    Valor = round(d$valor / escala, casas), Referência = round(d$valor_referencia / escala, casas),
    Diferença = round(d$diferenca / escala, casas), `Variação (%)` = round(d$variacao_pct, 2),
    Leitura = d$leitura, Unidade = unidade, check.names = FALSE)
}

dt_pnl <- function(d, simples = FALSE) {
  usar_simples <- isTRUE(simples)
  DT::datatable(
    d,
    rownames = FALSE,
    filter = if (usar_simples) "none" else "top",
    extensions = "Buttons",
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      dom = if (usar_simples) "Btip" else "Bftip",
      buttons = c("copy", "csv", "excel"),
      language = list(
        search = "Pesquisar:",
        lengthMenu = "Mostrar _MENU_ registros",
        info = "_START_ a _END_ de _TOTAL_ registros",
        infoEmpty = "Sem registros",
        zeroRecords = "Nenhum registro neste recorte.",
        paginate = list(previous = "Anterior", "next" = "Próxima")
      )
    )
  )
}
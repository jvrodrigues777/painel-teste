fundo_carregamentos <- function(fundo, pasta) {
  arquivo <- file.path(pasta, "01_cadastros", "fundo_estados_matrizes.csv")
  estados <- if (file.exists(arquivo)) {
    z <- ler_csv(arquivo, ";")
    checar_colunas(z, c("long", "lat", "group"), "Fundo estadual do mapa de carregamento")
    for (col in c("long", "lat", "group")) z[[col]] <- suppressWarnings(as.numeric(z[[col]]))
    if (any(!is.finite(z$long) | !is.finite(z$lat) | !is.finite(z$group)) ||
        any(abs(z$long) > 180 | abs(z$lat) > 90))
      stop("Fundo estadual: coordenadas ou grupos inválidos.", call. = FALSE)
    z
  } else NULL
  list(paises = fundo, estados = estados)
}

geometrias_carregamento <- function(d, manifestos) {
  out <- rep(list(matrix(numeric(), ncol = 2)), nrow(d))
  if (!nrow(d)) return(out)
  for (id in intersect(unique(d$geometria_id), names(manifestos))) {
    g <- ler_rds_carregamento(file.path(manifestos[[id]]$diretorio, "geometrias.rds"))
    i <- which(d$geometria_id == id & d$com_geometria)
    if (length(i)) out[i] <- g[d$indice[i]]
  }
  out
}

maximo_carregamento <- function(partes, chaves, diferencas = FALSE) {
  v <- unlist(lapply(partes, function(d) {
    if (!nrow(d)) return(numeric())
    i <- d$chave %in% chaves & d$no_recorte & (diferencas | d$presente)
    if (diferencas) abs(d$diferenca[i]) else d$valor[i]
  }), use.names = FALSE)
  if (any(is.finite(v))) max(v[is.finite(v)]) else 0
}

mapa_carregamento <- function(d, manifestos, chaves, maximo, fundo, cenario_nome,
  referencia_nome, contexto, diferencas = FALSE, mensagem = NULL) {
  w <- plotly::plot_ly()
  p <- fundo$paises
  if (!is.null(p) && nrow(p)) for (br in c(FALSE, TRUE)) {
    a <- p[(p$region == "Brazil") == br, , drop = FALSE]
    if (!nrow(a)) next
    partes <- split(seq_len(nrow(a)), a$group)
    xy <- do.call(rbind, lapply(partes, function(i)
      rbind(cbind(a$long[i], a$lat[i]), c(NA_real_, NA_real_))))
    w <- plotly::add_trace(w, x = xy[, 1], y = xy[, 2], type = "scatter", mode = "lines",
      fill = "toself", connectgaps = FALSE, fillcolor = if (br) "#d9d9d9" else "#e7e7e7",
      line = list(color = "#a7a7a7", width = .7), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  p <- fundo$estados
  if (!is.null(p) && nrow(p)) {
    partes <- split(seq_len(nrow(p)), p$group)
    xy <- do.call(rbind, lapply(partes, function(i)
      rbind(cbind(p$long[i], p$lat[i]), c(NA_real_, NA_real_))))
    w <- plotly::add_trace(w, x = xy[, 1], y = xy[, 2], type = "scatter", mode = "lines", connectgaps = FALSE,
      line = list(color = "#666666", width = .55), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  if (nrow(d)) d <- d[d$chave %in% chaves & d$no_recorte & d$com_geometria &
    (diferencas | d$presente), , drop = FALSE]
  colunas <- list()
  if (nrow(d)) {
    gs <- geometrias_carregamento(d, manifestos)
    emp <- which(nzchar(d$empreendimento))
    if (length(emp)) {
      xy <- do.call(rbind, lapply(gs[emp], function(g) rbind(g, c(NA_real_, NA_real_))))
      w <- plotly::add_trace(w, x = xy[, 1], y = xy[, 2], type = "scattergl", mode = "lines",
        line = list(color = "#A345B6", width = 8), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
    }
    v <- if (diferencas) d$diferenca else d$valor
    bin <- ifelse(!is.finite(v), -1L, ifelse(v == 0, 0L,
      if (maximo > 0) pmin(12L, pmax(1L, ceiling(12*abs(v)/maximo))) else 0L))
    cor <- if (diferencas) ifelse(!is.finite(v), "#808080",
      ifelse(v > 0, "#CE4A40", ifelse(v < 0, "#286CB0", "#A0A0A0"))) else
      ifelse(is.finite(v), unname(cores_modos_carregamentos[d$modo]), "#808080")
    conjuntos <- split(seq_len(nrow(d)), paste(bin, cor))
    # Um trace por modo/classe de espessura, e não por link.
    for (ii in conjuntos[order(vapply(conjuntos, function(i) bin[i[1]], numeric(1)))]) {
      xy <- do.call(rbind, lapply(gs[ii], function(g) rbind(g, c(NA_real_, NA_real_))))
      custom <- unlist(lapply(ii, function(i) rep(i, nrow(gs[[i]]) + 1L)), use.names = FALSE)
      b <- bin[ii[1]]
      w <- plotly::add_trace(w, x = xy[, 1], y = xy[, 2], customdata = custom,
        type = "scattergl", mode = "lines", connectgaps = FALSE,
        line = list(color = cor[ii[1]], width = if (b <= 0) .5 else .5 + 5.5*b/12),
        hoverinfo = "none", showlegend = FALSE, inherit = FALSE)
    }
    # Texto montado no navegador no hover; não repetimos HTML por vértice.
    colunas <- unname(lapply(d[, c("nome", "tipo", "modo", "no", "from", "to",
      "valor", "valor_referencia", "diferenca", "variacao_pct", "leitura", "gtype", "empreendimento"),
      drop = FALSE], function(x) I(unname(x))))
  } else if (is.null(mensagem)) mensagem <- if (diferencas) "Sem diferenças desenháveis neste recorte" else "Sem carregamento desenhável neste recorte"
  w <- plotly::layout(w, xaxis = list(range = c(-76, -26), visible = FALSE, constrain = "domain"),
    yaxis = list(range = c(-38, 7), visible = FALSE, scaleanchor = "x", scaleratio = 1),
    plot_bgcolor = "#add8e6", paper_bgcolor = "#ffffff", dragmode = "pan", hovermode = "closest",
    margin = list(l = 2, r = 2, t = 4, b = 4),
    annotations = if (!is.null(mensagem)) list(list(x = .5, y = .5, xref = "paper", yref = "paper",
      text = as.character(htmltools::htmlEscape(mensagem)), showarrow = FALSE, bgcolor = "#ffffffed",
      borderpad = 10, font = list(size = 12))) else NULL)
  w <- plotly::config(w, displaylogo = FALSE, scrollZoom = TRUE,
    modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"),
    toImageButtonOptions = list(format = "png", filename = "carregamento_rede"))
  htmlwidgets::onRender(w, "function(el,x,data){if(window.pnlMapaCarregamento)window.pnlMapaCarregamento(el,data);}",
    data = list(colunas = colunas, cenario = cenario_nome, referencia = referencia_nome, contexto = contexto))
}

legenda_carregamento <- function(maximo, diferencas = FALSE) {
  div(class = "map-legend",
    if (diferencas) tagList(span(style = "color:#CE4A40", "Aumento"),
      span(style = "color:#286CB0", "Redução")) else
      lapply(names(cores_modos_carregamentos), function(m) span(
        span(style = paste0("display:inline-block;width:24px;border-top:3px solid ",
          cores_modos_carregamentos[m], ";margin-right:6px;vertical-align:middle")), m)),
    span("Espessura · escala comum aos mapas:"),
    lapply(c(.25, .5, 1), function(f) span(
      span(style = paste0("display:inline-block;width:24px;border-top:", .5+5.5*f,
        "px solid #444;margin-right:6px;vertical-align:middle")),
      paste(num(maximo*f/1e6, 3), "mi t"))))
}

png_carregamento <- function(d, manifestos, chaves, maximo, fundo, titulo, diferencas = FALSE) {
  p <- ggplot2::ggplot()
  if (!is.null(fundo$paises) && nrow(fundo$paises)) {
    p <- p + ggplot2::geom_polygon(data = fundo$paises,
      ggplot2::aes(x = long, y = lat, group = group), fill = "#e7e7e7", color = "#aaaaaa", linewidth = .15)
    br <- fundo$paises[fundo$paises$region == "Brazil", , drop = FALSE]
    p <- p + ggplot2::geom_polygon(data = br,
      ggplot2::aes(x = long, y = lat, group = group), fill = "#d9d9d9", color = "#777777", linewidth = .15)
  }
  if (!is.null(fundo$estados) && nrow(fundo$estados)) p <- p +
    ggplot2::geom_path(data = fundo$estados, ggplot2::aes(x = long, y = lat, group = group),
      color = "#555555", linewidth = .15, lineend = "round", linejoin = "round")
  if (nrow(d)) d <- d[d$chave %in% chaves & d$no_recorte & d$com_geometria &
    (diferencas | d$presente), , drop = FALSE]
  if (nrow(d)) {
    gs <- geometrias_carregamento(d, manifestos)
    v <- if (diferencas) d$diferenca else d$valor
    xy <- do.call(rbind, gs)
    tamanhos <- vapply(gs, nrow, integer(1))
    cor <- if (diferencas) ifelse(v > 0, "Aumento", ifelse(v < 0, "Redução", "Mantido")) else d$modo
    pts <- data.frame(long = xy[, 1], lat = xy[, 2], link = rep(seq_len(nrow(d)), tamanhos),
      volume = rep(ifelse(is.finite(v), abs(v)/1e6, 0), tamanhos),
      cor = rep(cor, tamanhos), disponivel = rep(is.finite(v), tamanhos))
    emp <- which(nzchar(d$empreendimento))
    if (length(emp)) p <- p + ggplot2::geom_path(data = pts[pts$link %in% emp, , drop = FALSE],
      ggplot2::aes(x = long, y = lat, group = link), color = "#A345B6", linewidth = 7,
      lineend = "round", linejoin = "round", na.rm = TRUE)
    cores <- if (diferencas) c(Aumento = "#CE4A40", Redução = "#286CB0", Mantido = "#A0A0A0") else cores_modos_carregamentos
    # Arredondar o traço reduz as frestas entre links contíguos sem alterar
    # coordenadas, volumes ou as separações entre partes da geometria.
    p <- p + ggplot2::geom_path(data = pts[pts$disponivel, , drop = FALSE],
      ggplot2::aes(x = long, y = lat, group = link, color = cor, linewidth = volume),
      lineend = "round", linejoin = "round", na.rm = TRUE) +
      ggplot2::scale_color_manual(values = cores, limits = names(cores), drop = FALSE,
        name = if (diferencas) "Mudança" else "Modo de transporte") +
      ggplot2::scale_linewidth(range = c(.05, 6), limits = c(0, max(1e-9, maximo/1e6)),
        labels = function(x) num(x, if (maximo/1e6 < .001) 6 else 3),
        name = if (diferencas) "Diferença absoluta (mi t)" else "Volume (mi t)")
    if (any(!pts$disponivel)) p <- p + ggplot2::geom_path(data = pts[!pts$disponivel, , drop = FALSE],
      ggplot2::aes(x = long, y = lat, group = link), color = "#808080", linewidth = .2,
      linetype = "dotted", lineend = "round", linejoin = "round", na.rm = TRUE) +
      ggplot2::labs(subtitle = "Pontilhado cinza: sem valor/comparação disponível.")
  }
  p + ggplot2::coord_equal(xlim = c(-76, -26), ylim = c(-38, 7), expand = FALSE) +
    ggplot2::labs(title = paste(strwrap(titulo, width = 75), collapse = "\n"), x = NULL, y = NULL) + ggplot2::theme_minimal() +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 2, byrow = TRUE),
      linewidth = ggplot2::guide_legend(nrow = 1)) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#add8e6", color = NA),
      plot.background = ggplot2::element_rect(fill = "#ffffff", color = NA),
      legend.background = ggplot2::element_rect(fill = "#ffffff", color = NA),
      panel.grid = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(), legend.position = "bottom", legend.box = "vertical",
      legend.text = ggplot2::element_text(size = 12), legend.title = ggplot2::element_text(size = 14, face = "bold"),
      plot.title = ggplot2::element_text(face = "bold", size = 14))
}

# PNGs de tela e download usam o dispositivo do próprio R. Não criamos um
# data.frame com atributos repetidos por vértice nem dependemos do dispositivo
# escolhido pelo ggsave/ragg na instalação do usuário.
coordenadas_carregamento <- function(gs) {
  if (!length(gs)) return(matrix(numeric(), ncol = 2))
  do.call(rbind, lapply(gs, function(g) {
    if (!is.matrix(g) || ncol(g) != 2 || !is.numeric(g))
      stop("Geometria preparada inválida. Execute a preparação dos carregamentos novamente.", call. = FALSE)
    rbind(g, c(NA_real_, NA_real_))
  }))
}

segmentos_carregamento <- function(gs) {
  xy <- coordenadas_carregamento(gs)
  if (nrow(xy) < 2) return(list(xy = xy, inicio = integer(), link = integer()))
  n <- nrow(xy)
  inicio <- which(is.finite(xy[-n, 1]) & is.finite(xy[-n, 2]) &
    is.finite(xy[-1, 1]) & is.finite(xy[-1, 2]))
  links <- rep(seq_along(gs), vapply(gs, nrow, integer(1)) + 1L)
  list(xy = xy, inicio = inicio, link = links[inicio])
}

gravar_png_carregamento <- function(arquivo, d, manifestos, chaves, maximo, fundo,
  titulo, diferencas = FALSE, mensagem = NULL, largura = 8, altura = 5.3, dpi = 130) {
  if (!is.finite(maximo) || maximo < 0) stop("Escala de carregamento inválida.", call. = FALSE)
  tipo <- if (isTRUE(capabilities("cairo"))) "cairo" else
    if (.Platform$OS.type == "windows") "windows" else getOption("bitmapType", "Xlib")
  grDevices::png(arquivo, width = largura, height = altura, units = "in", res = dpi,
    bg = "white", type = tipo)
  dispositivo <- grDevices::dev.cur()
  on.exit(if (dispositivo %in% grDevices::dev.list()) grDevices::dev.off(dispositivo), add = TRUE)
  graphics::layout(matrix(c(1, 2), ncol = 1), heights = c(.85, .15))
  graphics::par(mar = c(.2, .2, 3.5, .2), bg = "white", family = "sans")
  graphics::plot.new()
  graphics::plot.window(xlim = c(-76, -26), ylim = c(-38, 7), asp = 1, xaxs = "i", yaxs = "i")
  u <- graphics::par("usr")
  graphics::rect(u[1], u[3], u[2], u[4], col = "#add8e6", border = NA)
  desenhar_fundo <- function(p, cor, borda, preenchido = TRUE) {
    if (is.null(p) || !nrow(p)) return(invisible(NULL))
    checar_colunas(p, c("long", "lat", "group"), "Fundo do mapa de carregamento")
    gs <- lapply(split(seq_len(nrow(p)), p$group), function(i) cbind(p$long[i], p$lat[i]))
    xy <- coordenadas_carregamento(gs)
    if (preenchido) graphics::polygon(xy[, 1], xy[, 2], col = cor, border = borda, lwd = .5)
    else graphics::lines(xy[, 1], xy[, 2], col = borda, lwd = .45)
  }
  desenhar_fundo(fundo$paises, "#e7e7e7", "#aaaaaa")
  if (!is.null(fundo$paises) && nrow(fundo$paises)) {
    checar_colunas(fundo$paises, "region", "Fundo do mapa de carregamento")
    desenhar_fundo(fundo$paises[fundo$paises$region == "Brazil", , drop = FALSE], "#d9d9d9", "#777777")
  }
  desenhar_fundo(fundo$estados, NA, "#555555", FALSE)
  if (nrow(d)) d <- d[d$chave %in% chaves & d$no_recorte & d$com_geometria &
    (diferencas | d$presente), , drop = FALSE]
  sem_valor <- FALSE
  if (nrow(d)) {
    v <- if (diferencas) d$diferenca else d$valor
    ordem <- order(ifelse(is.finite(v), abs(v), -Inf))
    d <- d[ordem, , drop = FALSE]; v <- v[ordem]
    gs <- geometrias_carregamento(d, manifestos)
    s <- segmentos_carregamento(gs)
    cores <- if (diferencas) ifelse(v > 0, "#CE4A40", ifelse(v < 0, "#286CB0", "#A0A0A0")) else
      unname(cores_modos_carregamentos[d$modo])
    cores[!is.finite(v)] <- "#808080"
    sem_valor <- any(!is.finite(v))
    espessura <- ifelse(is.finite(v), .05 + 5.95*if (maximo > 0) pmin(abs(v)/maximo, 1) else 0, .2)
    desenhar <- function(i, cor, largura_mm, tipo_linha = 1) {
      if (!length(i)) return(invisible(NULL))
      graphics::segments(s$xy[i, 1], s$xy[i, 2], s$xy[i + 1L, 1], s$xy[i + 1L, 2],
        col = cor, lwd = largura_mm*96/25.4, lty = tipo_linha, lend = "round")
    }
    emp <- nzchar(d$empreendimento)
    if (length(s$inicio)) {
      ie <- s$inicio[emp[s$link]]
      desenhar(ie, "#A345B6", 7)
      desenhar(s$inicio, cores[s$link], espessura[s$link], ifelse(is.finite(v[s$link]), 1, 3))
    } else if (is.null(mensagem)) mensagem <- "Sem geometria de linha desenhável neste recorte"
  } else if (is.null(mensagem)) mensagem <- if (diferencas)
    "Sem diferenças desenháveis neste recorte" else "Sem carregamento desenhável neste recorte"
  graphics::title(main = paste(strwrap(titulo, width = 75), collapse = "\n"),
    cex.main = .95, col.main = "#25354a")
  if (!is.null(mensagem)) graphics::text(mean(u[1:2]), mean(u[3:4]),
    labels = paste(strwrap(mensagem, width = 50), collapse = "\n"), cex = .9, col = "#25354a")
  if (sem_valor) graphics::mtext("Pontilhado cinza: sem valor/comparação disponível.", side = 1,
    line = -.6, cex = .6, col = "#555555")
  graphics::par(mar = rep(0, 4))
  graphics::plot.new(); graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  cores_legenda <- if (diferencas) c(Aumento = "#CE4A40", Redução = "#286CB0", Mantido = "#A0A0A0") else cores_modos_carregamentos
  graphics::legend(x = .5, y = .91, xjust = .5, yjust = 1, legend = names(cores_legenda),
    col = cores_legenda, lwd = 3, ncol = length(cores_legenda), bty = "n", cex = .75, seg.len = 1.8)
  f <- c(.25, .5, 1)
  graphics::text(.5, .49, if (diferencas) "Diferença absoluta · escala comum" else
    "Volume · escala comum", cex = .75)
  for (j in seq_along(f)) {
    x <- c(.2, .5, .8)[j]
    graphics::segments(x - .13, .18, x - .065, .18, col = "#444444",
      lwd = (.05 + 5.95*f[j])*96/25.4, lend = "butt")
    graphics::text(x - .045, .18, paste(num(maximo*f[j]/1e6, 3), "mi t"), adj = c(0, .5), cex = .7)
  }
  invisible(arquivo)
}

registrar_erro_carregamento <- function(erro, pasta, id, campo, formato) {
  mensagem <- conditionMessage(erro)
  chamada <- conditionCall(erro)
  detalhes <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), "\n",
    "Cenário: ", id, " | Campo: ", campo, " | Formato: ", formato, "\n",
    "Erro: ", mensagem, "\n", "Classe: ", paste(class(erro), collapse = ", "), "\n",
    "Chamada: ", paste(deparse(chamada), collapse = " "), "\n",
    "R: ", R.version.string, " | Sistema: ", Sys.info()[["sysname"]], "\n\n")
  message("Mapa de carregamento [", id, "]: ", mensagem)
  arquivo <- file.path(pasta, "03_comparacoes", "diagnostico_mapas_carregamento.log")
  salvo <- tryCatch({
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
    cat(detalhes, file = arquivo, append = TRUE)
    TRUE
  }, error = function(e) FALSE)
  list(mensagem = mensagem, arquivo = if (salvo) arquivo else NULL)
}

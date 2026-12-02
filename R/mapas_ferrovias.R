# Mapas ferroviários: hover nativo e limites estaduais sobrepostos no mesmo eixo.
hover_links_ferro <- function(d, contexto, referencia_nome, observado = FALSE) {
  if (!nrow(d)) { d$tooltip <- character(); return(d) }
  esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  d$tooltip <- vapply(seq_len(nrow(d)), function(i) {
    z <- d[i, , drop = FALSE]
    nome <- as.character(z$ferrovia)
    if (is.na(nome) || !nzchar(nome)) nome <- "Ferrovia"
    tu <- if (is.finite(z$valor)) paste0(num(z$valor / 1e6, 2), " mi t") else "Indisponível"
    dif <- if (is.finite(z$diferenca)) {
      paste0(if (z$diferenca > 0) "+" else "", num(z$diferenca / 1e6, 2), " mi t",
        if (is.finite(z$variacao_pct)) paste0(" · ", num(z$variacao_pct, 1), "%") else "")
    } else "Sem comparação"
    paste0("<b>", esc(nome), "</b><br>",
      "TU: ", tu, "<br>", "Diferença vs. ", esc(referencia_nome), ": ", dif)
  }, character(1))
  d
}

grafico_ferrovias_modelo <- function(d, cadastro, ids, interativo = TRUE, altura = 600L) {
  p <- grafico_comparativo(d, cadastro, ids, 1e6, "TU máximo (milhões de toneladas)",
    maximo = max(1L, length(unique(d$ferrovia))))
  if (!interativo) return(p)
  p$mapping$text <- ggplot2::aes(text = tooltip)$text
  w <- plotly::ggplotly(p, tooltip = "text", height = altura)
  rotulos <- setNames(cadastro$nome, cadastro$cenario_id)
  for (i in seq_along(w$x$data)) {
    nome <- w$x$data[[i]]$name
    if (!is.null(nome) && nome %in% names(rotulos)) w$x$data[[i]]$name <- unname(rotulos[nome])
  }
  w <- plotly::layout(w, hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#252c49", size = 12)),
    legend = list(orientation = "h", x = 0, y = -.1, traceorder = "reversed"))
  plotly::config(w, displaylogo = FALSE,
    modeBarButtonsToRemove = c("select2d", "lasso2d", "zoomIn2d", "zoomOut2d", "autoScale2d"),
    toImageButtonOptions = list(format = "png", filename = "ferrovias_comparacao"))
}

escala_mapa_ferro <- function(d, ids, diferencas = FALSE) {
  if (!nrow(d)) return(0)
  v <- if (diferencas) abs(d$diferenca) else d$valor
  v <- v[d$cenario_id %in% ids & is.finite(v)]
  if (length(v)) max(v) else 0
}

# As UFs são convertidas em vetores X/Y, pois o mapa original usa scatter (cartesiano).
# Nunca adicionar scattergeo a este mapa.
coordenadas_divisas_ferro <- function(ufs) {
  if (is.null(ufs) || !requireNamespace("sf", quietly = TRUE)) return(NULL)
  tryCatch({
    if (inherits(ufs, "sf")) ufs <- sf::st_geometry(ufs)
    if (!inherits(ufs, "sfc")) return(NULL)
    if (length(ufs) < 20L || length(ufs) > 35L || is.na(sf::st_crs(ufs))) return(NULL)
    ufs <- sf::st_transform(ufs, 4326)
    bb <- sf::st_bbox(ufs)
    if (bb[["xmin"]] < -76 || bb[["xmax"]] > -28 ||
        bb[["ymin"]] < -35 || bb[["ymax"]] > 7) return(NULL)
    b <- sf::st_boundary(ufs)
    xs <- ys <- numeric()
    for (i in seq_along(b)) {
      co <- sf::st_coordinates(b[i])
      if (nrow(co) < 2L) next
      ls <- grep("^L[0-9]+$", colnames(co), value = TRUE)
      if (length(ls)) {
        ids <- apply(co[, ls, drop = FALSE], 1, paste, collapse = "|")
        grupos <- split(seq_len(nrow(co)), cumsum(c(TRUE, ids[-1] != ids[-length(ids)])))
      } else grupos <- list(seq_len(nrow(co)))
      for (j in grupos) {
        if (length(j) < 2L) next
        xs <- c(xs, co[j, "X"], NA_real_)
        ys <- c(ys, co[j, "Y"], NA_real_)
      }
    }
    if (!length(xs)) return(NULL)
    list(x = xs, y = ys)
  }, error = function(e) NULL)
}

mapa_ferroviario <- function(d, id, rede, cor, maximo, fundo, grupo,
                             diferencas = FALSE, mensagem = NULL, estados = NULL) {
  w <- plotly::plot_ly()
  for (g in unique(fundo$group)) {
    z <- fundo[fundo$group == g, , drop = FALSE]
    w <- plotly::add_trace(w, x = z$long, y = z$lat, type = "scatter", mode = "lines", fill = "toself",
      fillcolor = if (z$region[1] == "Brazil") "#eef3f8" else "#f8fafc",
      line = list(color = "#d5dfe9", width = .8), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  # Divisas desenhadas no mesmo sistema X/Y e antes dos trechos, para não bloquear hover.
  divisas <- coordenadas_divisas_ferro(estados)
  if (!is.null(divisas)) {
    w <- plotly::add_trace(w, x = divisas$x, y = divisas$y, type = "scatter",
      mode = "lines", connectgaps = FALSE,
      line = list(color = "#D5DFE9", width = 0.7),
      hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  z <- if (nrow(d)) d[d$cenario_id == id, , drop = FALSE] else data.frame()
  if (nrow(z) && "no_recorte" %in% names(z)) z <- z[!is.na(z$no_recorte) & z$no_recorte, , drop = FALSE]
  if (!is.null(rede) && nrow(z)) {
    j <- match(z$fisico, rede$links$fisico)
    z <- z[!is.na(j), , drop = FALSE]; j <- j[!is.na(j)]
    v <- if (diferencas) z$diferenca else z$valor
    bins <- ifelse(!is.finite(v), -1L, ifelse(v == 0, 0L,
      if (maximo > 0) pmax(1L, ceiling(12 * sqrt(abs(v)/maximo))) else 0L))
    cores <- ifelse(!is.finite(v) | v == 0, "#adb8c8", if (diferencas) ifelse(v > 0, "#df655e", "#2d79b6") else cor)
    conjuntos <- split(seq_len(nrow(z)), paste(bins, cores))
    for (ii in conjuntos) {
      # Uma trace por classe mantém o mapa leve. Tooltip nativo por ponto elimina dependência de JS.
      xy <- do.call(rbind, lapply(j[ii], function(k) rbind(rede$geometrias[[k]], c(NA_real_, NA_real_))))
      labels <- unlist(lapply(ii, function(k) {
        geom <- rede$geometrias[[j[k]]]
        msg <- as.character(z$tooltip[k])
        if (is.na(msg) || !nzchar(msg)) msg <- paste0("<b>", z$ferrovia[k], "</b><br>TU: ", num(z$valor[k]/1e6, 2), " mi t")
        rep(msg, nrow(geom) + 1L)
      }), use.names = FALSE)
      b <- bins[ii[1]]
      w <- plotly::add_trace(w, x = xy[, 1], y = xy[, 2], text = labels,
        type = "scatter", mode = "lines", hoverinfo = "text",
        showlegend = FALSE, connectgaps = FALSE, inherit = FALSE,
        line = list(color = cores[ii[1]], width = if (b <= 0) .7 else 1 + 7*b/12,
          dash = if (b < 0) "dot" else "solid"))
    }
  }
  if (!nrow(z) && is.null(mensagem)) mensagem <- "Sem trechos neste recorte"
  annotations <- if (!is.null(mensagem)) list(list(x = .5, y = .5, xref = "paper", yref = "paper", text = mensagem,
    showarrow = FALSE, bgcolor = "#ffffffed", borderpad = 10, font = list(size = 12, color = "#607688"))) else NULL
  w <- plotly::layout(w, xaxis = list(range = c(-75, -33), visible = FALSE, constrain = "domain"),
    yaxis = list(range = c(-35, 6), visible = FALSE, scaleanchor = "x", scaleratio = 1),
    plot_bgcolor = "#fcfdff", paper_bgcolor = "#fcfdff", dragmode = "pan", hovermode = "closest",
    hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#252c49", size = 12)),
    margin = list(l = 2, r = 2, t = 4, b = 4), annotations = annotations)
  w <- plotly::config(w, displaylogo = FALSE, scrollZoom = TRUE,
    modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"),
    toImageButtonOptions = list(format = "png", filename = paste0("ferrovias_", id)))
  htmlwidgets::onRender(w, "function(el,x,data){
    if(window.pnlVincularMapa) window.pnlVincularMapa(el,data.grupo);
    if(!window.Plotly || !el || typeof el.on !== 'function') return;
    var key = data.grupo;
    window.pnlFerroGrupos = window.pnlFerroGrupos || {};
    window.pnlFerroGrupos[key] = window.pnlFerroGrupos[key] || [];
    var grupo = window.pnlFerroGrupos[key];
    grupo.forEach(function(z){ if(z !== el && !document.body.contains(z)) grupo.splice(grupo.indexOf(z),1); });
    if(grupo.indexOf(el) < 0) grupo.push(el);
    if(el.__pnlFerroZoom) return;
    el.__pnlFerroZoom = true;
    el.on('plotly_relayout',function(ev){
      if(window.pnlFerroZoomBloqueado || !ev) return;
      var xa = ev['xaxis.range[0]']; var xb = ev['xaxis.range[1]'];
      var ya = ev['yaxis.range[0]']; var yb = ev['yaxis.range[1]'];
      if(xa === undefined && el.layout && el.layout.xaxis) {
        var r = el.layout.xaxis.range || []; xa = r[0]; xb = r[1];
      }
      if(ya === undefined && el.layout && el.layout.yaxis) {
        var r = el.layout.yaxis.range || []; ya = r[0]; yb = r[1];
      }
      if([xa,xb,ya,yb].some(function(v){return !Number.isFinite(Number(v));})) return;
      window.pnlFerroZoomBloqueado = true;
      var targets = grupo.filter(function(z){return z !== el && document.body.contains(z);});
      Promise.all(targets.map(function(z){
        return Plotly.relayout(z,{'xaxis.range':[xa,xb], 'yaxis.range':[ya,yb],
          'xaxis.autorange':false,'yaxis.autorange':false});
      })).then(function(){window.pnlFerroZoomBloqueado=false;},
                function(){window.pnlFerroZoomBloqueado=false;});
      if(!targets.length) window.pnlFerroZoomBloqueado=false;
    });
  }", data = list(grupo = grupo))
}

legenda_links_ferro <- function(maximo, diferencas = FALSE, saff = FALSE) {
  div(class = "map-legend", span(if (diferencas) "Espessura cresce com a diferença absoluta · escala comum:" else "Espessura cresce com o volume · escala comum:"),
    lapply(c(.1, .5, 1), function(f) span(class = "line-key",
      span(style = paste0("display:inline-block;width:32px;border-top:", 1+7*sqrt(f), "px solid #607688;margin-right:6px;vertical-align:middle")),
      paste0(num(maximo*f/1e6, 3), " mi t"))),
    span(if (diferencas) "Vermelho: aumento · azul: redução · cinza: zero/sem dado" else if (saff) "Modelo: cinza = zero · SAFF: cinza/pontilhado = sem estimativa espacial confirmada" else "Cinza: zero · pontilhado: sem dado"))
}

# Divisas estaduais locais, com geometria leve para os mapas portuários.
# Usa o mesmo sistema longitude/latitude do fundo do mapa (Plotly scatter).
limites_estaduais_portos <- local({
  cache <- NULL
  cache_arquivo <- NULL
  cache_data <- NULL

  function() {
    raiz <- if (exists("APP_DIR", inherits = TRUE))
      get("APP_DIR", inherits = TRUE)
    else
      getwd()

    arquivo <- file.path(raiz, "01_cadastros", "estados_portos_simplificado.geojson")
    if (!file.exists(arquivo))
      arquivo <- file.path(raiz, "01_cadastros", "estados.geojson")
    if (!file.exists(arquivo)) return(NULL)

    alteracao <- file.info(arquivo)$mtime
    if (!is.null(cache) && identical(arquivo, cache_arquivo) &&
        identical(alteracao, cache_data)) return(cache)

    resultado <- tryCatch({
      colecao <- jsonlite::fromJSON(arquivo, simplifyVector = FALSE)
      if (is.null(colecao$features) || length(colecao$features) != 27L)
        stop("A malha de UFs deve conter 27 geometrias.")

      lon <- numeric()
      lat <- numeric()
      for (uf in colecao$features) {
        geometria <- uf$geometry
        if (is.null(geometria) || is.null(geometria$coordinates)) next
        poligonos <- if (identical(geometria$type, "MultiPolygon"))
          geometria$coordinates
        else if (identical(geometria$type, "Polygon"))
          list(geometria$coordinates)
        else
          list()

        for (poligono in poligonos) {
          # Apenas o contorno exterior de cada componente; mantém divisas sem ruído interno.
          if (!length(poligono)) next
          anel <- poligono[[1L]]
          if (length(anel) < 2L) next
          xy <- do.call(rbind, lapply(anel, function(p) as.numeric(unlist(p))[1:2]))
          if (!is.matrix(xy) || ncol(xy) != 2L) next
          lon <- c(lon, xy[, 1L], NA_real_)
          lat <- c(lat, xy[, 2L], NA_real_)
        }
      }
      if (!length(lon) || any(lon[is.finite(lon)] < -80 | lon[is.finite(lon)] > -25) ||
          any(lat[is.finite(lat)] < -36 | lat[is.finite(lat)] > 8))
        stop("Coordenadas das divisas fora da região do Brasil.")
      list(long = lon, lat = lat)
    }, error = function(e) {
      warning("Divisas estaduais dos portos indisponíveis: ", conditionMessage(e), call. = FALSE)
      NULL
    })

    cache <<- resultado
    cache_arquivo <<- arquivo
    cache_data <<- alteracao
    resultado
  }
})

# Fundo geográfico e pontos locais: mapas funcionam sem serviço de mapas externo.
carregar_fundo_mapa <- function(arquivo) {
  vazio <- data.frame(long = numeric(), lat = numeric(), group = numeric(), region = character())
  d <- tryCatch({
    if (!file.exists(arquivo)) stop("Arquivo do fundo do mapa ausente: www/dados/america_sul.csv. Extraia todas as pastas da atualização.", call. = FALSE)
    z <- ler_csv(arquivo)
    checar_colunas(z, names(vazio), "Fundo do mapa")
    z <- z[names(vazio)]
    for (campo in c("long", "lat", "group")) {
      z[[campo]] <- suppressWarnings(as.numeric(z[[campo]]))
      if (any(!is.finite(z[[campo]]))) stop("Fundo do mapa: coordenadas ou grupos inválidos.", call. = FALSE)
    }
    if (!nrow(z) || any(abs(z$long) > 180 | abs(z$lat) > 90)) stop("Fundo do mapa vazio ou com coordenadas inválidas.", call. = FALSE)
    z
  }, error = function(e) e)
  if (inherits(d, "error")) list(dados = vazio, problemas = conditionMessage(d)) else list(dados = d, problemas = character())
}

carregar_localizacao_complexos <- function(arquivo, arquivo_manual) {
  campos <- c("complexo_id", "complexo_nome", "uf", "latitude", "longitude", "ponto_referencia")
  vazio <- as.data.frame(setNames(rep(list(character()), length(campos)), campos), stringsAsFactors = FALSE)
  problemas <- character()
  z <- tryCatch({
    d <- ler_csv(arquivo, ";")
    checar_colunas(d, campos, "Localização dos complexos")
    if (anyDuplicated(d$complexo_id) || anyDuplicated(d$complexo_nome)) stop("Localização de complexo duplicada.", call. = FALSE)
    d$latitude <- suppressWarnings(as.numeric(d$latitude))
    d$longitude <- suppressWarnings(as.numeric(d$longitude))
    if (any(!is.finite(d$latitude) | !is.finite(d$longitude) | d$latitude < -34 | d$latitude > 6 |
            d$longitude < -75 | d$longitude > -33)) stop("Localização inválida: confira latitude e longitude.", call. = FALSE)
    d[campos]
  }, error = function(e) e)
  if (inherits(z, "error")) { problemas <- conditionMessage(z); z <- vazio }
  # Coordenadas preenchidas no cadastro pelo usuário têm prioridade sobre a referência fornecida.
  if (file.exists(arquivo_manual)) {
    manual <- tryCatch({
      d <- ler_csv(arquivo_manual, ";")
      checar_colunas(d, campos[campos != "ponto_referencia"], "Cadastro manual dos complexos")
      d$latitude <- suppressWarnings(as.numeric(d$latitude)); d$longitude <- suppressWarnings(as.numeric(d$longitude))
      informado <- is.finite(d$latitude) | is.finite(d$longitude)
      d <- d[informado, , drop = FALSE]
      if (anyDuplicated(d$complexo_id) || anyDuplicated(d$complexo_nome) ||
          any(!is.finite(d$latitude) | !is.finite(d$longitude) | d$latitude < -34 | d$latitude > 6 |
              d$longitude < -75 | d$longitude > -33)) stop("Confira as coordenadas preenchidas no cadastro manual.", call. = FALSE)
      d$ponto_referencia <- if ("ponto_referencia" %in% names(d)) texto(d$ponto_referencia, "Ponto cadastrado pelo usuário") else rep("Ponto cadastrado pelo usuário", nrow(d))
      d[campos]
    }, error = function(e) e)
    if (inherits(manual, "error")) problemas <- c(problemas, conditionMessage(manual)) else
      z <- rbind(z[!z$complexo_id %in% manual$complexo_id, , drop = FALSE], manual)
  }
  list(dados = z, problemas = problemas)
}

texto_hover_portos <- function(d, cadastro, referencia, contexto, escopo, cobertura = NULL) {
  if (!nrow(d)) return(character())
  esc <- function(x) as.character(htmltools::htmlEscape(texto(x, "Não informado")))
  quebrar <- function(x) paste(vapply(strwrap(texto(x, "Não informado"), 42), esc, character(1)), collapse = "<br>")

  nome_ref <- cadastro$nome[match(referencia, cadastro$cenario_id)]
  if (!length(nome_ref) || is.na(nome_ref)) nome_ref <- "referência"
  nome_ref_esc <- esc(nome_ref)

  contexto_html <- quebrar(contexto)
  escopo_html <- quebrar(escopo)

  vol_ok <- is.finite(d$valor)
  vol <- ifelse(vol_ok, paste0(num(d$valor, 2), " t · ", num(d$valor / 1e6, 2), " mi t"), "Sem dado disponível")

  eh_ref <- d$cenario_id == referencia
  dif_ok <- is.finite(d$diferenca)
  var_ok <- is.finite(d$variacao_pct)
  sinal_dif <- ifelse(d$diferenca > 0, "+", "")
  sinal_var <- ifelse(d$variacao_pct > 0, "+", "")
  var_txt <- ifelse(var_ok, paste0("Variação: ", sinal_var, num(d$variacao_pct, 2), "%"), esc(d$leitura))
  diferenca <- ifelse(
    eh_ref,
    paste0("Referência: ", nome_ref_esc),
    ifelse(
      dif_ok,
      paste0("Diferença vs. ", nome_ref_esc, ": ", sinal_dif, num(d$diferenca, 2), " t<br>", var_txt),
      "Diferença indisponível neste recorte"
    )
  )

  ano_cad <- texto(cadastro$ano_matriz[match(d$cenario_id, cadastro$cenario_id)], "Não informado")
  ano <- ifelse(d$cenario_id == "antaq_observado", "2023", ano_cad)

  detalhe <- rep("", nrow(d))
  if (!is.null(cobertura) && nrow(cobertura)) {
    j <- match(d$categoria, cobertura$Complexo)
    tem <- !is.na(j)
    if (any(tem)) {
      detalhe[tem] <- paste0(
        "<br>Cobertura do observado: ", num(cobertura$`Cobertura do observado (%)`[j[tem]], 2), "%",
        " · ", cobertura$`Pares comparáveis`[j[tem]], "/", cobertura$`Pares observados`[j[tem]], " pares"
      )
    }
  }

  ponto_html <- vapply(paste("Ponto de referência:", d$ponto_referencia), quebrar, character(1))
  paste0(
    "<b>", esc(d$categoria), " · ", esc(d$uf), "</b><br>",
    esc(d$cenario), " · ano ", esc(ano), "<br><b>Volume: ", vol, "</b><br>", diferenca,
    "<br>", contexto_html, "<br>", escopo_html, detalhe,
    "<br>", ponto_html
  )
}

preparar_portos_visuais <- function(d, localizacao, cadastro, referencia, contexto, escopo, cobertura = NULL) {
  j <- match(as.character(d$categoria), localizacao$complexo_nome)
  d$uf <- texto(localizacao$uf[j], "UF não cadastrada")
  d$latitude <- as.numeric(localizacao$latitude[j]); d$longitude <- as.numeric(localizacao$longitude[j])
  d$ponto_referencia <- texto(localizacao$ponto_referencia[j], "Localização ainda sem cadastro")
  d$tooltip <- texto_hover_portos(d, cadastro, referencia, contexto, escopo, cobertura)
  d
}

grafico_portos_interativo <- function(d, cadastro, ids, altura = 560L, maximo = 12L) {
  p <- grafico_comparativo(d, cadastro, ids, 1e6, "Milhões de toneladas", maximo)
  p$mapping$text <- ggplot2::aes(text = tooltip)$text
  pnl_ggplotly(p, cadastro, altura = altura, filename = "portos_comparacao", legend_y = -0.15)
}

maximo_mapa_portos <- function(d, ids) {
  v <- d$valor[d$cenario_id %in% ids & is.finite(d$valor)]
  if (length(v)) max(v) else 0
}

mapa_portuario <- function(d, id, cor, maximo, fundo, grupo, mensagem = NULL) {
  cor <- cor_referencia_pnl(id, cor)
  w <- plotly::plot_ly()
  adicionar_fundo <- function(fig, df, fillcolor) {
    if (!nrow(df)) return(fig)
    partes <- split(df, df$group)
    xs <- unlist(lapply(partes, function(z) c(z$long, NA_real_)), use.names = FALSE)
    ys <- unlist(lapply(partes, function(z) c(z$lat, NA_real_)), use.names = FALSE)
    plotly::add_trace(fig, x = xs, y = ys, type = "scatter", mode = "lines",
      connectgaps = FALSE, fill = "toself", fillcolor = fillcolor,
      line = list(color = "#d5dfe9", width = .8),
      hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  eh_brasil <- fundo$region == "Brazil"
  w <- adicionar_fundo(w, fundo[!eh_brasil, , drop = FALSE], "#f8fafc")
  w <- adicionar_fundo(w, fundo[eh_brasil, , drop = FALSE], "#eef3f8")
  # Divisas estaduais discretas: desenhadas sobre o fundo e sob os portos.
  uf_linhas <- limites_estaduais_portos()
  if (!is.null(uf_linhas)) {
    w <- plotly::add_trace(
      w, x = uf_linhas$long, y = uf_linhas$lat,
      type = "scatter", mode = "lines", connectgaps = FALSE,
      line = list(color = "#D5DFE9", width = 0.7),
      hoverinfo = "skip", showlegend = FALSE, inherit = FALSE
    )
  }
  z <- d[d$cenario_id == id & is.finite(d$latitude) & is.finite(d$longitude), , drop = FALSE]
  if (nrow(z)) {
    # A área é proporcional ao volume. Apenas zero/ausência usam um símbolo fixo de 6 px.
    size <- ifelse(is.finite(z$valor) & z$valor > 0 & maximo > 0, 52 * sqrt(pmax(z$valor, 0) / maximo), 6)
    symbol <- ifelse(!is.finite(z$valor), "x", ifelse(z$valor == 0, "circle-open", "circle"))
    colors <- ifelse(is.finite(z$valor), cor, "#9aa3b4")
    ordem <- order(z$valor, decreasing = TRUE, na.last = TRUE)
    w <- plotly::add_trace(w, x = z$longitude[ordem], y = z$latitude[ordem], text = z$tooltip[ordem],
      type = "scatter", mode = "markers", hoverinfo = "text", showlegend = FALSE, inherit = FALSE,
      marker = list(size = size[ordem], sizemode = "diameter", symbol = symbol[ordem], color = colors[ordem], opacity = .78,
                    line = list(width = 1.2, color = ifelse(is.finite(z$valor[ordem]) & z$valor[ordem] > 0, "#ffffff", colors[ordem]))))
  }
  if (!nrow(z) && is.null(mensagem)) mensagem <- "Sem complexos localizados neste recorte"
  annotations <- if (!is.null(mensagem)) list(list(x = .5, y = .5, xref = "paper", yref = "paper", text = mensagem,
      showarrow = FALSE, bgcolor = "#ffffffed", borderpad = 10, font = list(size = 12, color = "#607688"))) else NULL
  w <- plotly::layout(w, xaxis = list(range = c(-75, -33), visible = FALSE, constrain = "domain"),
    yaxis = list(range = c(-35, 6), visible = FALSE, scaleanchor = "x", scaleratio = 1),
    plot_bgcolor = "#fcfdff", paper_bgcolor = "#fcfdff", dragmode = "pan", hovermode = "closest",
    hoverlabel = list(bgcolor = "#ffffff", font = list(color = "#252c49", size = 12)),
    margin = list(l = 2, r = 2, t = 4, b = 4), annotations = annotations)
  w <- plotly::config(w, displaylogo = FALSE, scrollZoom = TRUE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"),
    toImageButtonOptions = list(format = "png", filename = paste0("mapa_portos_", id)))
  htmlwidgets::onRender(w, "function(el,x,data){ if(window.pnlVincularMapa) window.pnlVincularMapa(el,data.grupo); }", data = list(grupo = grupo))
}

legenda_bolinhas <- function(maximo) {
  div(class = "map-legend", span("Área das bolinhas = volume. Escala comum:"),
    lapply(c(.1, .5, 1), function(f) span(class = "bubble-key",
      span(class = "bubble", style = paste0("width:", 52 * sqrt(f), "px;height:", 52 * sqrt(f), "px")),
      if (maximo > 0) paste0(num(maximo * f / 1e6, 2), " mi t") else "0 t")),
    span("○ zero · × sem dado"))
}
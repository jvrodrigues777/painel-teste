# Empreendimentos v2 — seletores declarativos, mapas Plotly e apresentação PNL.
# Agrupamento vetorizado: uma passagem para os indicadores e suas coberturas.
emp_agrupar_mapa <- function(d) {
  if (is.null(d) || !nrow(d)) return(data.frame())
  ch <- unique(as.character(d$fisico)); g <- match(d$fisico, ch); n <- length(ch)
  soma <- function(v) {
    if (is.null(dim(v))) v <- matrix(v, ncol = 1L)
    fin <- is.finite(v); vv <- v; vv[!fin] <- 0
    z <- rowsum(vv, g, reorder = FALSE)
    cont <- rowsum(1L * fin, g, reorder = FALSE)
    z[cont == 0] <- NA_real_
    z
  }
  cont <- tabulate(g, nbins = n)
  prim <- match(seq_len(n), g)
  bons <- which(!is.na(d$com_geometria) & d$com_geometria)
  j <- match(seq_len(n), g[bons]); ok <- which(!is.na(j)); prim[ok] <- bons[j[ok]]
  z <- d[prim, , drop = FALSE]
  campos <- c("tu", "tku", "emissao_tco2e", "custo_r", "beta_distancia")
  valores <- as.matrix(d[campos]); ss <- soma(valores)
  for (k in seq_along(campos)) z[[campos[k]]] <- ss[,k]
  cobertura <- sweep(rowsum(1L * is.finite(valores), g, reorder = FALSE), 1L, cont, `/`) * 100
  z$cobertura_tu <- cobertura[,1]; z$cobertura_emissao <- cobertura[,3]
  z$cobertura_custo <- cobertura[,4]; z$cobertura_beta <- cobertura[,5]
  extremo <- function(v, maior = TRUE) {
    ii <- which(is.finite(v))
    ii <- ii[order(v[ii], decreasing = maior)]
    jj <- match(seq_len(n), g[ii]); v[ii[jj]]
  }
  z$km_geometria <- extremo(d$km_geometria)
  valid <- is.finite(d$tu) & is.finite(d$beta_ponderado)
  peso <- ifelse(valid, d$tu, NA_real_)
  p <- as.vector(soma(peso)); bp <- as.vector(soma(peso * d$beta_ponderado))
  z$beta_ponderado <- ifelse(is.finite(p) & p > 0, bp / p, NA_real_)
  fator <- round(d$fator_empreendimento, 6)
  baixo <- extremo(fator, FALSE); alto <- extremo(fator)
  nf <- as.vector(rowsum(as.integer(is.finite(fator)), g, reorder = FALSE))
  classe <- emp_fator_chave(baixo)
  classe[nf > 0 & baixo != alto] <- "Fatores diferentes"
  classe[nf > 0 & nf < cont] <- "Preenchimento parcial"
  classe[nf == 0] <- "Sem informação"
  z$fator_classe <- classe
  z$fator_texto <- emp_fator_rotulo(classe)
  z$fator_empreendimento <- ifelse(nf == cont & baixo == alto, baixo, NA_real_)
  # Tipos normalmente uniformes: so concatena texto nos grupos efetivamente mistos.
  tipo <- as.character(d$tipo_empreendimento)
  presente <- !is.na(tipo) & nzchar(tipo)
  nt <- as.vector(rowsum(as.integer(presente), g, reorder = FALSE))
  u <- unique(data.frame(grupo = g[presente], tipo = tipo[presente], stringsAsFactors = FALSE))
  ts <- u$tipo[match(seq_len(n), u$grupo)]
  multi <- which(tabulate(u$grupo, nbins = n) > 1L)
  if (length(multi)) {
    mistos <- split(u$tipo[u$grupo %in% multi], u$grupo[u$grupo %in% multi])
    for (k in names(mistos)) ts[as.integer(k)] <- paste(mistos[[k]], collapse = " / ")
  }
  ts[nt < cont & nt > 0] <- "Preenchimento parcial"; ts[nt == 0] <- "Sem informação"
  z$tipo_empreendimento <- ts
  rownames(z) <- NULL
  z
}
emp_fator_chave <- function(x) {
  ifelse(is.finite(x), formatC(round(x, 6), format = "f", digits = 6, decimal.mark = "."), "Sem informação")
}
emp_fator_rotulo <- function(x) {
  n <- emp_num(x); out <- as.character(x); ok <- is.finite(n)
  out[ok] <- sub("[.]$", "", sub("0+$", "", formatC(n[ok], format = "f", digits = 6, decimal.mark = ".")))
  gsub(".", ",", out, fixed = TRUE)
}
emp_fator_palette <- function(chaves) {
  fixas <- c("0.850000" = "#13B3A3", "0.950000" = "#D18A32", "1.000000" = "#7A73DC",
             "Fatores diferentes" = "#C15D9A", "Preenchimento parcial" = "#75869B")
  pal <- vapply(chaves, function(k) {
    if (k %in% names(fixas)) return(unname(fixas[k]))
    h <- sum(utf8ToInt(k) * seq_along(utf8ToInt(k))) %% 360
    grDevices::hcl(h = h, c = 60, l = 52)
  }, character(1))
  stats::setNames(pal, chaves)
}
emp_limites_mapa <- function(z, m, geometrias = NULL) {
  if (is.null(m) || !nrow(z)) return(NULL)
  g <- if (!is.null(geometrias)) geometrias else ler_rds_carregamento(file.path(m$diretorio, "geometrias.rds"))
  ix <- z$indice[is.finite(z$indice) & z$indice >= 1 & z$indice <= length(g)]
  xy <- do.call(rbind, g[ix])
  if (is.null(xy) || !nrow(xy)) return(NULL)
  ok <- is.finite(xy[,1]) & is.finite(xy[,2]); xy <- xy[ok, , drop = FALSE]
  if (!nrow(xy)) return(NULL)
  c(range(xy[,1]), range(xy[,2]))
}
emp_map_palette <- function(categorias) {
  if (!length(categorias)) return(character())
  cores <- grDevices::colorRampPalette(c("#929BD3", "#13B3A3", "#D18A32", "#7A73DC", "#487BA8"))(max(1L, length(categorias)))
  stats::setNames(cores, categorias)
}
emp_mapa_interativo <- function(z, m, campo, escala, fundo, estados, contexto, nome, cor, sincronizar, rotulos, revisao_zoom, geometrias = NULL) {
  w <- plotly::plot_ly()
  linhas_fundo <- function(w, df, cor, espessura) {
    if (is.null(df) || !all(c("long", "lat", "group") %in% names(df)) || !nrow(df)) return(w)
    partes <- split(seq_len(nrow(df)), df$group)
    xy <- do.call(rbind, lapply(partes, function(i) rbind(cbind(emp_num(df$long[i]), emp_num(df$lat[i])), c(NA, NA))))
    plotly::add_trace(w, x = xy[,1], y = xy[,2], type = "scatter", mode = "lines", connectgaps = FALSE,
      line = list(color = cor, width = espessura), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
  }
  w <- linhas_fundo(w, fundo, "#D5DFE9", .7)
  w <- linhas_fundo(w, estados, "#C6D2E2", .8)
  bounds <- c(-75, -33, -35, 6)
  sem_dado <- TRUE
  if (nrow(z) && !is.null(m)) {
    geoms <- if (!is.null(geometrias)) geometrias else ler_rds_carregamento(file.path(m$diretorio, "geometrias.rds"))
    ok <- vapply(seq_len(nrow(z)), function(i) {
      k <- z$indice[i]
      if (is.na(k) || k < 1 || k > length(geoms)) return(FALSE)
      g <- geoms[[k]]
      !is.null(g) && is.matrix(g) && nrow(g) > 1 && any(is.finite(g[,1]) & is.finite(g[,2]))
    }, logical(1))
    z <- z[ok, , drop = FALSE]
    if (nrow(z)) {
      coords <- lapply(z$indice, function(k) geoms[[k]])
      xr <- range(unlist(lapply(coords, function(g) g[,1])), finite = TRUE)
      yr <- range(unlist(lapply(coords, function(g) g[,2])), finite = TRUE)
      dx <- max(diff(xr)*.12, .07); dy <- max(diff(yr)*.12, .07)
      bounds <- c(xr + c(-dx, dx), yr + c(-dy, dy))
      categorico <- campo %in% c("tipo_empreendimento", "fator_empreendimento")
      v <- if (campo == "fator_empreendimento") z$fator_classe else z[[campo]]
      if (categorico) {
        validos <- !is.na(v) & !v %in% (if (campo == "fator_empreendimento") "Sem informação" else c("Sem informação", "Preenchimento parcial"))
        classes <- ifelse(validos, as.character(v), "Sem informação")
        paleta <- escala$categorias
        cores <- unname(paleta[classes]); cores[is.na(cores)] <- "#ADB8C8"
        esp <- rep(2.4, nrow(z))
      } else {
        validos <- is.finite(v)
        classes <- ifelse(!validos, "Sem informação", ifelse(v == 0, "Zero", as.character(pmax(1, pmin(8,
          ceiling(8 * sqrt(abs(v) / max(escala$maximo, .Machine$double.eps))))))))
        gradiente <- grDevices::colorRampPalette(c("#AAB1DE", "#7A73DC", "#13B3A3"))(8)
        bin <- suppressWarnings(as.integer(classes))
        cores <- rep("#ADB8C8", nrow(z)); ii <- which(is.finite(bin)); cores[ii] <- gradiente[bin[ii]]
        esp <- ifelse(is.finite(bin), 1.1 + 3 * sqrt(pmax(0, ifelse(is.finite(v), abs(v), 0)) / max(escala$maximo, .Machine$double.eps)), .8)
      }
      sem_dado <- !any(validos)
      esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
      rotulos_campos <- c(tu = "Carga", tku = "TKU", emissao_tco2e = "Emissões",
        custo_r = "Custo completo", beta_distancia = "Parcela β × distância",
        beta_ponderado = "β médio", fator_empreendimento = "Fator", tipo_empreendimento = "Tipo")
      unidade <- switch(campo, tu = "t", tku = "TKU", emissao_tco2e = "tCO₂e", custo_r = "R$", "")
      valor_texto <- if (campo == "fator_empreendimento") emp_fator_rotulo(z$fator_classe) else
        if (campo == "tipo_empreendimento") z$tipo_empreendimento else emp_formatar(z[[campo]], unidade)
      tooltip <- paste0("<b>Link ", esc(z$no), "</b><br>", esc(rotulos_campos[campo]), ": ", esc(valor_texto))
      if (campo != "fator_empreendimento") tooltip <- paste0(tooltip, "<br>Fator: ", esc(z$fator_texto))
      cobertura <- switch(campo, tu = z$cobertura_tu, tku = z$cobertura_tu,
        emissao_tco2e = z$cobertura_emissao, custo_r = z$cobertura_custo, beta_distancia = z$cobertura_beta, NULL)
      if (!is.null(cobertura)) {
        parcial <- is.finite(cobertura) & cobertura > 0 & cobertura < 100
        tooltip[parcial] <- paste0(tooltip[parcial], "<br>Valor parcial")
      }
      conjuntos <- split(seq_len(nrow(z)), classes)
      for (ii in conjuntos) {
        xy <- do.call(rbind, lapply(ii, function(i) rbind(coords[[i]], c(NA_real_, NA_real_))))
        textos <- unlist(lapply(ii, function(i) rep(tooltip[i], nrow(coords[[i]]) + 1L)), use.names = FALSE)
        w <- plotly::add_trace(w, x = xy[,1], y = xy[,2], text = textos, type = "scatter", mode = "lines",
          connectgaps = FALSE, hoverinfo = "text", showlegend = FALSE, inherit = FALSE,
          line = list(color = cores[ii[1]], width = min(4.5, esp[ii[1]]), dash = if (!any(validos[ii])) "dot" else "solid"))
      }
      if (isTRUE(rotulos)) {
        pontos <- do.call(rbind, lapply(seq_along(coords), function(i) {
          g <- coords[[i]]; g <- g[is.finite(g[,1]) & is.finite(g[,2]), , drop = FALSE]
          if (!nrow(g) || !validos[i]) return(NULL)
          data.frame(x = g[ceiling(nrow(g)/2),1], y = g[ceiling(nrow(g)/2),2], i = i)
        }))
        if (!is.null(pontos) && nrow(pontos)) {
          pontos <- head(pontos[!duplicated(paste(round(pontos$x, 1), round(pontos$y, 1))), , drop = FALSE], 35L)
          texto <- if (campo == "fator_empreendimento") emp_fator_rotulo(v[pontos$i]) else if (categorico) as.character(v[pontos$i]) else emp_formatar(v[pontos$i])
          w <- plotly::add_trace(w, x = pontos$x, y = pontos$y, text = texto, type = "scatter", mode = "text",
            textfont = list(size = 10, color = "#283D69"), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
        }
      }
    }
  }
  if (length(escala$bounds) == 4L) bounds <- escala$bounds
  msg <- if (!nrow(z)) "Nenhum trecho encontrado nesta versão" else if (sem_dado) "Indicador sem valores nesta versão · consulte a preparação dos dados" else NULL
  anotacoes <- if (!is.null(msg)) list(list(x = .5, y = .02, xref = "paper", yref = "paper", text = msg,
    showarrow = FALSE, bgcolor = "#fffffff0", font = list(size = 11, color = "#607688"))) else NULL
  w <- plotly::layout(w, xaxis = list(range = bounds[1:2], visible = FALSE, constrain = "domain"),
    yaxis = list(range = bounds[3:4], visible = FALSE, scaleanchor = "x", scaleratio = 1, constrain = "domain"),
    uirevision = revisao_zoom, dragmode = "pan", hovermode = "closest", annotations = anotacoes,
    plot_bgcolor = "#FCFDFF", paper_bgcolor = "#FCFDFF", margin = list(l=0,r=0,t=0,b=0),
    hoverlabel = list(bgcolor = "#FFFFFF", font = list(color = "#283D69", size = 12)))
  w <- plotly::config(w, displaylogo = FALSE, scrollZoom = TRUE,
    modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"),
    toImageButtonOptions = list(format = "png", filename = "empreendimentos_mapa", scale = 2))
  htmlwidgets::onRender(w, "function(el,x,data){
  var C=window.emp2Controller;
  if(!C){
    C=window.emp2Controller={maps:[],view:null,key:null};
    C.live=function(){C.maps=C.maps.filter(function(z){return document.body.contains(z);});return C.maps;};
    C.same=function(a,b){return a&&b&&a.length===b.length&&a.every(function(v,i){return Math.abs(v-b[i])<1e-8;});};
    C.apply=function(z,v){
      if(!window.Plotly||!z.layout||!v)return Promise.resolve();
      var a=z.layout.xaxis&&z.layout.xaxis.range,b=z.layout.yaxis&&z.layout.yaxis.range;
      if(C.same(a,v.slice(0,2))&&C.same(b,v.slice(2,4)))return Promise.resolve();
      z.__empApplying=(z.__empApplying||0)+1;
      return Promise.resolve(Plotly.relayout(z,{'xaxis.range':v.slice(0,2),'yaxis.range':v.slice(2,4),'xaxis.autorange':false,'yaxis.autorange':false})).then(function(){z.__empApplying--;},function(){z.__empApplying--;});
    };
    C.zoom=function(tipo){
      var ms=C.live();if(!ms.length)return;
      var v=tipo==='recorte'?ms[0].__empBounds:[-75,-33,-35,6];
      if(!v)return;C.view=v.slice();
      ms.forEach(function(z){C.apply(z,z.__empSync?v:(tipo==='recorte'?z.__empBounds:v));});
    };
  }
  C.live();C.maps=C.maps.filter(function(z){return z!==el;});C.maps.push(el);
  window.emp2Mapas=C.maps;
  el.__empBounds=data.bounds;el.__empSync=data.sync;el.__empKey=data.key;
  // Replace the callback after every Plotly render. No obsolete global busy lock.
  if(el.__empRelayout&&el.removeListener)el.removeListener('plotly_relayout',el.__empRelayout);
  el.__empRelayout=function(ev){
    if(el.__empApplying||!el.__empSync)return;
    if(!Object.keys(ev).some(function(k){return /^([xy]axis)\\.(range|autorange)/.test(k);}))return;
    var a=el.layout.xaxis.range,b=el.layout.yaxis.range;if(!a||!b)return;
    var v=a.concat(b);if(!v.every(Number.isFinite))return;
    C.view=v.slice();
    C.live().forEach(function(z){if(z!==el&&z.__empSync&&z.__empKey===el.__empKey)C.apply(z,v);});
  };
  el.on('plotly_relayout',el.__empRelayout);
  if(C.key!==data.key){C.key=data.key;C.view=data.bounds.slice();}
  var v=data.sync?(C.view||data.bounds):data.bounds;
  C.apply(el,v);
}
",
    data = list(bounds = bounds, sync = isTRUE(sincronizar), key = revisao_zoom))
}

registrar_empreendimentos <- function(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, pasta) {
  nome <- function(ids) {
    ids <- as.character(ids); if (!length(ids)) return(character())
    cad <- cadastro(); x <- as.character(cad$nome[match(ids, cad$cenario_id)])
    ruim <- is.na(x) | !nzchar(x); x[ruim] <- ids[ruim]; x
  }
  cor <- function(ids) {
    x <- as.character(cadastro()$cor[match(ids, cadastro()$cenario_id)])
    x[is.na(x) | !nzchar(x)] <- "#929BD3"; x
  }
  base <- reactive({ req(identical(input$pagina, "empreendimentos")); revisao(); emp_ler_cadastro(pasta) })
  opcoes <- function(placeholder) list(plugins = list("remove_button"), placeholder = placeholder)
  # renderUI entrega as opções junto com a interface, inclusive após o login.
  output$emp_modos_ui <- renderUI({
    modos <- sort(unique(base()$cadastro$modal))
    selectizeInput("emp_modo", "Modos do empreendimento", choices = modos, multiple = TRUE,
      selected = intersect(emp_ids(isolate(input$emp_modo)), modos), options = opcoes("Todos · selecione um ou mais modos"))
  })
  output$emp_codigos_ui <- renderUI({
    cad <- emp_selecionar(base(), input$emp_modo)$cadastro
    choices <- stats::setNames(cad$codigo_pnl, paste(cad$codigo_pnl, cad$empreendimento, sep = " · "))
    selectizeInput("emp_codigo", "Empreendimentos", choices = choices, multiple = TRUE,
      selected = intersect(emp_ids(isolate(input$emp_codigo)), cad$codigo_pnl),
      options = opcoes("Todos do recorte · digite para pesquisar"))
  })
  output$emp_versoes_ui <- renderUI({
    ids <- emp_ids(selecionados()); req(length(ids) > 0L)
    atual <- intersect(emp_ids(isolate(input$emp_versoes)), ids)
    if (!length(atual)) atual <- ids
    selectizeInput("emp_versoes", "Versões em comparação", choices = stats::setNames(ids, nome(ids)),
      selected = atual, multiple = TRUE, options = opcoes("Selecione as versões"))
  })
  versoes <- reactive({ ids <- intersect(emp_ids(input$emp_versoes), emp_ids(selecionados())); req(length(ids) > 0L); ids })
  output$emp_referencia_ui <- renderUI({
    ids <- versoes(); ref <- intersect(emp_ids(isolate(input$emp_referencia)), ids)
    if (!length(ref)) ref <- intersect(emp_ids(referencia()), ids)
    selectInput("emp_referencia", "Referência das variações", choices = stats::setNames(ids, nome(ids)), selected = if (length(ref)) ref[1] else ids[1])
  })
  seletor_mapa <- function(id_input, titulo, direita = FALSE) {
    ids <- versoes(); atual <- intersect(emp_ids(isolate(input[[id_input]])), ids)
    padrao <- if (direita && length(ids) > 1L) tail(ids, 1) else ids[1]
    selectInput(id_input, titulo, choices = stats::setNames(ids, nome(ids)), selected = if (length(atual)) atual[1] else padrao)
  }
  output$emp_mapa_a_seletor <- renderUI(seletor_mapa("emp_mapa_a", "Versão · mapa esquerdo"))
  output$emp_mapa_b_seletor <- renderUI(seletor_mapa("emp_mapa_b", "Versão · mapa direito", TRUE))
  observeEvent(input$emp_limpar, {
    updateSelectizeInput(session, "emp_modo", selected = character())
    updateSelectizeInput(session, "emp_codigo", selected = character())
    updateSelectizeInput(session, "emp_grupo", selected = character())
  })
  filtros <- shiny::debounce(reactive(list(
    modos = sort(emp_ids(input$emp_modo)), codigos = sort(emp_ids(input$emp_codigo)),
    grupos = sort(emp_ids(input$emp_grupo)))), millis = 120)
  recorte <- reactive(emp_selecionar(base(), filtros()$modos, filtros()$codigos))
  manifestos <- reactive({
    req(identical(input$pagina, "empreendimentos")); revisao()
    manifestos_carregamentos(pasta, versoes())
  })
  # Cache por sessao/cenario/grupo: trocar empreendimento nao refaz os calculos da rede.
  dados_base <- shiny::bindCache(reactive({
    ms <- manifestos(); out <- list(); problemas <- ms$problemas; avisos <- list()
    for (id in versoes()) {
      if (is.null(ms$dados[[id]])) next
      z <- tryCatch(emp_recorte(ms$dados[[id]], unique(base()$associacao$fisico),
        filtros()$grupos, pasta, id), error = function(e) e)
      if (inherits(z, "error")) problemas[id] <- conditionMessage(z)
      else { out[[id]] <- z; avisos[[id]] <- attr(z, "avisos") }
    }
    list(dados = out, problemas = problemas, avisos = avisos)
  }), versoes(), filtros()$grupos, revisao(),
    lapply(manifestos()$dados, function(m) list(m$diretorio, m$assinatura)), cache = "session")
  dados <- reactive({
    shiny::req(identical(input$pagina, "empreendimentos"))
    ds <- dados_base(); ch <- recorte()$chaves
    for (id in names(ds$dados)) {
      d <- ds$dados[[id]]
      ds$dados[[id]] <- d[d$fisico %in% ch, , drop = FALSE]
      n <- sum(!ds$dados[[id]]$sqlite_encontrado)
      aviso <- ds$avisos[[id]]
      aviso <- aviso[!grepl("links sem correspondencia|fatores negativos", aviso)]
      if (n) aviso <- c(aviso, paste(n, "links sem SQLite neste recorte."))
      ds$avisos[[id]] <- aviso
    }
    ds
  })
  resumo <- reactive({
    ds <- dados(); esperado <- recorte()$chaves
    d <- do.call(rbind, lapply(versoes(), function(id) emp_resumir(ds$dados[[id]], id, esperado, ds$problemas[id])))
    d$cenario <- nome(d$cenario_id)
    ref <- match(input$emp_referencia, d$cenario_id)
    for (campo in c("tku", "tu_max", "extensao_km", "emissao_tco2e", "custo_r")) {
      v <- if (length(ref) == 1 && !is.na(ref)) d[[campo]][ref] else NA_real_
      d[[paste0("var_", campo)]] <- if (is.finite(v) && v != 0) 100 * (d[[campo]] / v - 1) else NA_real_
    }
    d
  })
  contexto <- reactive({
    cad <- recorte()$cadastro
    if (!nrow(cad)) return("Nenhum empreendimento no recorte")
    if (nrow(cad) == 1L) return(paste(cad$codigo_pnl, cad$empreendimento, sep = " · "))
    paste(nrow(cad), "empreendimentos selecionados")
  })
  output$emp_contexto <- renderUI({
    gs <- emp_ids(input$emp_grupo)
    div(class = "emp-contexto", h3(contexto()),
      span(paste(if (length(emp_ids(input$emp_modo))) paste(emp_ids(input$emp_modo), collapse = " · ") else "Todos os modos",
        if (length(gs)) paste(gs, collapse = " + ") else "Todos os grupos de carga", sep = "  |  ")))
  })
  par <- reactive({
    ids <- versoes(); a <- intersect(emp_ids(input$emp_mapa_a), ids); b <- intersect(emp_ids(input$emp_mapa_b), ids)
    c(if (length(a)) a[1] else ids[1], if (length(b)) b[1] else tail(ids, 1))
  })
  output$emp_cartoes <- renderUI({
    d <- resumo()
    div(class = "emp-cenarios", lapply(seq_along(par()), function(k) {
      id <- par()[k]; z <- d[d$cenario_id == id, , drop = FALSE]
      if (!nrow(z)) return(NULL)
      bg <- if (k == 1L) "linear-gradient(120deg,#E9EDFF,#F2F4FF)" else "linear-gradient(120deg,#D5F3ED,#EDF9F6)"
      div(class = "emp-cenario", style = paste0("background:", bg),
        div(class = "emp-cenario-nome", span(nome(id)), span(class = "emp-pill", if (length(emp_ids(input$emp_referencia)) == 1L && id == input$emp_referencia) "Referência" else "Comparação")),
        div(class = "emp-cenario-dados",
          div(div(class = "emp-kpi-label", "Trabalho de transporte"), div(class = "emp-kpi-value", emp_formatar(z$tku, "TKU"))),
          div(div(class = "emp-kpi-label", "Extensão física"), div(class = "emp-kpi-value", emp_formatar(z$extensao_km, "km"))),
          div(div(class = "emp-kpi-label", "TU · trecho mais carregado"), div(class = "emp-kpi-value", emp_formatar(z$tu_max, "t"))),
          div(div(class = "emp-kpi-label", "Emissões"), div(class = "emp-kpi-value", emp_formatar(z$emissao_tco2e, "tCO₂e"))),
          if (is.finite(z$custo_r)) div(div(class = "emp-kpi-label", "Custo completo"), div(class = "emp-kpi-value", emp_formatar(z$custo_r, "R$"))),
          div(div(class = "emp-kpi-label", "Parcela β × distância"), div(class = "emp-kpi-value", emp_formatar(z$beta_distancia)))),
        div(class = "emp-kpi-sub", paste0(z$links_fisicos, " trechos",
          if (any(c(z$volumes_cobertura_pct, z$emissao_cobertura_links_pct) < 100, na.rm = TRUE)) " · dados parciais" else "")))
    }))
  })
  agrupados <- reactive({
    ids <- unique(par()); ds <- dados()$dados
    stats::setNames(lapply(ids, function(id) emp_agrupar_mapa(ds[[id]])), ids)
  })
  mapas <- reactive(unname(agrupados()[par()]))
  geometrias <- reactive({
    ms <- manifestos()$dados; ids <- unique(par())
    stats::setNames(lapply(ids, function(id) {
      m <- ms[[id]]
      if (is.null(m)) NULL else ler_rds_carregamento(file.path(m$diretorio, "geometrias.rds"))
    }), ids)
  })
  limites <- reactive({
    ids <- unique(par()); ms <- manifestos()$dados
    bs <- lapply(ids, function(id) emp_limites_mapa(agrupados()[[id]], ms[[id]], geometrias()[[id]]))
    bs <- Filter(Negate(is.null), bs)
    if (!length(bs)) return(c(-75,-33,-35,6))
    xr <- range(unlist(lapply(bs, function(b) b[1:2])))
    yr <- range(unlist(lapply(bs, function(b) b[3:4])))
    c(xr + c(-1,1) * max(diff(xr)*.12,.07), yr + c(-1,1) * max(diff(yr)*.12,.07))
  })
  escala <- reactive({
    req(input$emp_metrica)
    mapas_atual <- mapas()
    bounds <- limites()
    if (input$emp_metrica %in% c("tipo_empreendimento", "fator_empreendimento")) {
      campo <- if (input$emp_metrica == "fator_empreendimento") "fator_classe" else "tipo_empreendimento"
      cats <- sort(unique(unlist(lapply(mapas_atual, function(d) if (nrow(d)) d[[campo]] else character()))))
      cats <- setdiff(cats, "Sem informação")
      pal <- if (input$emp_metrica == "fator_empreendimento") emp_fator_palette(cats) else
        emp_map_palette(setdiff(cats, "Preenchimento parcial"))
      list(categorias = pal, maximo = 0, bounds = bounds)
    } else {
      v <- unlist(lapply(mapas_atual, function(d) if (nrow(d)) d[[input$emp_metrica]] else numeric()))
      list(maximo = if (any(is.finite(v))) max(abs(v[is.finite(v)])) else 0,
        categorias = character(), bounds = bounds)
    }
  })
  estados <- reactive({ revisao(); emp_estados(pasta) })
  titulo <- function(k) {
    z <- resumo(); id <- par()[k]; z <- z[z$cenario_id == id, , drop = FALSE]
    tagList(h4(nome(id)), div(class = "emp-map-sub", if (nrow(z)) paste0(z$links_fisicos, " trechos físicos · ", contexto()) else contexto()))
  }
  output$emp_titulo_a <- renderUI(titulo(1L)); output$emp_titulo_b <- renderUI(titulo(2L))
  output$emp_mapa_a_ui <- renderUI({
    if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput("emp_mapa_a_plot", height = "480px") else div("Instale plotly para visualizar os mapas interativos.")
  })
  output$emp_mapa_b_ui <- renderUI({
    if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput("emp_mapa_b_plot", height = "480px") else div("Instale plotly para visualizar os mapas interativos.")
  })
  if (requireNamespace("plotly", quietly = TRUE)) {
    desenhar <- function(k) {
      id <- par()[k]; z <- mapas()[[k]]
      if (is.null(z)) z <- data.frame()
      emp_mapa_interativo(z, manifestos()$dados[[id]], input$emp_metrica, escala(), fundo_mapa(), estados(),
        contexto(), nome(id), cor(id), input$emp_sincronizar, input$emp_rotulos,
        paste(c(filtros()$codigos, filtros()$modos, par(), as.character(revisao())), collapse = "|"), geometrias()[[id]])
    }
    output$emp_mapa_a_plot <- plotly::renderPlotly(desenhar(1L))
    output$emp_mapa_b_plot <- plotly::renderPlotly(desenhar(2L))
  }
  output$emp_fatores <- DT::renderDT({
    req(isTRUE(input$emp_expandir_fatores))
    partes <- lapply(unique(par()), function(id) {
      z <- agrupados()[[id]]
      if (!nrow(z)) return(NULL)
      ix <- split(seq_len(nrow(z)), z$fator_classe)
      do.call(rbind, lapply(names(ix), function(cl) {
        k <- ix[[cl]]
        data.frame(Versão = nome(id), Fator = if (is.finite(emp_num(cl))) emp_fator_rotulo(cl) else cl,
          `Trechos físicos` = length(k), `Extensão (km)` = emp_soma(z$km_geometria[k]),
          TKU = emp_soma(z$tku[k]), `Emissões (tCO₂e)` = emp_soma(z$emissao_tco2e[k]),
          `Custo completo (R$)` = emp_soma(z$custo_r[k]), `Parcela β × distância` = emp_soma(z$beta_distancia[k]),
          check.names = FALSE)
      }))
    })
    tabela(do.call(rbind, Filter(Negate(is.null), partes)))
  })
  output$emp_legenda <- renderUI({
    esc <- escala()
    div(class = "emp-legenda",
      if (input$emp_metrica %in% c("tipo_empreendimento", "fator_empreendimento")) lapply(names(esc$categorias), function(nm)
        span(tags$i(style = paste0("border-color:", esc$categorias[nm])), if (input$emp_metrica == "fator_empreendimento" && is.finite(emp_num(nm))) emp_fator_rotulo(nm) else nm))
      else tagList(span(tags$i(style = "border-color:#AAB1DE"), "Menor valor"), span(tags$i(style = "border-color:#13B3A3"), "Maior valor · escala comum")),
      span(tags$i(style = "border-color:#ADB8C8;border-top-style:dotted"), "Sem informação"))
  })
  grafico <- function(campo, unidade, vazio) {
    d <- resumo(); d <- d[match(versoes(), d$cenario_id), , drop = FALSE]
    valor <- d[[campo]]
    if (!any(is.finite(valor))) return(ggplot2::ggplot() + ggplot2::annotate("text", x = .5, y = .5,
      label = paste(strwrap(vazio, 32), collapse = "\n"), size = 3.2, colour = "#7B8AA4") + ggplot2::theme_void())
    maximo <- max(abs(valor[is.finite(valor)])); div <- if (maximo >= 1e9) 1e9 else if (maximo >= 1e6) 1e6 else if (maximo >= 1e4) 1e3 else 1
    d$valor_plot <- valor / div; d$rotulo <- emp_formatar(valor, unidade)
    d$cenario <- factor(d$cenario, levels = rev(nome(versoes())))
    cores <- stats::setNames(cor(versoes()), nome(versoes()))
    ggplot2::ggplot(d, ggplot2::aes(x = valor_plot, y = cenario, fill = cenario)) +
      ggplot2::geom_col(width = .48, na.rm = TRUE) + ggplot2::geom_text(ggplot2::aes(label = rotulo), hjust = -.08, size = 3.2, na.rm = TRUE) +
      ggplot2::scale_fill_manual(values = cores, guide = "none") +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0,.65))) +
      ggplot2::labs(x = NULL, y = NULL) + ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_text(colour = "#607688"), plot.margin = ggplot2::margin(5,12,5,0))
  }
  custo_completo <- reactive(any(is.finite(resumo()$custo_r)))
  output$emp_graf_emissoes <- renderPlot(grafico("emissao_tco2e", "tCO₂e", "Nenhuma estimativa disponível para este recorte. Consulte a cobertura dos fatores."))
  output$emp_graf_distancia <- renderPlot(grafico("extensao_km", "km", "Sem extensão disponível nesta rede."))
  output$emp_custo_subtitulo <- renderUI({
    if (custo_completo()) span("R$") else span("Somente a parcela β × distância")
  })
  output$emp_graf_custos <- renderPlot({
    if (custo_completo()) grafico("custo_r", "R$", "Sem custo completo no recorte.")
    else grafico("beta_distancia", "", "Nenhum valor de β × distância disponível neste recorte.")
  })
  tabela_resumo <- reactive({
    d <- resumo()
    data.frame(Versão = d$cenario, `Extensão (km)` = round(d$extensao_km,2), `TU máxima (mi t)` = round(d$tu_max / 1e6,3),
      `TKU (bilhões)` = round(d$tku / 1e9,3), `Emissões (mil tCO₂e)` = round(d$emissao_tco2e / 1e3,3), `Custo (R$ milhões)` = round(d$custo_r / 1e6,3),
      `Parcela β × distância` = round(d$beta_distancia,2), Estado = d$estado,
      `Cobertura TU (%)` = round(d$volumes_cobertura_pct,1),
      `Cobertura TKU (%)` = round(d$tku_cobertura_pct,1),
      `Cobertura emissões por link (%)` = round(d$emissao_cobertura_links_pct,1),
      `Cobertura emissões no TKU conhecido (%)` = round(d$emissao_cobertura_tku_pct,1),
      `Cobertura custo completo (%)` = round(d$custo_cobertura_pct,1),
      `Cobertura β (%)` = round(d$beta_cobertura_pct,1),
      `Links sem SQLite` = d$links_sem_sqlite,
      `Variação TKU (%)` = round(d$var_tku,1), `Trechos encontrados (%)` = round(d$cobertura_pct,1),
      `Fatores preenchidos (%)` = round(d$fatores_preenchidos_pct,1), check.names = FALSE)
  })
  tabela <- function(d) {
    if (is.null(d)) d <- data.frame()
    w <- DT::datatable(d, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 8, dom = "tip", columnDefs = list(list(targets = "_all", defaultContent = "—")),
      language = list(emptyTable = "Nenhum resultado neste recorte", zeroRecords = "Nenhum registro encontrado",
        info = "Mostrando _START_ a _END_ de _TOTAL_ registros", infoEmpty = "Nenhum registro", paginate = list(previous = "Anterior", "next" = "Próxima"))))
    nums <- names(d)[vapply(d, is.numeric, logical(1))]
    if (length(nums)) w <- DT::formatRound(w, columns = nums, digits = 2, mark = ".", dec.mark = ",")
    w
  }
  output$emp_tabela <- DT::renderDT({
    d <- tabela_resumo()
    manter <- !grepl("^Cobertura|^Links sem SQLite|^Fatores preenchidos|^Trechos encontrados", names(d))
    tabela(d[, manter, drop = FALSE])
  })
  por_empreendimento <- reactive({
    req(isTRUE(input$emp_expandir_detalhe))
    cad <- recorte()$cadastro; assoc <- recorte()$associacao; ds <- dados()$dados
    linhas <- lapply(seq_len(nrow(cad)), function(i) {
      ch <- assoc$fisico[assoc$codigo_pnl == cad$codigo_pnl[i]]
      do.call(rbind, lapply(versoes(), function(id) {
        d <- ds[[id]]; z <- if (!is.null(d) && nrow(d)) d[d$fisico %in% ch, , drop = FALSE] else data.frame()
        r <- emp_resumir(z, id, ch)
        data.frame(Empreendimento = paste(cad$codigo_pnl[i], cad$empreendimento[i], sep = " · "), Modo = cad$modal[i], Versão = nome(id),
          `Extensão (km)` = r$extensao_km, TKU = r$tku, `Emissões (tCO₂e)` = r$emissao_tco2e, `Custo (R$)` = r$custo_r,
          `Parcela β × distância` = r$beta_distancia, Estado = r$estado,
          `Cobertura TU (%)` = r$volumes_cobertura_pct,
          `Cobertura emissões (%)` = r$emissao_cobertura_links_pct,
          `Cobertura custo (%)` = r$custo_cobertura_pct,
          `Cobertura (%)` = r$cobertura_pct, check.names = FALSE)
      }))
    })
    if (length(linhas)) do.call(rbind, linhas) else data.frame()
  })
  output$emp_por_empreendimento <- DT::renderDT(tabela(por_empreendimento()))
  links <- reactive({
    ds <- dados()$dados; assoc <- recorte()$associacao; cad <- recorte()$cadastro
    partes <- lapply(names(ds), function(id) {
      d <- ds[[id]]; if (!nrow(d)) return(NULL)
      nomes <- stats::setNames(paste(cad$codigo_pnl,cad$empreendimento,sep=" · "), cad$codigo_pnl)
      por_link <- lapply(split(assoc$codigo_pnl, assoc$fisico), function(cod) paste(nomes[unique(cod)],collapse=" / "))
      data.frame(Empreendimento = unlist(por_link[d$fisico], use.names = FALSE), Versão = nome(id),
        Link = d$no, Origem = d$from, Destino = d$to, `Extensão (km)` = d$km_geometria,
        `Carga no sentido (t)` = d$tu, TKU = d$tku, `Emissões (tCO₂e)` = d$emissao_tco2e,
        `Custo (R$)` = d$custo_r, `Parcela β × distância` = d$beta_distancia, `SQLite encontrado` = d$sqlite_encontrado, Tipo = d$tipo_empreendimento, Fator = d$fator_empreendimento, check.names = FALSE)
    })
    partes <- Filter(Negate(is.null), partes)
    if (length(partes)) do.call(rbind, partes) else data.frame()
  })
  output$emp_links <- DT::renderDT({ req(isTRUE(input$emp_expandir_links)); tabela(links()) })
  output$emp_qualidade <- renderUI({
    d <- resumo(); ds <- dados()
    tags$details(class = "emp-qualidade", tags$summary("Cobertura dos dados e avisos"),
      if (length(ds$problemas)) lapply(names(ds$problemas), function(id) p(strong(nome(id)), ": ", ds$problemas[id])),
      lapply(names(ds$avisos), function(id) if (length(ds$avisos[[id]])) p(strong(nome(id)), ": ", paste(ds$avisos[[id]],collapse=" "))),
      if (any(d$cobertura_pct < 100, na.rm = TRUE)) p("Há versões com apenas parte dos trechos associados. Confira a cobertura antes de comparar."),
      if (is.null(estados())) p("Divisas estaduais não encontradas. A preparação da meta_v01 tenta localizar a mesma malha usada em Ferrovias."),
      lapply(seq_len(nrow(d)), function(k) p(strong(d$cenario[k]), ": cobertura dos links — TU ",
        emp_formatar(d$volumes_cobertura_pct[k], "%", FALSE, 1), "; emissões ",
        emp_formatar(d$emissao_cobertura_links_pct[k], "%", FALSE, 1), "; custo completo ",
        emp_formatar(d$custo_cobertura_pct[k], "%", FALSE, 1), "; parcela β ",
        emp_formatar(d$beta_cobertura_pct[k], "%", FALSE, 1))),
      p("Totais somam somente valores disponíveis; ausentes não são zero. TU máxima considera os sentidos conhecidos. Compare a cobertura antes de interpretar variações."),
      p("Emissões de circulação: GTYPE 1 rodoviário; 2 ferroviário; 4/17 cabotagem; 15/16 hidrovias. Operações de terminais sem fator próprio ficam indisponíveis quando têm carga."),
      p("Custo completo exige valores por link e grupo. Na ausência deles, o gráfico mostra somente a parcela β × distância, sem rotulá-la como custo completo ou benefício."))
  })
  output$emp_baixar_resumo <- downloadHandler(filename = function() "empreendimentos_comparacao.csv",
    content = function(file) write.csv2(tabela_resumo(), file, row.names = FALSE, na = "", fileEncoding = "UTF-8"))
  output$emp_baixar_links <- downloadHandler(filename = function() "empreendimentos_links.csv",
    content = function(file) write.csv2(links(), file, row.names = FALSE, na = "", fileEncoding = "UTF-8"))
  invisible(NULL)
}

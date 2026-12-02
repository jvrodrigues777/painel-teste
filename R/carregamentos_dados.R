# Rede completa do modelo. Preparação fora do Shiny; valores nunca são
# recalculados a partir do desenho simplificado.
versao_cache_carregamentos <- 1L
versao_campos_102 <- "campos102_v1"
cores_modos_carregamentos <- c("Rodoviário" = "#D37D0B", "Ferroviário" = "#008000",
  "Hidroviário/Marítimo" = "#4F81BD", "Outro" = "#808080")

modo_carregamento <- function(gtype) {
  out <- rep("Outro", length(gtype))
  out[gtype %in% c("1")] <- "Rodoviário"
  out[gtype %in% c("2", "13")] <- "Ferroviário"
  out[gtype %in% c("4", "6", "7", "12", "15", "16", "17", "18")] <- "Hidroviário/Marítimo"
  out
}

origem_carregamento <- function(pasta, id) {
  manual <- file.path(pasta, "01_cadastros", "redes_carregamento.csv")
  if (!file.exists(manual)) return(arquivo_rede_ferro(pasta, id))
  d <- ler_csv(manual, ";")
  checar_colunas(d, c("cenario_id", "arquivo", "camada"), "Cadastro de redes de carregamento")
  if (anyDuplicated(d$cenario_id)) stop("Cenário duplicado em redes_carregamento.csv.", call. = FALSE)
  j <- match(id, d$cenario_id)
  if (is.na(j)) return(arquivo_rede_ferro(pasta, id))
  caminho <- texto(d$arquivo[j], "")
  if (!grepl("^([A-Za-z]:[/\\\\]|/|\\\\\\\\)", caminho)) caminho <- file.path(pasta, caminho)
  if (!file.exists(caminho)) stop("Rede não encontrada: ", caminho, call. = FALSE)
  list(arquivo = normalizePath(caminho, winslash = "/"), camada = texto(d$camada[j], "links"))
}

carregamento_raiz <- function(pasta, id) file.path(pasta, "02_cenarios", id,
  "02_processados", "rede", "carregamentos")

gravar_rds_carregamento <- function(objeto, arquivo) {
  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("carregamento_", tmpdir = dirname(arquivo))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(objeto, tmp, compress = TRUE)
  if (.Platform$OS.type == "windows" && file.exists(arquivo)) unlink(arquivo)
  if (!file.rename(tmp, arquivo)) stop("Não foi possível gravar ", arquivo, call. = FALSE)
}

resumo_vetor_carregamento <- function(meta, v, campo) {
  do.call(rbind, lapply(names(cores_modos_carregamentos), function(m) {
    i <- which(meta$modo == m); a <- v[i]; finito <- is.finite(a)
    data.frame(campo = campo, modo = m, links = length(i), com_fluxo = sum(finito & a > 0),
      ausentes = sum(!finito), maximo = if (any(finito)) max(a[finito]) else NA_real_,
      soma_passagens = if (any(finito)) sum(a[finito]) else NA_real_, stringsAsFactors = FALSE)
  }))
}

preparar_carregamento <- function(pasta, id, tolerancia_m = 500, forcar = FALSE) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Instale sf.", call. = FALSE)
  if (!is.finite(tolerancia_m) || tolerancia_m < 0) stop("Tolerância de desenho inválida.", call. = FALSE)
  origem <- origem_carregamento(pasta, id)
  produtos <- produtos_rede_ferro(pasta)
  assinatura <- paste(versao_cache_carregamentos, versao_campos_102,
    assinatura_ferro(c(origem$arquivo, file.path(pasta, "01_cadastros", "produtos_portuarios.csv"))),
    origem$camada, tolerancia_m, sep = "|")
  raiz <- carregamento_raiz(pasta, id)
  manifest_path <- file.path(raiz, "manifesto.rds")
  anterior <- if (file.exists(manifest_path)) tryCatch(readRDS(manifest_path), error = function(e) NULL) else NULL
  if (!forcar && !is.null(anterior) && identical(anterior$assinatura, assinatura) &&
      all(file.exists(file.path(raiz, anterior$geracao, c("links.rds", "geometrias.rds", "resumos.rds",
        paste0("volumes/", anterior$campos$campo, ".rds")))))) return(list(status = "Já preparado", manifesto = anterior))

  message("Preparando rede completa: ", id, " · camada ", origem$camada)
  z <- sf::st_read(origem$arquivo, layer = origem$camada, quiet = TRUE, int64_as_string = TRUE)
  checar_colunas(z, c("NO", "FROMNODENO", "TONODENO", "GTYPE", "T_TOTAL", "LINK_NAME", "LINK_TYPE"), paste("Rede", id))
  if (!nrow(z)) stop("A camada de links está vazia.", call. = FALSE)
  if (is.na(sf::st_crs(z))) stop("Rede sem CRS declarado. Defina o CRS no SIG.", call. = FALSE)
  a <- sf::st_drop_geometry(z)
  meta <- data.frame(no = as.character(a$NO), from = as.character(a$FROMNODENO),
    to = as.character(a$TONODENO), gtype = as.character(a$GTYPE),
    nome = texto(a$LINK_NAME, "Sem nome"), tipo = texto(a$LINK_TYPE, "Sem tipo"),
    typeno = if ("TYPENO" %in% names(a)) as.character(a$TYPENO) else rep(NA_character_, nrow(a)),
    stringsAsFactors = FALSE)
  for (c in c("no", "from", "to")) if (any(is.na(meta[[c]]) | !nzchar(trimws(meta[[c]]))))
    stop("Preencha NO, FROMNODENO e TONODENO em todos os links.", call. = FALSE)
  meta$chave <- paste(meta$no, meta$from, meta$to, sep = "|")
  if (anyDuplicated(meta$chave)) stop("Chave direcional NO + FROMNODENO + TONODENO duplicada.", call. = FALSE)
  meta$modo <- modo_carregamento(meta$gtype)
  meta$indice <- seq_len(nrow(meta))
  geom <- sf::st_geometry(z)
  tipo_geo <- as.character(sf::st_geometry_type(geom))
  meta$com_geometria <- !sf::st_is_empty(geom) & tipo_geo %in% c("LINESTRING", "MULTILINESTRING")
  meta$km_geometria <- NA_real_
  i <- which(meta$com_geometria)
  if (length(i)) meta$km_geometria[i] <- as.numeric(sf::st_length(sf::st_transform(geom[i], 4326))) / 1000
  # A simplificação altera só o desenho. Comprimentos vêm da geometria original.
  leves <- rep(list(matrix(numeric(), ncol = 2)), nrow(meta))
  vertices_antes <- vertices_depois <- 0L
  if (length(i)) {
    g <- sf::st_transform(geom[i], 4326)
    vertices_antes <- sum(vapply(g, function(x) nrow(coordenadas_link_ferro(x)), integer(1)))
    if (tolerancia_m > 0) {
      simples <- tryCatch(sf::st_transform(sf::st_simplify(sf::st_transform(g, 5880),
        dTolerance = tolerancia_m, preserveTopology = TRUE), 4326), error = function(e) NULL)
      if (!is.null(simples)) {
        ruins <- sf::st_is_empty(simples) | !as.character(sf::st_geometry_type(simples)) %in% c("LINESTRING", "MULTILINESTRING")
        simples[ruins] <- g[ruins]
        g <- simples
      }
    }
    leves[i] <- lapply(g, function(x) round(coordenadas_link_ferro(x), 6))
    vertices_depois <- sum(vapply(leves[i], nrow, integer(1)))
  }
  rm(z, geom); gc(FALSE)

  campos <- data.frame(campo = "TOTAL", original = "T_TOTAL", rotulo = "Carregamento total",
    grupo = "Todos", produto_id = "", stringsAsFactors = FALSE)
  for (g in grupos_ferro) if (paste0("T_", g) %in% names(a))
    campos <- rbind(campos, data.frame(campo = paste0("G_", g), original = paste0("T_", g),
      rotulo = paste("Total", g), grupo = g, produto_id = ""))
  normalizados <- normalizar_ferro(names(a))
  pnorm <- normalizar_ferro(produtos$produto)
  pnorm[produtos$produto_id == "103"] <- "cafechamate"
  for (j in seq_len(nrow(produtos))) {
    k <- which(normalizados == pnorm[j])
    if (length(k) > 1) stop("Colunas ambíguas para ", produtos$produto[j], call. = FALSE)
    if (length(k)) campos <- rbind(campos, data.frame(campo = paste0("P_", produtos$produto_id[j]),
      original = names(a)[k], rotulo = produtos$produto[j], grupo = produtos$perfil[j],
      produto_id = produtos$produto_id[j]))
  }
  # Campo adicional explicitamente previsto no 102 (nao e calculado por soma).
  norm_camv <- normalizar_ferro(names(a))
  k_camv <- which(norm_camv %in% c("camv", "tcamv", "caminhoesvazios", "tcaminhoesvazios",
    "caminhaovazio", "tcaminhaovazio", "caminhoesvazioscamv") |
    grepl("caminh.*vazi", norm_camv))
  if (length(k_camv) > 1L) stop("Mais de uma coluna de caminhoes vazios. Confira a rede.", call. = FALSE)
  if (length(k_camv) == 1L) campos <- rbind(campos, data.frame(campo = "P_CAMV",
    original = names(a)[k_camv], rotulo = "Caminhões vazios", grupo = "CAMV", produto_id = "CAMV"))
  # Exportações legadas podem ter passageiros e caminhões vazios. Só entram os
  # produtos de carga presentes no cadastro, além dos totais já fornecidos.
  dir.create(raiz, recursive = TRUE, showWarnings = FALSE)
  stage <- tempfile("preparando_", tmpdir = raiz)
  dir.create(file.path(stage, "volumes"), recursive = TRUE)
  on.exit(if (dir.exists(stage)) unlink(stage, recursive = TRUE), add = TRUE)
  saveRDS(meta, file.path(stage, "links.rds"), compress = TRUE)
  saveRDS(leves, file.path(stage, "geometrias.rds"), compress = TRUE)
  resumos <- lapply(seq_len(nrow(campos)), function(j) {
    c <- campos$campo[j]; v <- numero_rede_ferro(a[[campos$original[j]]], campos$original[j])
    saveRDS(v, file.path(stage, "volumes", paste0(c, ".rds")), compress = TRUE)
    resumo_vetor_carregamento(meta, v, c)
  })
  saveRDS(do.call(rbind, resumos), file.path(stage, "resumos.rds"), compress = TRUE)
  conferir <- paste(versao_cache_carregamentos, versao_campos_102,
    assinatura_ferro(c(origem$arquivo, file.path(pasta, "01_cadastros", "produtos_portuarios.csv"))),
    origem$camada, tolerancia_m, sep = "|")
  if (!identical(conferir, assinatura))
    stop("A fonte foi alterada durante a preparação. Execute novamente com a exportação concluída.", call. = FALSE)
  geracao <- basename(tempfile("v_", tmpdir = raiz))
  final <- file.path(raiz, geracao)
  if (!file.rename(stage, final)) stop("Falha ao concluir os dados preparados.", call. = FALSE)
  manifesto <- list(versao = versao_cache_carregamentos, cenario_id = id, assinatura = assinatura,
    origem = origem, preparado_em = Sys.time(), geracao = geracao, campos = campos,
    n_links = nrow(meta), n_sem_geometria = sum(!meta$com_geometria), tolerancia_m = tolerancia_m,
    vertices_antes = vertices_antes, vertices_depois = vertices_depois,
    bytes_geometria = file.info(file.path(final, "geometrias.rds"))$size,
    bytes_links = file.info(file.path(final, "links.rds"))$size,
    tipos = sort(unique(meta$tipo)))
  gravar_rds_carregamento(manifesto, manifest_path)
  # Uma geração anterior é mantida durante a execução; leitores que a abriram
  # continuam vendo arquivos completos. Não apagamos pastas de cache em uso.
  list(status = "Preparado", manifesto = manifesto)
}

memoria_carregamentos <- new.env(parent = emptyenv())
ler_rds_carregamento <- function(arquivo, limite_mib = 192) {
  if (!file.exists(arquivo)) stop("Resultado preparado não encontrado: ", arquivo, call. = FALSE)
  fi <- file.info(arquivo)
  chave <- paste(arquivo, fi$size, as.numeric(fi$mtime), sep = "|")
  if (exists(chave, memoria_carregamentos, inherits = FALSE)) {
    item <- memoria_carregamentos[[chave]]; item$ultimo <- as.numeric(Sys.time())
    memoria_carregamentos[[chave]] <- item
    return(item$valor)
  }
  valor <- readRDS(arquivo); bytes <- as.numeric(object.size(valor))
  if (bytes < limite_mib * 1024^2) {
    itens <- ls(memoria_carregamentos, all.names = TRUE)
    usado <- sum(vapply(itens, function(k) memoria_carregamentos[[k]]$bytes, numeric(1)))
    if (length(itens)) for (k in itens[order(vapply(itens, function(k) memoria_carregamentos[[k]]$ultimo, numeric(1)))]) {
      if (usado + bytes <= limite_mib * 1024^2 && length(ls(memoria_carregamentos)) < 40L) break
      usado <- usado - memoria_carregamentos[[k]]$bytes; rm(list = k, envir = memoria_carregamentos)
    }
    memoria_carregamentos[[chave]] <- list(valor = valor, bytes = bytes, ultimo = as.numeric(Sys.time()))
  }
  valor
}

manifestos_carregamentos <- function(pasta, ids) {
  dados <- list(); problemas <- character(); avisos <- character()
  for (id in ids) {
    raiz <- carregamento_raiz(pasta, id)
    arquivo <- file.path(raiz, "manifesto.rds")
    if (!file.exists(arquivo)) { problemas[id] <- "Execute scripts/11_preparar_carregamentos.R."; next }
    m <- tryCatch(ler_rds_carregamento(arquivo), error = function(e) e)
    if (inherits(m, "error")) { problemas[id] <- conditionMessage(m); next }
    if (!identical(m$versao, versao_cache_carregamentos) || !dir.exists(file.path(raiz, m$geracao))) {
      problemas[id] <- "Resultado preparado incompleto ou de outra versão. Execute a preparação."; next
    }
    m$diretorio <- file.path(raiz, m$geracao)
    dados[[id]] <- m
    # O Shiny publicado consome os RDS preparados. A fonte bruta pode estar em
    # outro caminho (ou nem acompanhar a imagem Docker) sem invalidar o resultado.
    # Ative a conferência estrita apenas no ambiente de preparação:
    # options(pnl2050.validar_fontes_brutas = TRUE)
    if (isTRUE(getOption("pnl2050.validar_fontes_brutas", FALSE))) {
      if (!file.exists(m$origem$arquivo)) {
        avisos[id] <- "Fonte bruta indisponível; exibindo o resultado preparado."
      } else {
        atual <- paste(versao_cache_carregamentos, versao_campos_102, assinatura_ferro(c(m$origem$arquivo,
          file.path(pasta, "01_cadastros", "produtos_portuarios.csv"))), m$origem$camada, m$tolerancia_m, sep = "|")
        if (!identical(atual, m$assinatura))
          avisos[id] <- "A rede/cadastro mudou: execute novamente a preparação."
      }
    }
  }
  list(dados = dados, problemas = problemas, avisos = avisos)
}

recorte_carregamento <- function(m, campo, modo = "Todos", nome = "", tipo = "Todos", sentido = "Todos") {
  a <- ler_rds_carregamento(file.path(m$diretorio, "links.rds"))
  a$valor <- if (campo %in% m$campos$campo)
    ler_rds_carregamento(file.path(m$diretorio, "volumes", paste0(campo, ".rds"))) else rep(NA_real_, nrow(a))
  a$no_recorte <- rep(TRUE, nrow(a))
  if (!is.null(modo) && modo != "Todos") a$no_recorte <- a$no_recorte & a$modo == modo
  if (!is.null(nome) && nzchar(trimws(nome)))
    a$no_recorte <- a$no_recorte & grepl(normalizar_ferro(nome), normalizar_ferro(paste(a$nome, a$tipo)), fixed = TRUE)
  if (!is.null(tipo) && tipo != "Todos") a$no_recorte <- a$no_recorte & a$tipo == tipo
  if (identical(sentido, "Menor → maior nó")) a$no_recorte <- a$no_recorte & no_menor_ferro(a$from, a$to)
  if (identical(sentido, "Maior → menor nó")) a$no_recorte <- a$no_recorte & no_menor_ferro(a$to, a$from)
  a
}

comparar_carregamento <- function(atual, ref, id, referencia, disponivel, ref_disponivel) {
  # Chaves continuam direcionais. Só ausência confirmada na rede completa vira
  # zero; campo indisponível, filtro ou NA nunca são confundidos com inexistência.
  chaves <- union(atual$chave[atual$no_recorte], ref$chave[ref$no_recorte])
  if (!length(chaves)) return(data.frame())
  j <- match(chaves, atual$chave); k <- match(chaves, ref$chave)
  pa <- !is.na(j); pr <- !is.na(k)
  cols <- c("chave", "no", "from", "to", "gtype", "modo", "nome", "tipo", "typeno", "km_geometria")
  d <- atual[j, cols, drop = FALSE]
  if (any(!pa)) d[!pa, ] <- ref[k[!pa], cols, drop = FALSE]
  rownames(d) <- NULL
  d$cenario_id <- id; d$referencia_id <- referencia
  d$presente <- pa; d$presente_referencia <- pr
  d$no_recorte <- ifelse(pa, atual$no_recorte[j], TRUE)
  d$ref_no_recorte <- ifelse(pr, ref$no_recorte[k], TRUE)
  d$valor <- if (disponivel) ifelse(pa, atual$valor[j], 0) else rep(NA_real_, length(j))
  d$valor_referencia <- if (ref_disponivel) ifelse(pr, ref$valor[k], 0) else rep(NA_real_, length(k))
  comp <- is.finite(d$valor) & is.finite(d$valor_referencia) & d$no_recorte & d$ref_no_recorte
  d$diferenca <- ifelse(comp, d$valor - d$valor_referencia, NA_real_)
  d$variacao_pct <- ifelse(comp & d$valor_referencia > 0, 100*d$diferenca/d$valor_referencia, NA_real_)
  d$indice <- ifelse(pa, atual$indice[j], ref$indice[k])
  d$geometria_id <- ifelse(pa, id, referencia)
  d$com_geometria <- ifelse(pa, atual$com_geometria[j], ref$com_geometria[k])
  d$leitura <- ifelse(!comp, "Sem comparação completa",
    ifelse(!pr & pa, "Link novo na rede", ifelse(pr & !pa, "Link ausente nesta rede",
      ifelse(d$valor_referencia == 0 & d$valor > 0, "Novo carregamento",
        ifelse(d$diferenca > 0, "Aumento", ifelse(d$diferenca < 0, "Redução", "Mantido"))))))
  d$leitura[!d$no_recorte | !d$ref_no_recorte] <- "Fora do recorte em uma das versões"
  d
}

selecionar_95_carregamento <- function(partes, percentual = .95, diferencas = FALSE) {
  ids <- character()
  for (d in partes) {
    if (!nrow(d)) next
    v <- if (diferencas) abs(d$diferenca) else d$valor
    ok <- d$com_geometria & d$no_recorte & (diferencas | d$presente)
    if (percentual >= 1) { ids <- union(ids, d$chave[ok]); next }
    i <- which(ok & is.finite(v) & v > 0)
    if (!length(i)) next
    i <- i[order(-v[i], d$chave[i])]
    acumulado <- cumsum(v[i]); alvo <- sum(v[i])*percentual
    n <- which(acumulado >= alvo)[1]
    ids <- union(ids, d$chave[i[seq_len(n)]])
  }
  ids
}

resumir_carregamentos <- function(manifestos, ids, campo, modo = "Todos", nome = "", tipo = "Todos", sentido = "Todos") {
  partes <- list()
  simples <- !nzchar(trimws(nome)) && tipo == "Todos" && sentido == "Todos"
  for (id in intersect(ids, names(manifestos))) {
    m <- manifestos[[id]]
    if (!campo %in% m$campos$campo) next
    if (simples) {
      z <- ler_rds_carregamento(file.path(m$diretorio, "resumos.rds"))
      z <- z[z$campo == campo, , drop = FALSE]
    } else {
      a <- recorte_carregamento(m, campo, modo, nome, tipo, sentido)
      z <- resumo_vetor_carregamento(a[a$no_recorte, , drop = FALSE], a$valor[a$no_recorte], campo)
    }
    if (modo != "Todos") z <- z[z$modo == modo, , drop = FALSE]
    z$cenario_id <- id; partes[[id]] <- z
  }
  if (length(partes)) do.call(rbind, partes) else data.frame()
}

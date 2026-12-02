# Conferência das entradas da carga: somente atributos, todos os GTYPE.
# Não calcula TU único nem classifica conectores automaticamente.
distancia_conferir_entradas_cenario <- function(pasta, fonte, tamanho_lote = 100000L) {
  if (!is.null(fonte$erro)) stop(fonte$erro, call. = FALSE)
  antes <- distancia_info(fonte$arquivo)
  if (!antes$existe) stop("GPKG não encontrado: ", fonte$arquivo, call. = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = fonte$arquivo, flags = RSQLite::SQLITE_RO, bigint = "character")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!fonte$camada %in% DBI::dbListTables(con)) stop("Camada não encontrada: ", fonte$camada, call. = FALSE)
  nomes <- DBI::dbListFields(con, fonte$camada)
  campo <- function(nome, obrigatorio = TRUE) {
    k <- which(toupper(nomes) == toupper(nome))
    if (length(k) != 1L) {
      if (obrigatorio || length(k)) stop("Campo ausente ou ambíguo: ", nome, call. = FALSE)
      return(character())
    }
    nomes[k]
  }
  obrigatorios <- vapply(c("NO", "FROMNODENO", "TONODENO", "GTYPE"), campo, character(1))
  opcionais <- lapply(c("TYPENO", "LINK_TYPE", "LINK_NAME"), campo, obrigatorio = FALSE)
  names(opcionais) <- c("TYPENO", "LINK_TYPE", "LINK_NAME")
  mapa <- distancia_gpkg_catalogo(pasta, fonte$cenario_id, nomes)
  mapa <- mapa[mapa$nivel %in% c("geral", "grupo"), , drop = FALSE]
  atributos <- unique(c(obrigatorios, unlist(opcionais), mapa$campo[nzchar(mapa$campo)]))
  q <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  # Nenhuma coluna geométrica aparece nesta consulta.
  res <- DBI::dbSendQuery(con, paste("SELECT", paste(q(atributos), collapse = ","), "FROM", q(fonte$camada)))
  on.exit(if (!is.null(res)) DBI::dbClearResult(res), add = TRUE)
  acumulados <- new.env(parent = emptyenv())
  amostras <- new.env(parent = emptyenv())
  n_lidos <- 0L
  while (!DBI::dbHasCompleted(res)) {
    a <- DBI::dbFetch(res, n = as.integer(tamanho_lote))
    if (!nrow(a)) break
    n_lidos <- n_lidos + nrow(a)
    texto_campo <- function(nome) {
      nm <- if (nome == "GTYPE") obrigatorios[[nome]] else opcionais[[nome]]
      v <- if (length(nm)) as.character(a[[nm]]) else rep("", nrow(a))
      v[is.na(v) | !nzchar(trimws(v))] <- "Não informado"
      v
    }
    meta <- data.frame(GTYPE = texto_campo("GTYPE"), TYPENO = texto_campo("TYPENO"), LINK_TYPE = texto_campo("LINK_TYPE"))
    chave <- paste(meta$GTYPE, meta$TYPENO, meta$LINK_TYPE, sep = "\037")
    for (nome in unique(chave)) {
      k <- which(chave == nome)
      z <- if (exists(nome, acumulados, inherits = FALSE)) acumulados[[nome]] else
        list(meta = meta[k[1], , drop = FALSE], links = 0, conhecido = numeric(nrow(mapa)),
          invalidos = numeric(nrow(mapa)), positivos = numeric(nrow(mapa)))
      z$links <- z$links + length(k)
      for (j in which(nzchar(mapa$campo))) {
        v <- suppressWarnings(as.numeric(a[[mapa$campo[j]]][k]))
        ok <- is.finite(v) & v >= 0
        z$conhecido[j] <- z$conhecido[j] + sum(v[ok])
        z$invalidos[j] <- z$invalidos[j] + sum(!ok)
        z$positivos[j] <- z$positivos[j] + sum(ok & v > 0)
      }
      acumulados[[nome]] <- z
      # Três exemplos por tipo, com maior carregamento total para inspeção.
      total <- mapa$campo[mapa$nivel == "geral"]
      carga <- if (length(total) == 1L && nzchar(total)) suppressWarnings(as.numeric(a[[total]][k])) else rep(NA_real_, length(k))
      top <- head(order(carga, decreasing = TRUE, na.last = TRUE), 3L)
      am <- a[k[top], , drop = FALSE]; am$carregamento_total_amostra_t <- carga[top]
      if (exists(nome, amostras, inherits = FALSE)) am <- rbind(amostras[[nome]], am)
      amostras[[nome]] <- am[head(order(am$carregamento_total_amostra_t, decreasing = TRUE, na.last = TRUE), 3L), , drop = FALSE]
    }
    message("  ", fonte$cenario_id, ": ", format(n_lidos, big.mark = ".", decimal.mark = ",", scientific = FALSE), " links conferidos.")
  }
  DBI::dbClearResult(res); res <- NULL
  if (!n_lidos) stop("Camada de links vazia.", call. = FALSE)
  if (!identical(antes, distancia_info(fonte$arquivo))) stop("A rede mudou durante a conferência. Execute novamente.", call. = FALSE)
  chaves <- ls(acumulados, all.names = TRUE)
  tipos <- do.call(rbind, lapply(chaves, function(chave) {
    z <- acumulados[[chave]]
    encontrado <- nzchar(mapa$campo)
    completo <- encontrado & z$invalidos == 0 & is.finite(z$conhecido)
    descricao <- tolower(iconv(z$meta$LINK_TYPE, from = "UTF-8", to = "ASCII//TRANSLIT"))
    pista <- if (grepl("conect|centroid|zona|origem", descricao)) "Nome sugere conexão: conferir função e sentido" else ""
    meta_repetida <- z$meta[rep(1L, nrow(mapa)), , drop = FALSE]
    rownames(meta_repetida) <- NULL
    cbind(data.frame(cenario_id = fonte$cenario_id, meta_repetida, links = z$links,
      considerado_no_tku = !is.na(distancia_gpkg_modo(z$meta$GTYPE)), pista_para_conferencia = pista),
      data.frame(nivel = mapa$nivel, grupo_carga = mapa$grupo_carga, campo = mapa$campo,
        carregamento_acumulado_t = ifelse(completo, z$conhecido, NA_real_),
        carregamento_conhecido_t = ifelse(encontrado, z$conhecido, NA_real_),
        links_com_carga = ifelse(encontrado, z$positivos, NA_real_),
        volumes_invalidos = ifelse(encontrado, z$invalidos, NA_real_),
        cobertura = ifelse(!encontrado, mapa$status_campo, ifelse(completo, "Completo", "Carregamento incompleto"))))
  }))
  tipos <- tipos[order(tipos$nivel != "geral", tipos$GTYPE, tipos$TYPENO, tipos$LINK_TYPE, tipos$grupo_carga), ]
  exemplos <- do.call(rbind, lapply(chaves, function(chave) {
    z <- amostras[[chave]]; z$cenario_id <- fonte$cenario_id; z
  }))
  destino <- file.path(pasta, "02_cenarios", fonte$cenario_id, "02_processados", "distancia_media", "gpkg", "entradas")
  distancia_gpkg_csv(tipos, file.path(destino, "tipos_links.csv"))
  distancia_gpkg_csv(exemplos, file.path(destino, "amostras_links.csv"))
  list(tipos = tipos, resumo = data.frame(cenario_id = fonte$cenario_id, status = "Conferido", arquivo = fonte$arquivo,
    links = n_lidos, tipos = length(chaves), observacao = "Somas por tipo são carregamentos acumulados. Ainda é preciso identificar as entradas e seu sentido para contar a carga uma vez."))
}
distancia_conferir_entradas <- function(pasta, cadastro, tamanho_lote = 100000L) {
  if (length(tamanho_lote) != 1L || !is.finite(tamanho_lote) || tamanho_lote < 1) stop("Tamanho do lote inválido.", call. = FALSE)
  fontes <- distancia_gpkg_fontes(pasta, cadastro)
  r <- lapply(fontes, function(f) {
    message("Conferindo tipos e entradas da rede: ", f$cenario_id)
    tryCatch(distancia_conferir_entradas_cenario(pasta, f, tamanho_lote), error = function(e)
      list(tipos = NULL, resumo = data.frame(cenario_id = f$cenario_id, status = "Erro",
        arquivo = if (is.null(f$arquivo)) "" else f$arquivo, links = NA_real_, tipos = NA_integer_, observacao = conditionMessage(e))))
  })
  resumo <- do.call(rbind, lapply(r, `[[`, "resumo"))
  tipos <- do.call(rbind, lapply(r, `[[`, "tipos"))
  if (is.null(tipos)) tipos <- data.frame(cenario_id = character(), GTYPE = character(), TYPENO = character(), LINK_TYPE = character())
  distancia_gpkg_csv(resumo, file.path(pasta, "03_comparacoes", "conferencia_entradas_gpkg.csv"))
  distancia_gpkg_csv(tipos, file.path(pasta, "03_comparacoes", "tipos_links_entradas.csv"))
  resumo
}

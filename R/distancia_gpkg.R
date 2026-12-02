# Preparação fora do Shiny. Comprimento nativo quando disponível; geometria
# original em lotes quando LENGTH não foi exportado. Média ponderada dos links.
distancia_gpkg_versao <- 2L
distancia_gpkg_modos <- c("rodoviario", "ferroviario", "cabotagem", "navegacao_interior")
distancia_gpkg_modo <- function(x) {
  out <- rep(NA_character_, length(x))
  out[x %in% "1"] <- "rodoviario"
  out[x %in% "2"] <- "ferroviario"
  out[x %in% "4"] <- "cabotagem"
  out[x %in% c("15", "17", "18")] <- "navegacao_interior"
  out
}
distancia_gpkg_chave <- function(x) {
  x <- tolower(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT"))
  x[is.na(x)] <- ""
  x <- gsub("\\( *(toneladas?|ton|t) *\\)|\\[ *(toneladas?|ton|t) *\\]", "", x)
  x <- sub("^(toneladas?|ton|t)[_: -]+", "", x)
  x <- sub("[_: -]+(toneladas?|ton)$", "", x)
  x <- sub(" *[(](cgc|cgnc|gl|gsa|gsm|ogsm)[)] *$", "", x)
  gsub("[^a-z0-9]", "", x)
}
distancia_gpkg_csv <- function(d, arquivo) {
  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  write.table(d, arquivo, sep = ";", row.names = FALSE, quote = TRUE,
    fileEncoding = "UTF-8", na = "")
}
distancia_gpkg_fontes <- function(pasta, cadastro) {
  arq <- file.path(pasta, "01_cadastros", "distancia_media_gpkg.csv")
  c <- if (file.exists(arq)) distancia_csv(arq) else data.frame()
  if (nrow(c)) {
    distancia_colunas(c, c("cenario_id", "arquivo", "camada", "ano", "campo_comprimento", "unidade_comprimento"), "Fontes GPKG")
    if (anyDuplicated(c$cenario_id)) stop("Cenário repetido em distancia_media_gpkg.csv.", call. = FALSE)
  }
  lapply(cadastro$cenario_id, function(id) {
    tryCatch({
      j <- if (nrow(c)) match(id, c$cenario_id) else NA_integer_
      if (!is.na(j)) {
        f <- as.list(c[j, ])
        if (!nzchar(f$arquivo) || !nzchar(f$camada)) stop("Preencha arquivo e camada no cadastro GPKG.")
        f$arquivo <- normalizePath(distancia_caminho_absoluto(pasta, f$arquivo), winslash = "/", mustWork = FALSE)
      } else {
        # Usa a fonte já cadastrada em Rede e carregamento, sem escolher entre
        # vários arquivos. A unidade precisa ser declarada para novas rodadas.
        o <- origem_carregamento(pasta, id)
        f <- list(cenario_id = id, arquivo = o$arquivo, camada = o$camada,
          ano = 2050L, campo_comprimento = "LENGTH", unidade_comprimento = "auto")
      }
      f$ano <- suppressWarnings(as.integer(f$ano))
      if (is.na(f$ano) || !f$ano %in% c(2023L, 2050L)) stop("Ano deve ser 2023 ou 2050.")
      f$unidade_comprimento <- tolower(trimws(f$unidade_comprimento))
      if (!f$unidade_comprimento %in% c("auto", "km", "m")) stop("Unidade do comprimento deve ser auto, km ou m.")
      f
    }, error = function(e) list(cenario_id = id, erro = conditionMessage(e)))
  })
}
distancia_gpkg_catalogo <- function(pasta, id, colunas) {
  p <- distancia_csv(file.path(pasta, "01_cadastros", "produtos_portuarios.csv"))
  distancia_colunas(p, c("produto_id", "produto", "perfil"), "Produtos da rede")
  if (anyDuplicated(p$produto_id)) stop("Produto repetido no cadastro da rede.", call. = FALSE)
  if (any(!p$perfil %in% names(distancia_grupos))) stop("Grupo inválido no cadastro de produtos da rede.", call. = FALSE)
  esperado <- rbind(data.frame(nivel = "geral", grupo_carga = "", produto_id = "", produto = "", nome = "TOTAL"),
    data.frame(nivel = "grupo", grupo_carga = names(distancia_grupos), produto_id = "", produto = "", nome = names(distancia_grupos)),
    data.frame(nivel = "produto", grupo_carga = p$perfil, produto_id = p$produto_id, produto = p$produto, nome = p$produto))
  esperado$campo <- ""; esperado$status_campo <- "Coluna não encontrada"
  normal <- distancia_gpkg_chave(colunas)
  for (i in seq_len(nrow(esperado))) {
    alternativas <- esperado$nome[i]
    # Abreviações que o exportador e os cadastros anteriores já utilizam.
    if (esperado$produto_id[i] == "103") alternativas <- c(alternativas, "Café, chá, mate")
    if (esperado$produto_id[i] == "107") alternativas <- c(alternativas, "Embalagens plásticas")
    if (esperado$produto_id[i] == "118") alternativas <- c(alternativas, "Pneus, componentes e acessórios de veículos")
    if (esperado$produto_id[i] == "115") alternativas <- c(alternativas, "Outras CGC")
    if (esperado$produto_id[i] == "203") alternativas <- c(alternativas, "Outras CGNC")
    k <- which(normal %in% distancia_gpkg_chave(alternativas))
    if (length(k) == 1L) { esperado$campo[i] <- colunas[k]; esperado$status_campo[i] <- "Reconhecida pelo nome" }
    if (length(k) > 1L) esperado$status_campo[i] <- "Ambígua: informe o campo no depara"
  }
  manual <- file.path(pasta, "01_cadastros", "distancia_media_campos_gpkg.csv")
  if (file.exists(manual)) {
    a <- distancia_csv(manual)
    distancia_colunas(a, c("cenario_id", "nivel", "grupo_carga", "produto_id", "campo"), "Depara GPKG")
    for (s in c("cenario_id", "grupo_carga", "produto_id", "campo")) a[[s]][is.na(a[[s]])] <- ""
    # Linha vazia de cenário pode ser usada para todas as versões.
    a <- a[a$cenario_id %in% c("", id), , drop = FALSE]
    for (i in seq_len(nrow(a))) {
      k <- which(esperado$nivel == a$nivel[i] & esperado$grupo_carga == a$grupo_carga[i] & esperado$produto_id == a$produto_id[i])
      if (length(k) != 1L || !a$campo[i] %in% colunas) stop("Linha inválida no depara GPKG: ", a$campo[i], call. = FALSE)
      conflito <- a[a$nivel == a$nivel[i] & a$grupo_carga == a$grupo_carga[i] & a$produto_id == a$produto_id[i], "campo"]
      if (length(unique(conflito)) != 1L) stop("Depara GPKG ambíguo.", call. = FALSE)
      esperado$campo[k] <- a$campo[i]; esperado$status_campo[k] <- "Depara explícito"
    }
  }
  achados <- esperado$campo[nzchar(esperado$campo)]
  if (anyDuplicated(achados)) stop("Uma coluna foi associada a mais de uma carga. Confira o depara.", call. = FALSE)
  esperado$nome <- NULL
  esperado
}
distancia_gpkg_unidade <- function(con, fonte) {
  declarada <- fonte$unidade_comprimento
  unit <- character()
  tab <- DBI::dbListTables(con)
  v <- tab[toupper(tab) == "VERSION"]
  if (length(v) == 1L) {
    campos <- DBI::dbListFields(con, v)
    u <- campos[toupper(campos) == "UNIT"]
    if (length(u) == 1L) unit <- unique(tolower(trimws(as.character(DBI::dbGetQuery(con,
      paste("SELECT", DBI::dbQuoteIdentifier(con, u), "FROM", DBI::dbQuoteIdentifier(con, v)))[[1]]))))
    unit <- unit[!is.na(unit) & nzchar(unit)]
  }
  # VERSION.UNIT refere-se a LENGTH nativo. Um campo personalizado exige cadastro.
  if (toupper(fonte$campo_comprimento) != "LENGTH") unit <- character()
  if (declarada == "auto") {
    if (length(unit) != 1L || !unit %in% c("km", "m")) stop("Declare km ou m em unidade_comprimento no cadastro distancia_media_gpkg.csv; não inferimos a unidade pelo tamanho dos números.", call. = FALSE)
    declarada <- unit
  } else if (length(unit) == 1L && unit %in% c("km", "m") && unit != declarada) {
    stop("A unidade cadastrada diverge de VERSION.UNIT. Confira o comprimento do GPKG.", call. = FALSE)
  }
  list(unidade = declarada, fator_km = if (declarada == "m") 0.001 else 1,
    origem = if (length(unit) == 1L) "VERSION.UNIT do GPKG" else "Declarada no cadastro")
}
distancia_gpkg_inventario <- function(con, id) {
  # Apenas nomes e tipos de atributos. Nenhuma geometria é transferida.
  tabelas <- DBI::dbListTables(con)
  tabelas <- tabelas[!grepl("^(gpkg_|rtree_|sqlite_)", tabelas, ignore.case = TRUE)]
  do.call(rbind, lapply(tabelas, function(t) {
    d <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", DBI::dbQuoteIdentifier(con, t), ")"))
    data.frame(cenario_id = id, camada = t, campo = d$name, tipo = d$type,
      candidato_demanda = grepl("origem|destino|embar|board|demanda|(^|_)od($|_)", d$name, ignore.case = TRUE))
  }))
}
distancia_gpkg_leitor_geometria <- function(con, fonte, colunas, atributos, tamanho_lote) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Instale sf para calcular os comprimentos pela geometria original.", call. = FALSE)
  if (!"gpkg_geometry_columns" %in% DBI::dbListTables(con)) stop("LENGTH não está disponível e o arquivo não declara uma geometria GeoPackage.", call. = FALSE)
  geo <- DBI::dbGetQuery(con, "SELECT column_name FROM gpkg_geometry_columns WHERE table_name = ?", params = list(fonte$camada))
  if (nrow(geo) != 1L || !geo$column_name %in% colunas) stop("A camada deve declarar uma única geometria de linhas.", call. = FALSE)
  q <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  qt <- q(fonte$camada)
  info <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", qt, ")"))
  pk <- info$name[info$pk > 0L]
  if (length(pk) != 1L || !grepl("INT", info$type[match(pk, info$name)], ignore.case = TRUE))
    stop("A camada GeoPackage precisa de um identificador inteiro único para leitura em lotes.", call. = FALSE)
  alias <- "pnl2050_id_lote"
  while (alias %in% colunas) alias <- paste0(alias, "_")
  aliases_atributos <- paste0("pnl2050_atributo_", seq_along(atributos))
  # O CAST mantém o identificador como atributo normal; GDAL pode retirar uma
  # seleção direta de FID do data.frame. Aliases preservam nomes com espaços e
  # parênteses, inclusive em versões de sf que os tornam nomes sintáticos.
  select <- paste(c(paste0("CAST(", q(pk), " AS TEXT) AS ", q(alias)), q(geo$column_name),
    paste(q(atributos), "AS", q(aliases_atributos))), collapse = ", ")
  ultimo <- NULL
  limite <- min(as.integer(tamanho_lote), 10000L)
  message("  LENGTH ausente ou geometria solicitada: medindo as linhas originais em lotes de ", limite, ".")
  function() {
    where <- if (is.null(ultimo)) "" else paste("WHERE", q(pk), ">", ultimo)
    query <- paste("SELECT", select, "FROM", qt, where, "ORDER BY", q(pk), "LIMIT", limite)
    z <- sf::st_read(fonte$arquivo, query = query, quiet = TRUE, int64_as_string = TRUE)
    if (!nrow(z)) return(NULL)
    if (!inherits(z, "sf") || is.na(sf::st_crs(z))) stop("A geometria original precisa de um CRS declarado. Confira o GPKG no SIG.", call. = FALSE)
    ids <- as.character(z[[alias]])
    if (length(ids) != nrow(z) || anyNA(ids) || any(!grepl("^-?[0-9]+$", ids))) stop("Identificador de lote inválido.", call. = FALSE)
    ultimo <<- tail(ids, 1L)
    g <- sf::st_geometry(z)
    tipos <- as.character(sf::st_geometry_type(g))
    modo <- distancia_gpkg_modo(as.character(z[[aliases_atributos[1]]]))
    validos <- which(!is.na(modo) & !sf::st_is_empty(g) & tipos %in% c("LINESTRING", "MULTILINESTRING"))
    km <- rep(NA_real_, nrow(z))
    if (length(validos)) {
      # Distância geográfica em metros, convertida para km. A geometria é a
      # original do GPKG, independentemente da simplificação usada nos mapas.
      km[validos] <- as.numeric(sf::st_length(sf::st_transform(sf::st_zm(g[validos], drop = TRUE, what = "ZM"), 4326))) / 1000
    }
    a <- sf::st_drop_geometry(z)
    a[[alias]] <- NULL
    if (!all(aliases_atributos %in% names(a))) stop("Não foi possível ler todos os atributos do lote.", call. = FALSE)
    names(a)[match(aliases_atributos, names(a))] <- atributos
    list(atributos = a, comprimento_km = km)
  }
}
preparar_distancia_gpkg_cenario <- function(pasta, fonte, tamanho_lote = 100000L) {
  id <- fonte$cenario_id
  if (!is.null(fonte$erro)) stop(fonte$erro, call. = FALSE)
  if (!file.exists(fonte$arquivo)) stop("GPKG não encontrado: ", fonte$arquivo, call. = FALSE)
  antes <- distancia_info(fonte$arquivo)
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = fonte$arquivo, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  destino <- file.path(pasta, "02_cenarios", id, "02_processados", "distancia_media", "gpkg")
  inventario <- distancia_gpkg_inventario(con, id)
  distancia_gpkg_csv(inventario, file.path(destino, "inventario_camadas_colunas.csv"))
  if (!fonte$camada %in% DBI::dbListTables(con)) stop("Camada não encontrada: ", fonte$camada, call. = FALSE)
  colunas <- DBI::dbListFields(con, fonte$camada)
  mapa <- distancia_gpkg_catalogo(pasta, id, colunas)
  distancia_gpkg_csv(mapa, file.path(destino, "correspondencia_campos.csv"))
  if (any(grepl("Ambígua", mapa$status_campo))) stop("Há campos ambíguos. Confira correspondencia_campos.csv e preencha o depara GPKG.", call. = FALSE)
  coluna <- function(nome) {
    k <- which(toupper(colunas) == toupper(nome))
    if (length(k) != 1L) stop("Campo obrigatório ausente ou ambíguo: ", nome, call. = FALSE)
    colunas[k]
  }
  gtype <- coluna("GTYPE")
  nome_comprimento <- trimws(fonte$campo_comprimento)
  k_comprimento <- which(toupper(colunas) == toupper(nome_comprimento))
  usar_geometria <- tolower(nome_comprimento) %in% c("geometria", "geometry", "geom") ||
    (toupper(nome_comprimento) == "LENGTH" && !length(k_comprimento))
  comprimento <- if (usar_geometria) "Geometria original" else coluna(nome_comprimento)
  chaves <- vapply(c("NO", "FROMNODENO", "TONODENO"), coluna, character(1))
  qt <- as.character(DBI::dbQuoteIdentifier(con, fonte$camada))
  q <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  ck <- paste(q(chaves), collapse = ", ")
  faltante <- paste(paste0(q(chaves), " IS NULL OR TRIM(CAST(", q(chaves), " AS TEXT)) = ''"), collapse = " OR ")
  if (nrow(DBI::dbGetQuery(con, paste("SELECT 1 FROM", qt, "WHERE", faltante, "LIMIT 1")))) stop("Há identificadores de link ausentes.", call. = FALSE)
  duplicado <- DBI::dbGetQuery(con, paste("SELECT", ck, "FROM", qt, "GROUP BY", ck, "HAVING COUNT(*) > 1 LIMIT 1"))
  if (nrow(duplicado)) stop("Chave direcional NO + FROMNODENO + TONODENO duplicada. Não dobramos nem removemos sentidos automaticamente.", call. = FALSE)
  campos <- mapa$campo[nzchar(mapa$campo)]
  if (!length(campos)) stop("Nenhuma coluna de carregamento reconhecida.", call. = FALSE)
  if (usar_geometria) {
    leitor <- distancia_gpkg_leitor_geometria(con, fonte, colunas, c(gtype, campos), tamanho_lote)
    # Usa s2 de forma determinística e restaura a preferência da sessão ao sair.
    s2_anterior <- sf::sf_use_s2()
    suppressMessages(sf::sf_use_s2(TRUE))
    on.exit(suppressMessages(sf::sf_use_s2(s2_anterior)), add = TRUE)
    unidade <- list(unidade = "km", fator_km = 1,
      origem = "Geometria original · comprimento geográfico s2")
    res <- NULL
  } else {
    unidade <- distancia_gpkg_unidade(con, fonte)
    query <- paste("SELECT", paste(q(c(gtype, comprimento, campos)), collapse = ", "), "FROM", qt)
    res <- DBI::dbSendQuery(con, query)
    on.exit(if (!is.null(res)) try(DBI::dbClearResult(res), silent = TRUE), add = TRUE, after = FALSE)
  }
  # Uma linha por campo e recorte: Todos + quatro modos. Não se somam níveis.
  n <- nrow(mapa); modos <- c("Todos", distancia_gpkg_modos)
  soma_tku <- soma_passagens <- maximo <- matrix(0, nrow = n, ncol = length(modos))
  pendentes <- links <- ausentes_volume <- ausentes_comprimento <- matrix(0, nrow = n, ncol = length(modos))
  contagens <- numeric(); n_lidos <- n_usados <- 0
  n_lotes <- 0L
  repeat {
    if (usar_geometria) {
      lote <- leitor()
      if (is.null(lote)) break
      a <- lote$atributos; len <- lote$comprimento_km
      rm(lote)
    } else {
      a <- DBI::dbFetch(res, n = tamanho_lote)
      len <- suppressWarnings(as.numeric(a[[comprimento]])) * unidade$fator_km
    }
    if (!nrow(a)) break
    n_lotes <- n_lotes + 1L
    n_lidos <- n_lidos + nrow(a)
    if (n_lotes %% 10L == 0L) message("  ", id, ": ", format(n_lidos, big.mark = ".", decimal.mark = ",", scientific = FALSE), " links processados.")
    tipos <- as.character(a[[gtype]])
    tab <- table(ifelse(is.na(tipos), "NA", tipos))
    for (tipo in names(tab)) { if (!tipo %in% names(contagens)) contagens[tipo] <- 0; contagens[tipo] <- contagens[tipo] + tab[[tipo]] }
    modal <- distancia_gpkg_modo(tipos)
    ok_modo <- !is.na(modal); n_usados <- n_usados + sum(ok_modo)
    indices <- lapply(modos, function(m) if (m == "Todos") which(ok_modo) else which(modal == m))
    len_ok <- is.finite(len) & len >= 0
    for (i in which(nzchar(mapa$campo))) {
      v <- suppressWarnings(as.numeric(a[[mapa$campo[i]]]))
      v_ok <- is.finite(v) & v >= 0
      # Comprimento ausente em um link de fluxo comprovadamente zero não altera TKU.
      valido <- v_ok & (v == 0 | len_ok)
      tk <- numeric(length(v)); positivo <- which(v_ok & v > 0 & len_ok)
      tk[positivo] <- v[positivo] * len[positivo]
      valido <- valido & is.finite(tk)
      for (j in seq_along(modos)) {
        k <- indices[[j]]; links[i,j] <- links[i,j] + length(k)
        pendentes[i,j] <- pendentes[i,j] + sum(!valido[k])
        ausentes_volume[i,j] <- ausentes_volume[i,j] + sum(!v_ok[k])
        ausentes_comprimento[i,j] <- ausentes_comprimento[i,j] + sum(v_ok[k] & v[k] > 0 & !len_ok[k])
        soma_tku[i,j] <- soma_tku[i,j] + sum(tk[k][valido[k]])
        soma_passagens[i,j] <- soma_passagens[i,j] + sum(v[k][v_ok[k]])
        if (any(v_ok[k])) maximo[i,j] <- max(maximo[i,j], v[k][v_ok[k]])
      }
    }
    rm(a)
  }
  if (!is.null(res)) { DBI::dbClearResult(res); res <- NULL }
  if (!n_lidos || !n_usados) stop("Não há links nos GTYPE selecionados.", call. = FALSE)
  if (!identical(antes, distancia_info(fonte$arquivo))) stop("O GPKG mudou durante a leitura; execute novamente.", call. = FALSE)
  resumo <- do.call(rbind, lapply(seq_along(modos), function(j) {
    d <- mapa; d$cenario_id <- id; d$ano <- fonte$ano; d$modo <- modos[j]
    encontrados <- nzchar(d$campo)
    completos <- encontrados & pendentes[,j] == 0 & is.finite(soma_tku[,j])
    d$tku <- ifelse(completos, soma_tku[,j], NA_real_)
    d$tku_conhecido <- ifelse(encontrados, soma_tku[,j], NA_real_)
    d$soma_passagens_t <- ifelse(encontrados, soma_passagens[,j], NA_real_)
    d$maior_carregamento_link_t <- ifelse(encontrados, maximo[,j], NA_real_)
    d$links <- ifelse(encontrados, links[,j], NA_real_)
    d$pendentes_tku <- ifelse(encontrados, pendentes[,j], NA_real_)
    d$volumes_invalidos <- ifelse(encontrados, ausentes_volume[,j], NA_real_)
    d$comprimentos_invalidos_com_fluxo <- ifelse(encontrados, ausentes_comprimento[,j], NA_real_)
    d$status_tku <- ifelse(!encontrados, d$status_campo, ifelse(completos, "Completo", "TKU incompleto"))
    med <- do.call(rbind, lapply(seq_len(nrow(d)), function(i)
      distancia_calcular_linha(d$tku[i], d$soma_passagens_t[i], d$pendentes_tku[i], d$volumes_invalidos[i], d$status_tku[i])))
    d$carregamento_links_t <- med$carregamento_links_t
    d$distancia_links_km <- med$distancia_km
    d$status_distancia <- med$status
    d
  }))
  gerais <- resumo[resumo$modo == "Todos", , drop = FALSE]
  # Mesmo formato do numerador anterior, mas em outro arquivo: não sobrescreve tku.csv.
  tku <- data.frame(nivel = gerais$nivel, modo = "", grupo_carga = gerais$grupo_carga,
    nome_grupo = ifelse(gerais$nivel == "grupo", unname(distancia_grupos[gerais$grupo_carga]), ""),
    produto = gerais$produto, tku = gerais$tku)
  tipos <- data.frame(gtype = names(contagens), links = as.numeric(contagens),
    modo = distancia_gpkg_modo(names(contagens)))
  tipos$considerado <- !is.na(tipos$modo)
  distancia_gpkg_csv(resumo, file.path(destino, "resumo_carregamento_tku.csv"))
  distancia_gpkg_csv(tipos, file.path(destino, "auditoria_gtype.csv"))
  write.csv(tku, file.path(destino, "tku_gpkg.csv"), row.names = FALSE, fileEncoding = "UTF-8", na = "")
  r <- list(versao = distancia_gpkg_versao, fonte = fonte, assinatura = antes,
    unidade = unidade, mapa = mapa, dados = resumo, gtype = tipos,
    preparado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
  distancia_gravar(r, file.path(destino, "resumo.rds"))
  # Comparação apenas para diagnóstico; diferenças de escopo/comprimento/direção
  # precisam ser conferidas antes de trocar o numerador usado no painel.
  antigo <- file.path(pasta, "02_cenarios", id, "02_processados", "tku.csv")
  tku_anterior <- tryCatch({ a <- distancia_ler_tku(antigo); a$tku[a$nivel == "geral"] }, error = function(e) NA_real_)
  tku_total <- gerais$tku[gerais$nivel == "geral"]
  data.frame(cenario_id = id, status = "Preparado", ano = fonte$ano, arquivo = fonte$arquivo,
    camada = fonte$camada, campo_comprimento = comprimento, unidade_comprimento = unidade$unidade,
    origem_unidade = unidade$origem, links_arquivo = n_lidos, links_considerados = n_usados,
    produtos_encontrados = sum(mapa$nivel == "produto" & nzchar(mapa$campo)),
    produtos_esperados = sum(mapa$nivel == "produto"), tku_gpkg = tku_total, tku_anterior = tku_anterior,
    diferenca_tku_pct = if (is.finite(tku_total) && is.finite(tku_anterior) && tku_anterior > 0) (tku_total/tku_anterior-1)*100 else NA_real_,
    status_distancia = gerais$status_distancia[gerais$nivel == "geral"],
    observacao = "Comprimento médio dos links = TKU / soma do carregamento dos links.")
}
preparar_distancia_gpkg <- function(pasta, cadastro, tamanho_lote = 100000L) {
  if (!is.finite(tamanho_lote) || tamanho_lote < 1L) stop("Tamanho de lote inválido.")
  fontes <- distancia_gpkg_fontes(pasta, cadastro)
  linhas <- lapply(fontes, function(f) {
    message("Resumo de atributos GPKG: ", f$cenario_id)
    tryCatch(preparar_distancia_gpkg_cenario(pasta, f, as.integer(tamanho_lote)), error = function(e)
      data.frame(cenario_id = f$cenario_id, status = "Erro", ano = if (is.null(f$ano)) NA_integer_ else f$ano,
        arquivo = if (is.null(f$arquivo)) "" else f$arquivo, camada = if (is.null(f$camada)) "" else f$camada,
        campo_comprimento = "", unidade_comprimento = "", origem_unidade = "",
        links_arquivo = NA_real_, links_considerados = NA_real_, produtos_encontrados = NA_integer_,
        produtos_esperados = NA_integer_, tku_gpkg = NA_real_, tku_anterior = NA_real_, diferenca_tku_pct = NA_real_,
        status_distancia = "Aguarda conferência", observacao = conditionMessage(e)))
  })
  d <- do.call(rbind, linhas)
  comparacoes <- file.path(pasta, "03_comparacoes")
  distancia_gpkg_csv(d, file.path(comparacoes, "diagnostico_distancia_gpkg.csv"))
  inventarios <- lapply(cadastro$cenario_id, function(id) {
    a <- file.path(pasta, "02_cenarios", id, "02_processados", "distancia_media", "gpkg", "inventario_camadas_colunas.csv")
    if (file.exists(a)) distancia_csv(a) else NULL
  })
  inv <- do.call(rbind, inventarios)
  if (!is.null(inv)) distancia_gpkg_csv(inv, file.path(comparacoes, "campos_distancia_gpkg.csv"))
  linhas_txt <- c("PNL2050 - conferência dos GPKG para distância média", "",
    "TKU = soma(toneladas por link x comprimento em km).",
    "Comprimento médio ponderado dos links = TKU / soma(toneladas nos links).",
    "Classificação: 1 rodoviário; 2 ferroviário; 4 cabotagem; 15/17/18 navegação interior.", "",
    capture.output(print(d, row.names = FALSE)), "",
    "Enviar este TXT e campos_distancia_gpkg.csv. Não precisa enviar os GPKG completos.")
  dir.create(comparacoes, recursive = TRUE, showWarnings = FALSE)
  writeLines(linhas_txt, file.path(comparacoes, "resumo_distancia_gpkg_para_enviar.txt"), useBytes = TRUE)
  d
}

# Converte um resumo pequeno já preparado para o esquema da aba TKU. Os níveis
# são independentes: geral/4 modos/6 grupos/42 produtos/24 modos x grupos.
distancia_gpkg_tku_painel <- function(r, id) {
  if (!is.list(r) || length(r$versao) != 1L || !r$versao %in% c(1L, 2L) || !identical(r$fonte$cenario_id, id))
    stop("Resumo GPKG inválido ou de outro cenário.", call. = FALSE)
  d <- r$dados
  distancia_colunas(d, c("cenario_id", "ano", "nivel", "modo", "grupo_carga", "produto", "tku", "status_tku"), "Resumo GPKG")
  if (anyNA(d$cenario_id) || any(d$cenario_id != id) || anyNA(d$ano) || any(d$ano != r$fonte$ano) ||
      anyDuplicated(d[c("nivel", "modo", "grupo_carga", "produto")])) stop("Identidade, ano ou categorias inválidos no resumo GPKG.", call. = FALSE)
  geral <- d[d$modo == "Todos", , drop = FALSE]
  if (sum(geral$nivel == "geral") != 1L || !setequal(geral$grupo_carga[geral$nivel == "grupo"], names(distancia_grupos)))
    stop("Resumo geral/grupos incompleto.", call. = FALSE)
  modos <- c(rodoviario = "Rodoviário", ferroviario = "Ferroviário", cabotagem = "Cabotagem", navegacao_interior = "Navegação Interior")
  escolhido <- d$modo == "Todos" | (d$modo %in% names(modos) & d$nivel %in% c("geral", "grupo"))
  z <- d[escolhido, , drop = FALSE]
  if (anyNA(z$tku) || any(!is.finite(z$tku)) || any(z$tku < 0) || any(z$status_tku != "Completo"))
    stop("Há TKU incompleto. A fonte anterior foi preservada; confira o diagnóstico GPKG.", call. = FALSE)
  nivel <- z$nivel
  nivel[z$modo != "Todos" & z$nivel == "geral"] <- "modo"
  nivel[z$modo != "Todos" & z$nivel == "grupo"] <- "modo_grupo"
  out <- data.frame(nivel = nivel, modo = ifelse(z$modo == "Todos", "", unname(modos[z$modo])),
    grupo_carga = z$grupo_carga, nome_grupo = ifelse(nivel %in% c("grupo", "modo_grupo"),
      unname(distancia_grupos[z$grupo_carga]), ""), produto = z$produto, tku = z$tku)
  out <- validar_resultado(out, "tku", paste("TKU do GPKG", id))
  modal <- out[out$nivel == "modo", ]
  mg <- out[out$nivel == "modo_grupo", ]
  if (nrow(modal) != 4L || nrow(mg) != 24L || !setequal(modal$modo, unname(modos))) stop("Resumo modal incompleto.", call. = FALSE)
  total <- out$tku[out$nivel == "geral"]
  if (abs(sum(modal$tku)-total) > max(1e-6, abs(total)*1e-10)) stop("TKU modal não reproduz o total.", call. = FALSE)
  g <- r$gtype
  distancia_colunas(g, c("links", "considerado"), "Auditoria GTYPE")
  aud <- data.frame(n_links_arquivo = sum(g$links), n_links_considerados = sum(g$links[g$considerado]),
    n_links_descartados = sum(g$links[!g$considerado]), tku_total = total,
    soma_tku_produtos = sum(out$tku[out$nivel == "produto"]), soma_tku_grupos = sum(out$tku[out$nivel == "grupo"]))
  list(tku = out, auditoria = validar_resultado(aud, "auditoria_tku", paste("Auditoria", id)), ano = r$fonte$ano)
}

adotar_tku_gpkg <- function(pasta, cadastro) {
  resultados <- lapply(cadastro$cenario_id, function(id) {
    tryCatch({
      origem <- file.path(pasta,"02_cenarios",id,"02_processados","distancia_media","gpkg","resumo.rds")
      if (!file.exists(origem)) stop("Resumo ausente. Execute o script 16 para este cenário.", call. = FALSE)
      r <- readRDS(origem)
      if (!identical(r$assinatura, distancia_info(r$fonte$arquivo))) stop("O GPKG mudou. Atualize o resumo pelo script 16.", call. = FALSE)
      novo <- distancia_gpkg_tku_painel(r, id)
      destino <- file.path(pasta,"02_cenarios",id,"02_processados")
      arquivos <- file.path(destino,c("tku.csv","auditoria_tku.csv"))
      anterior <- tryCatch({d <- distancia_ler_tku(arquivos[1]); d$tku[d$nivel == "geral"]},error=function(e)NA_real_)
      backup <- file.path(pasta,"04_exportacoes","backup_antes_tku_gpkg",id,
        paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",basename(tempfile())))
      dir.create(backup, recursive=TRUE, showWarnings=FALSE)
      existentes <- file.exists(arquivos)
      if (any(existentes) && !all(file.copy(arquivos[existentes],file.path(backup,basename(arquivos[existentes])))))
        stop("Não foi possível guardar o TKU anterior. Nenhum TKU alterado.", call. = FALSE)
      dir.create(destino,recursive=TRUE,showWarnings=FALSE)
      temporarios <- c(tempfile("tku_",tmpdir=destino),tempfile("auditoria_",tmpdir=destino))
      on.exit(unlink(temporarios),add=TRUE)
      write.csv(novo$tku,temporarios[1],row.names=FALSE,fileEncoding="UTF-8")
      write.csv(novo$auditoria,temporarios[2],row.names=FALSE,fileEncoding="UTF-8")
      distancia_ler_tku(temporarios[1])
      validar_resultado(ler_csv(temporarios[2]),"auditoria_tku",id)
      tryCatch({
        if (!all(file.copy(temporarios, arquivos, overwrite = TRUE))) stop("Falha ao publicar o TKU.")
      }, error = function(e) {
        if (any(existentes)) file.copy(file.path(backup, basename(arquivos[existentes])), arquivos[existentes], overwrite = TRUE)
        if (any(!existentes)) unlink(arquivos[!existentes])
        stop(conditionMessage(e), call. = FALSE)
      })
      data.frame(cenario_id=id,status="Integrado",ano=novo$ano,tku_anterior=anterior,
        tku_gpkg=novo$auditoria$tku_total,observacao=paste("Backup:",backup))
    },error=function(e)data.frame(cenario_id=id,status="Erro",ano=NA_integer_,tku_anterior=NA_real_,
      tku_gpkg=NA_real_,observacao=conditionMessage(e)))
  })
  out <- do.call(rbind,resultados)
  distancia_gpkg_csv(out,file.path(pasta,"03_comparacoes","integracao_tku_gpkg.csv"))
  out
}

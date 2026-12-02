# Matrizes de demanda: 2023 = toneladas; 2050 = ton_2050.
# A leitura pesada ocorre na preparação em lote, nunca ao abrir uma sessão.
matriz_exigir <- function(pacote) {
  if (!requireNamespace(pacote, quietly = TRUE))
    stop("Instale o pacote ", pacote, " e execute scripts/10_preparar_matrizes.R.", call. = FALSE)
}

matriz_chave <- function(x) {
  z <- iconv(trimws(as.character(x)), from = "UTF-8", to = "ASCII//TRANSLIT")
  tolower(gsub("[^a-zA-Z0-9]+", " ", z))
}

matriz_csv <- function(arquivo) {
  ler_csv(arquivo, ";")
}

matriz_gravar_csv <- function(d, arquivo) {
  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  write.table(d, arquivo, sep = ";", row.names = FALSE, quote = TRUE,
    na = "", fileEncoding = "UTF-8")
}

matriz_colunas <- function(d, campos, contexto) {
  faltam <- setdiff(campos, names(d))
  if (length(faltam)) stop(contexto, ": faltam ", paste(faltam, collapse = ", "), call. = FALSE)
}

matriz_ufs <- function() {
  data.frame(codigo = c("11","12","13","14","15","16","17","21","22","23","24","25","26","27","28","29","31","32","33","35","41","42","43","50","51","52","53"),
    sigla = c("RO","AC","AM","RR","PA","AP","TO","MA","PI","CE","RN","PB","PE","AL","SE","BA","MG","ES","RJ","SP","PR","SC","RS","MS","MT","GO","DF"),
    nome = c("Rondônia","Acre","Amazonas","Roraima","Pará","Amapá","Tocantins","Maranhão","Piauí","Ceará","Rio Grande do Norte","Paraíba","Pernambuco","Alagoas","Sergipe","Bahia","Minas Gerais","Espírito Santo","Rio de Janeiro","São Paulo","Paraná","Santa Catarina","Rio Grande do Sul","Mato Grosso do Sul","Mato Grosso","Goiás","Distrito Federal"),
    stringsAsFactors = FALSE)
}

matriz_caminho <- function(pasta, caminho) {
  if (grepl("^([A-Za-z]:[/\\\\]|/|\\\\\\\\)", caminho)) caminho else file.path(pasta, caminho)
}

# Sem cadastro adicional, cada rodada usa seu próprio matriz.rds.
# Vínculos de demanda compartilhada são opcionais e precisam ser explícitos.
matriz_fontes <- function(pasta, ids) {
  if (!length(ids)) return(data.frame(cenario_id = character(), arquivo_rds = character(), nome_matriz = character(), arquivo_processado = character()))
  todos <- ids
  nomes <- setNames(ids, ids)
  cad <- file.path(pasta, "01_cadastros", "cenarios.csv")
  if (file.exists(cad)) {
    c <- matriz_csv(cad); todos <- unique(c(c$cenario_id, ids))
    if ("nome" %in% names(c)) nomes <- c(setNames(c$nome, c$cenario_id), nomes[!names(nomes) %in% c$cenario_id])
  }
  if (any(is.na(todos) | !grepl("^[a-z0-9][a-z0-9_]*$", todos))) stop("Cadastro de cenários: ID inválido para a pasta da matriz.", call. = FALSE)
  d <- data.frame(cenario_id = todos,
    arquivo_rds = file.path("02_cenarios", todos, "01_brutos", "01_matrizes", "matriz.rds"),
    nome_matriz = paste("Demanda", unname(nomes[todos])), stringsAsFactors = FALSE)
  arq <- file.path(pasta, "01_cadastros", "matrizes.csv")
  if (file.exists(arq)) {
    m <- matriz_csv(arq)
    matriz_colunas(m, c("cenario_id", "arquivo_rds", "nome_matriz"), "Cadastro de matrizes")
    if (anyDuplicated(m$cenario_id) || any(is.na(m$arquivo_rds) | !nzchar(m$arquivo_rds)))
      stop("Cadastro de matrizes: IDs repetidos ou caminho vazio.", call. = FALSE)
    j <- match(d$cenario_id, m$cenario_id); sel <- !is.na(j)
    d[sel, c("arquivo_rds", "nome_matriz")] <- m[j[sel], c("arquivo_rds", "nome_matriz")]
  }
  d$arquivo_rds <- vapply(d$arquivo_rds, function(x) matriz_caminho(pasta, x), character(1))
  chaves <- vapply(d$arquivo_rds, normalizePath, character(1), winslash = "/", mustWork = FALSE)
  if (.Platform$OS.type == "windows") chaves <- tolower(chaves)
  saidas <- file.path(pasta, "02_cenarios", d$cenario_id, "02_processados", "matrizes", "demanda_2023_2050.rds")
  # As versões que apontam explicitamente ao mesmo arquivo usam o mesmo cache.
  # O destino permanece dentro do painel mesmo quando a fonte está em outra pasta.
  d$arquivo_processado <- saidas[match(chaves, chaves)]
  d[match(ids, d$cenario_id), , drop = FALSE]
}

matriz_catalogo_produtos <- function(pasta, nomes) {
  arq <- file.path(pasta, "01_cadastros", "produtos_matrizes.csv")
  if (!file.exists(arq)) arq <- file.path(pasta, "01_cadastros", "produtos_matrizes.modelo.csv")
  d <- matriz_csv(arq)
  matriz_colunas(d, c("produto_original", "produto", "grupo_carga"), "Produtos das matrizes")
  chave <- matriz_chave(d$produto_original)
  if (anyNA(chave) || anyDuplicated(chave)) stop("Produtos das matrizes: nomes duplicados após normalização.", call. = FALSE)
  nomes <- sort(unique(as.character(nomes)))
  j <- match(matriz_chave(nomes), chave)
  p <- data.frame(produto_original = nomes, produto = d$produto[j], grupo_carga = d$grupo_carga[j], stringsAsFactors = FALSE)
  falta <- is.na(p$produto) | !nzchar(p$produto) | is.na(p$grupo_carga) | !nzchar(p$grupo_carga)
  p$produto[falta] <- p$produto_original[falta]
  p$grupo_carga[falta] <- "Sem classificação"
  p$produto_id <- paste(p$grupo_carga, matriz_chave(p$produto), sep = "|")
  p$classificado <- !falta
  p
}

# Ponto dentro do polígono municipal, em projeção métrica. Não é localização
# de estabelecimento nem centroide ponderado por produção.
matriz_pontos_ibge <- function(arquivo_shp) {
  matriz_exigir("sf")
  g <- sf::st_read(arquivo_shp, quiet = TRUE, stringsAsFactors = FALSE)
  matriz_colunas(g, c("CD_MUN", "NM_MUN", "SIGLA_UF"), "Malha municipal IBGE 2022")
  if (is.na(sf::st_crs(g))) stop("A malha municipal está sem sistema de coordenadas.", call. = FALSE)
  geom <- sf::st_geometry(sf::st_transform(g, 5880))
  geom <- sf::st_make_valid(geom)
  pontos <- suppressWarnings(sf::st_point_on_surface(geom))
  xy <- sf::st_coordinates(sf::st_transform(pontos, 4326))
  if (nrow(xy) != nrow(g)) stop("A malha não gerou um ponto por município.", call. = FALSE)
  d <- data.frame(zona_id = as.character(g$CD_MUN), codigo_ibge = as.character(g$CD_MUN),
    zona_nome = as.character(g$NM_MUN), uf = as.character(g$SIGLA_UF), tipo_zona = "Município",
    latitude = xy[,2], longitude = xy[,1],
    ponto_referencia = "Ponto interno da malha municipal IBGE 2022", stringsAsFactors = FALSE)
  if (anyDuplicated(d$zona_id) || any(!is.finite(d$latitude) | !is.finite(d$longitude)))
    stop("Cadastro IBGE com IDs repetidos ou pontos inválidos.", call. = FALSE)
  d
}

matriz_preparar_geografia <- function(pasta, baixar = TRUE, arquivo_shp = "") {
  destino <- file.path(pasta, "01_cadastros", "zonas_ibge_2022.csv")
  if (file.exists(destino) && !nzchar(arquivo_shp)) return(invisible(destino))
  if (!nzchar(arquivo_shp)) {
    geo <- file.path(pasta, "01_cadastros", "geografia", "ibge_2022")
    dir.create(geo, recursive = TRUE, showWarnings = FALSE)
    arquivo_shp <- file.path(geo, "BR_Municipios_2022.shp")
    if (!file.exists(arquivo_shp)) {
      if (!baixar) stop("Informe arquivo_shp ou habilite baixar_geografia para preparar os pontos municipais.", call. = FALSE)
      url <- "https://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_municipais/municipio_2022/Brasil/BR/BR_Municipios_2022.zip"
      zip <- file.path(geo, "BR_Municipios_2022.zip")
      if (!file.exists(zip)) {
        message("Baixando uma vez a malha municipal IBGE 2022 (aproximadamente 194 MB).")
        anterior <- getOption("timeout"); options(timeout = max(1200, anterior)); on.exit(options(timeout = anterior), add = TRUE)
        tmp <- tempfile(tmpdir = geo, fileext = ".zip")
        on.exit(unlink(tmp), add = TRUE)
        utils::download.file(url, tmp, mode = "wb", method = "libcurl")
        if (!length(utils::unzip(tmp, list = TRUE)$Name)) stop("Download da malha municipal inválido.", call. = FALSE)
        if (!file.rename(tmp, zip)) stop("Não foi possível gravar o ZIP municipal.", call. = FALSE)
      }
      utils::unzip(zip, exdir = geo)
    }
  }
  d <- matriz_pontos_ibge(arquivo_shp)
  matriz_gravar_csv(d, destino)
  message("Pontos municipais preparados: ", nrow(d), ".")
  invisible(destino)
}

matriz_zonas <- function(pasta, ids) {
  ids <- sort(unique(as.character(ids)))
  if (!length(ids)) return(data.frame(zona_id = character(), codigo_ibge = character(), zona_nome = character(),
    uf = character(), tipo_zona = character(), latitude = numeric(), longitude = numeric(), ponto_referencia = character()))
  d <- data.frame(zona_id = ids, codigo_ibge = "", zona_nome = paste("Zona", ids),
    uf = "Sem cadastro", tipo_zona = "Zona não municipal", latitude = NA_real_, longitude = NA_real_,
    ponto_referencia = "Localização sem cadastro", stringsAsFactors = FALSE)
  ext <- file.path(pasta, "01_cadastros", "zonas_externas_matrizes.csv")
  if (!file.exists(ext)) ext <- file.path(pasta, "01_cadastros", "zonas_externas_matrizes.modelo.csv")
  if (file.exists(ext)) {
    e <- matriz_csv(ext); matriz_colunas(e, c("zona_id", "zona_nome"), "Zonas externas")
    if (anyDuplicated(e$zona_id)) stop("Cadastro de zonas externas duplicado.", call. = FALSE)
    j <- match(ids, e$zona_id); s <- !is.na(j)
    d$zona_nome[s] <- e$zona_nome[j[s]]; d$uf[s] <- "Exterior"; d$tipo_zona[s] <- "Zona externa"
  }
  u <- matriz_ufs(); j <- match(ids, u$codigo); s <- !is.na(j)
  d$zona_nome[s] <- paste("Zona agregada ·", u$nome[j[s]])
  d$uf[s] <- u$sigla[j[s]]; d$tipo_zona[s] <- "Zona agregada"
  # O cadastro manual tem prioridade; somente os campos preenchidos substituem a referência.
  for (arq in c("zonas_municipios_ibge.csv", "zonas_ibge_2022.csv", "zonas.csv")) {
    caminho <- file.path(pasta, "01_cadastros", arq)
    if (!file.exists(caminho)) next
    z <- matriz_csv(caminho); matriz_colunas(z, "zona_id", arq)
    if (anyDuplicated(z$zona_id)) stop(arq, ": zona_id duplicado.", call. = FALSE)
    j <- match(ids, z$zona_id); s <- which(!is.na(j))
    for (campo in intersect(setdiff(names(d), "zona_id"), names(z))) {
      v <- z[[campo]][j[s]]; informado <- !is.na(v) & nzchar(trimws(v))
      if (campo %in% c("latitude", "longitude")) {
        v <- suppressWarnings(as.numeric(v))
        if (any(informado & !is.finite(v))) stop(arq, ": coordenada não numérica.", call. = FALSE)
      }
      d[[campo]][s[informado]] <- v[informado]
    }
  }
  par <- is.finite(d$latitude) & is.finite(d$longitude)
  if (any(xor(is.finite(d$latitude), is.finite(d$longitude))) ||
      any(par & (abs(d$latitude) > 90 | abs(d$longitude) > 180)))
    stop("Cadastro das zonas: confira os pares latitude/longitude em graus.", call. = FALSE)
  d
}

matriz_soma <- function(x) if (any(is.finite(x))) sum(x[is.finite(x)]) else NA_real_

# Totais disponíveis e comparação dos mesmos registros são guardados separadamente.
matriz_resumir <- function(d, por = character()) {
  matriz_exigir("data.table")
  r <- d[, {
    a <- is.finite(ton_2023); b <- is.finite(ton_2050); ambos <- a & b
    list(ton_2023 = matriz_soma(ton_2023), ton_2050 = matriz_soma(ton_2050),
      registros = .N, ausentes_2023 = sum(!a), ausentes_2050 = sum(!b),
      comparaveis = sum(ambos), comum_2023 = matriz_soma(ton_2023[ambos]), comum_2050 = matriz_soma(ton_2050[ambos]))
  }, by = por]
  r <- as.data.frame(r)
  r$diferenca_t <- r$comum_2050 - r$comum_2023
  r$variacao_pct <- ifelse(is.finite(r$comum_2023) & r$comum_2023 > 0,
    100 * r$diferenca_t / r$comum_2023, ifelse(r$comum_2023 == 0 & r$comum_2050 == 0, 0, NA_real_))
  r
}

# Resumos compactos para abrir a aba sem descompactar toda a matriz OD.
# Cada resumo conserva separadamente volumes disponíveis e registros comparáveis.
matriz_resumos_rapidos_arquivo <- function(destino) {
  file.path(dirname(destino), "resumos_rapidos.rds")
}

matriz_criar_resumos_rapidos <- function(destino, objeto = NULL, forcar = FALSE) {
  arquivo <- matriz_resumos_rapidos_arquivo(destino)
  info <- file.info(destino)
  token <- paste(info$size, as.numeric(info$mtime), sep = "|")
  if (!forcar && file.exists(arquivo)) {
    antigo <- tryCatch(readRDS(arquivo), error = function(e) NULL)
    if (!is.null(antigo) && identical(antigo$versao, 1L) &&
        identical(antigo$token, token)) return("Já resumido")
  }
  if (is.null(objeto)) objeto <- readRDS(destino)
  data.table::setDT(objeto$od)
  resumo <- list(
    total = matriz_resumir(objeto$od),
    origem = matriz_resumir(objeto$od, "mun_origem"),
    destino = matriz_resumir(objeto$od, "mun_destino"),
    produto = matriz_resumir(objeto$od, "produto_id")
  )
  leve <- list(versao = 1L, token = token, assinatura = objeto$assinatura,
    produtos = objeto$produtos, zona_ids = objeto$zona_ids,
    origens = unique(objeto$od$mun_origem), destinos = unique(objeto$od$mun_destino),
    resumos = resumo)
  tmp <- tempfile("resumo_", tmpdir = dirname(arquivo), fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(leve, tmp, compress = "gzip")
  if (.Platform$OS.type == "windows" && file.exists(arquivo)) unlink(arquivo)
  if (!file.rename(tmp, arquivo)) stop("Falha ao gravar resumos rápidos.", call. = FALSE)
  "Resumos preparados"
}

matriz_carregar_rapido <- function(pasta, ids) {
  fontes <- matriz_fontes(pasta, ids)
  dados <- list(); problemas <- character()
  for (i in seq_len(nrow(fontes))) {
    f <- fontes[i, ]; id <- f$cenario_id
    z <- tryCatch({
      destino <- f$arquivo_processado
      if (!file.exists(destino)) stop("Matriz processada ainda indisponível.")
      arquivo <- matriz_resumos_rapidos_arquivo(destino)
      if (!file.exists(arquivo)) stop("Execute scripts/10_preparar_matrizes.R para gerar o resumo rápido.")
      m <- readRDS(arquivo)
      info <- file.info(destino)
      if (!identical(m$versao, 1L) ||
          !identical(m$token, paste(info$size, as.numeric(info$mtime), sep = "|")))
        stop("Resumo rápido desatualizado. Execute scripts/10_preparar_matrizes.R.")
      cad <- file.path(pasta, "01_cadastros", "produtos_matrizes.csv")
      if (!file.exists(cad)) cad <- file.path(pasta, "01_cadastros", "produtos_matrizes.modelo.csv")
      if (!identical(unname(tools::md5sum(cad)), m$assinatura$cadastro_md5))
        stop("Classificação alterada. Reprepare as matrizes.")
      m
    }, error = function(e) e)
    if (inherits(z, "error")) problemas[id] <- conditionMessage(z) else dados[[id]] <- z
  }
  fontes$demanda_compartilhada <- duplicated(fontes$arquivo_processado) |
    duplicated(fontes$arquivo_processado, fromLast = TRUE)
  list(dados = dados, problemas = problemas, fontes = fontes)
}

matriz_preparar_arquivo <- function(pasta, arquivo_rds, destino, forcar = FALSE) {
  matriz_exigir("data.table")
  if (!file.exists(arquivo_rds)) stop("Matriz ainda não encontrada: ", arquivo_rds, call. = FALSE)
  cadastro <- file.path(pasta, "01_cadastros", "produtos_matrizes.csv")
  if (!file.exists(cadastro)) cadastro <- file.path(pasta, "01_cadastros", "produtos_matrizes.modelo.csv")
  info <- file.info(arquivo_rds)
  assinatura <- list(arquivo = normalizePath(arquivo_rds, winslash = "/"), bytes = info$size,
    modificado = as.numeric(info$mtime), cadastro_md5 = unname(tools::md5sum(cadastro)))
  manifesto <- file.path(dirname(destino), "manifesto.rds")
  if (!forcar && file.exists(destino) && file.exists(manifesto) && identical(readRDS(manifesto)$assinatura, assinatura)) {
    status_resumo <- matriz_criar_resumos_rapidos(destino)
    return(list(status = paste("Já preparado ·", status_resumo), destino = destino))
  }
  message("Lendo a matriz (uma vez): ", arquivo_rds)
  d <- readRDS(arquivo_rds)
  if (!is.data.frame(d)) stop("A matriz precisa ser data.frame/data.table.", call. = FALSE)
  campos <- c("mun_origem", "mun_destino", "macro_produto", "toneladas", "ton_2050")
  matriz_colunas(d, campos, "Matriz RDS")
  data.table::setDT(d)
  remover <- setdiff(names(d),campos)
  if (length(remover)) data.table::set(d, j = remover, value = NULL)
  data.table::setnames(d, "toneladas", "ton_2023")
  for (campo in c("mun_origem", "mun_destino", "macro_produto")) {
    v <- trimws(as.character(d[[campo]]))
    if (any(is.na(v) | !nzchar(v))) stop(campo, ": chave ausente. Revise a fonte antes de importar.", call. = FALSE)
    data.table::set(d, j = campo, value = v)
  }
  for (campo in c("ton_2023", "ton_2050")) {
    if (!is.numeric(d[[campo]])) stop(campo, ": o volume deve ser numérico.", call. = FALSE)
    if (any(is.infinite(d[[campo]])) || any(d[[campo]] < 0, na.rm = TRUE))
      stop(campo, ": volume negativo ou infinito. Nenhuma correção automática foi aplicada.", call. = FALSE)
  }
  produtos <- matriz_catalogo_produtos(pasta, d$macro_produto)
  d[, produto_id := produtos$produto_id[match(macro_produto, produtos$produto_original)]]
  data.table::set(d, j = "macro_produto", value = NULL)
  data.table::setcolorder(d, c("mun_origem", "mun_destino", "produto_id", "ton_2023", "ton_2050"))
  ids <- unique(c(d$mun_origem, d$mun_destino))
  total <- matriz_resumir(d)
  catalogo <- unique(produtos[c("produto_id", "produto", "grupo_carga")])
  objeto <- list(versao_formato = 1L, od = d, produtos = catalogo, zona_ids = ids,
    assinatura = assinatura, auditoria = total, classificacao = produtos,
    interpretacao_anos = c(`2023` = "toneladas", `2050` = "ton_2050"))
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(destino), fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  message("Gravando o cache com apenas 2023 e 2050. Os valores ausentes permanecem ausentes.")
  saveRDS(objeto, tmp, compress = "gzip")
  if (!file.copy(tmp, destino, overwrite = TRUE)) stop("Não foi possível gravar o resultado preparado.", call. = FALSE)
  saveRDS(list(assinatura = assinatura, preparado_em = Sys.time(), resumo = total), manifesto)
  matriz_criar_resumos_rapidos(destino, objeto = objeto, forcar = TRUE)
  audit <- file.path(dirname(dirname(dirname(destino))), "04_auditoria", "matrizes")
  matriz_gravar_csv(produtos, file.path(audit, "produtos_classificados.csv"))
  matriz_gravar_csv(total, file.path(audit, "volumes_2023_2050.csv"))
  faltas <- d[is.na(ton_2023) | is.na(ton_2050)]
  if (nrow(faltas)) matriz_gravar_csv(as.data.frame(faltas), file.path(audit, "registros_com_volume_ausente.csv"))
  zonas <- matriz_zonas(pasta, ids)
  pendentes <- zonas[!is.finite(zonas$latitude) | !is.finite(zonas$longitude), , drop = FALSE]
  matriz_gravar_csv(pendentes, file.path(audit, "zonas_sem_localizacao.csv"))
  list(status = "Preparado", destino = destino, resumo = total)
}

.matrizes_cache <- new.env(parent = emptyenv())
matriz_carregar <- function(pasta, ids) {
  fontes <- matriz_fontes(pasta, ids)
  dados <- list(); problemas <- character()
  for (i in seq_len(nrow(fontes))) {
    f <- fontes[i, ]; id <- f$cenario_id
    z <- tryCatch({
      if (!file.exists(f$arquivo_processado)) {
        if (file.exists(f$arquivo_rds)) stop("Execute scripts/10_preparar_matrizes.R para preparar esta matriz.", call. = FALSE)
        stop("Esta versão ainda não tem matriz.rds cadastrada.", call. = FALSE)
      }
      matriz_exigir("data.table")
      info <- file.info(f$arquivo_processado)
      chave <- normalizePath(f$arquivo_processado, winslash = "/")
      token <- paste(info$size, as.numeric(info$mtime))
      c <- if (exists(chave, .matrizes_cache, inherits = FALSE)) get(chave, .matrizes_cache) else NULL
      if (is.null(c) || !identical(c$token, token)) {
        r <- readRDS(f$arquivo_processado)
        if (!identical(r$versao_formato, 1L)) stop("Formato de matriz preparado incompatível.", call. = FALSE)
        matriz_colunas(r$od, c("mun_origem", "mun_destino", "produto_id", "ton_2023", "ton_2050"), "Cache da matriz")
        data.table::setDT(r$od)
        c <- list(token = token, dados = r)
      }
      c$usado <- as.numeric(Sys.time())
      assign(chave, c, .matrizes_cache)
      chaves_cache <- ls(.matrizes_cache, all.names = TRUE)
      if (length(chaves_cache) > 2L) {
        tempos <- vapply(chaves_cache, function(k) get(k, .matrizes_cache)$usado, numeric(1))
        remover <- setdiff(chaves_cache[order(tempos)][seq_len(length(chaves_cache) - 2L)], chave)
        if (length(remover)) rm(list = remover, envir = .matrizes_cache)
      }
      r <- c$dados
      cat <- file.path(pasta, "01_cadastros", "produtos_matrizes.csv")
      if (!file.exists(cat)) cat <- file.path(pasta, "01_cadastros", "produtos_matrizes.modelo.csv")
      if (!identical(unname(tools::md5sum(cat)), r$assinatura$cadastro_md5))
        stop("A classificação de produtos mudou. Execute novamente scripts/10_preparar_matrizes.R.", call. = FALSE)
      # Checa o manifesto pequeno, sem reler os 2,8 GB da matriz original.
      if (file.exists(f$arquivo_rds)) {
        bruto <- file.info(f$arquivo_rds)
        if (!identical(normalizePath(f$arquivo_rds, winslash = "/"), r$assinatura$arquivo) ||
            !identical(as.numeric(bruto$size), as.numeric(r$assinatura$bytes)) ||
            !identical(as.numeric(bruto$mtime), r$assinatura$modificado))
          stop("A matriz original mudou. Execute novamente scripts/10_preparar_matrizes.R.", call. = FALSE)
      }
      r
    }, error = function(e) e)
    if (inherits(z, "error")) problemas[id] <- conditionMessage(z) else dados[[id]] <- z
  }
  repetidas <- duplicated(fontes$arquivo_processado) | duplicated(fontes$arquivo_processado, fromLast = TRUE)
  fontes$demanda_compartilhada <- repetidas
  list(dados = dados, problemas = problemas, fontes = fontes)
}

matriz_recortar <- function(m, zonas, grupo = "Todos", produto = "Todos", uf_o = "Todos", uf_d = "Todos", origem = "Todos", destino = "Todos") {
  d <- m$od
  p <- m$produtos

  grupos <- as.character(grupo)
  grupos <- grupos[!is.na(grupos) & nzchar(grupos) & grupos != "Todos"]
  produtos_sel <- as.character(produto)
  produtos_sel <- produtos_sel[!is.na(produtos_sel) & nzchar(produtos_sel) & produtos_sel != "Todos"]

  # Se houver produtos específicos, eles podem pertencer a grupos diferentes.
  # Nesse caso, o conjunto final é a UNIÃO entre:
  # - produtos pertencentes aos grupos marcados; e
  # - produtos explicitamente marcados.
  ids_grupo <- if (length(grupos)) p$produto_id[p$grupo_carga %in% grupos] else character()
  ids_prod <- if (length(produtos_sel)) produtos_sel else character()

  if (length(grupos) || length(produtos_sel)) {
    ids <- unique(c(ids_grupo, ids_prod))
    p <- p[p$produto_id %in% ids, , drop = FALSE]
  }
  if (nrow(p) != nrow(m$produtos)) d <- d[produto_id %in% p$produto_id]
  # Filtros geográficos vetoriais: cada seleção múltipla usa união interna.
  # Filtros diferentes são aplicados em conjunto (interseção).
  limpar_selecao <- function(x) {
    x <- as.character(x)
    unique(x[!is.na(x) & nzchar(x) & x != "Todos"])
  }
  uf_o <- limpar_selecao(uf_o); uf_d <- limpar_selecao(uf_d)
  origem <- limpar_selecao(origem); destino <- limpar_selecao(destino)
  if (length(uf_o)) d <- d[mun_origem %in% zonas$zona_id[zonas$uf %in% uf_o]]
  if (length(uf_d)) d <- d[mun_destino %in% zonas$zona_id[zonas$uf %in% uf_d]]
  if (length(origem)) d <- d[mun_origem %in% origem]
  if (length(destino)) d <- d[mun_destino %in% destino]
  d
}

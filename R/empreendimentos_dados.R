# Empreendimentos: volumes exclusivos do SQLite; geometria do cache existente.
# Nao altera GPKG, Carregamentos ou outras abas.
emp_ids <- function(x) {
  x <- as.character(x)
  unique(x[!is.na(x) & nzchar(trimws(x)) & !x %in% c("Todos", "TODOS", "TOTAL")])
}
emp_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))
# Totais conhecidos: ausencias nao apagam os dados disponiveis.
emp_soma <- function(x) if (!length(x) || !any(is.finite(x))) NA_real_ else sum(x[is.finite(x)])
emp_cobertura <- function(x) if (!length(x)) NA_real_ else 100 * mean(is.finite(x))
emp_max <- function(x) if (!any(is.finite(x))) NA_real_ else max(x[is.finite(x)])
emp_soma_ponderada <- function(v, fator) {
  out <- v * fator
  out[is.finite(v) & v == 0] <- 0
  out
}
emp_fisico <- function(no, de, para) {
  menor <- emp_num(de) <= emp_num(para)
  paste(no, ifelse(menor, de, para), ifelse(menor, para, de), sep = "|")
}
emp_formatar <- function(x, unidade = "", compacto = TRUE, casas = 2L) {
  out <- rep("Não disponível", length(x)); i <- which(is.finite(x))
  if (!length(i)) return(out)
  v <- x[i]; escala <- rep(1, length(v)); sufixo <- rep("", length(v))
  if (compacto) {
    for (regra in list(c(1e4,1e3," mil"),c(1e6,1e6," mi"),c(1e9,1e9," bi"),c(1e12,1e12," tri"))) {
      j <- abs(v) >= as.numeric(regra[1]); escala[j] <- as.numeric(regra[2]); sufixo[j] <- regra[3]
    }
  }
  out[i] <- paste0(formatC(v / escala, format = "f", digits = casas, big.mark = ".", decimal.mark = ","),
    sufixo, if (nzchar(unidade)) paste0(" ", unidade) else "")
  unname(out)
}

emp_ler_cadastro <- function(pasta) {
  ler <- function(nome) {
    arq <- file.path(pasta, "01_cadastros", nome)
    if (!file.exists(arq)) stop("Arquivo não encontrado: ", nome, call. = FALSE)
    d <- read.csv2(arq, colClasses = "character", fileEncoding = "UTF-8-BOM", check.names = FALSE)
    names(d) <- sub("^\ufeff", "", trimws(names(d)))
    d
  }
  cad <- ler("cadastro_empreendimentos_disponiveis.csv")
  a <- ler("associacao_empreendimentos_links.csv")
  if (!all(c("codigo_pnl", "empreendimento", "modal") %in% names(cad)) ||
      !all(c("codigo_pnl", "fisico") %in% names(a))) stop("Confira as colunas dos cadastros de empreendimentos.")
  cad$codigo_pnl <- trimws(cad$codigo_pnl); cad$modal <- trimws(cad$modal)
  a$codigo_pnl <- trimws(a$codigo_pnl)
  if (anyDuplicated(cad$codigo_pnl)) stop("Código de empreendimento duplicado no cadastro.")
  a <- unique(a[c("codigo_pnl", "fisico")])
  # PNL_EXCLUSAO_TRANSBORDOS_20261125
  source(file.path(pasta, "R", "empreendimentos_exclusoes.R"), local = TRUE, encoding = "UTF-8")
  a <- emp_filtrar_transbordos(a, pasta)
  cad <- cad[cad$codigo_pnl %in% a$codigo_pnl, , drop = FALSE]
  if (!nrow(cad)) stop("Nenhum empreendimento com associação disponível.")
  cad <- cad[order(cad$modal, cad$empreendimento), , drop = FALSE]
  list(cadastro = cad, associacao = a)
}
emp_selecionar <- function(base, modos = character(), codigos = character()) {
  cad <- base$cadastro
  modos <- emp_ids(modos); codigos <- emp_ids(codigos)
  if (length(modos)) cad <- cad[cad$modal %in% modos, , drop = FALSE]
  if (length(codigos)) cad <- cad[cad$codigo_pnl %in% codigos, , drop = FALSE]
  assoc <- base$associacao[base$associacao$codigo_pnl %in% cad$codigo_pnl, , drop = FALSE]
  list(cadastro = cad, associacao = assoc, chaves = unique(assoc$fisico))
}
emp_grupos <- function(grupos) {
  g <- intersect(emp_ids(grupos), c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM"))
  if (length(g)) g else c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")
}
emp_diretorio <- function(pasta, id) file.path(pasta, "02_cenarios", id, "02_processados", "empreendimentos")
emp_recorte <- function(m, chaves, grupos = character(), pasta, id) {
  meta <- ler_rds_carregamento(file.path(m$diretorio, "links.rds"))
  obrig <- c("chave", "no", "from", "to", "gtype", "km_geometria", "indice", "com_geometria")
  if (!all(obrig %in% names(meta))) stop("Cache de Carregamentos incompleto em ", id)
  if (anyDuplicated(meta$chave)) stop("Chave direcional duplicada no cache de ", id)
  meta$fisico <- emp_fisico(meta$no, meta$from, meta$to)
  i <- which(meta$fisico %in% chaves)
  if (!length(i)) return(data.frame())
  d <- meta[i, , drop = FALSE]; d$cenario_id <- id
  # Carregamentos fornece somente chaves, geometria e indices para o mapa.
  # Todos os volumes desta aba sao lidos dos atributos preparados do SQLite.
  arq <- file.path(emp_diretorio(pasta, id), "atributos.rds")
  if (!file.exists(arq)) stop("Prepare os dados SQLite de Empreendimentos para ", id)
  x <- ler_rds_carregamento(arq)
  obrig_sqlite <- c("chave", "TIPOEMPR", "FATOREMPR", "T_TOTAL")
  if (!all(obrig_sqlite %in% names(x))) stop("Atributos SQLite incompletos em ", id)
  if (anyDuplicated(x$chave)) stop("Chave duplicada nos atributos de ", id)
  origem <- attr(x, "origem")
  if (!identical(origem$fonte_volumes, "SQLite"))
    stop("Execute novamente  preparar_empreendimentos_sqlite.R para ", id)
  if (!identical(origem$assinatura_carregamentos, m$assinatura))
    stop("A geometria preparada mudou. Prepare novamente Empreendimentos para ", id)
  j <- match(d$chave, x$chave)
  avisos <- character()
  d$fonte_volume <- "SQLite"
  d$sqlite_encontrado <- !is.na(j)
  if (anyNA(j)) avisos <- c(avisos, paste(sum(is.na(j)),
    "links sem correspondencia no SQLite; volumes e indicadores ficam ausentes."))
  ler_volume <- function(campo) {
    if (!campo %in% names(x)) return(rep(NA_real_, nrow(d)))
    emp_num(x[[campo]][j])
  }
  gs <- emp_grupos(grupos)
  vols <- lapply(gs, function(g) ler_volume(paste0("T_", g))); names(vols) <- gs
  d$tu <- if (!length(emp_ids(grupos))) ler_volume("T_TOTAL") else Reduce(`+`, vols)
  d$tku <- emp_soma_ponderada(d$tu, d$km_geometria)
  # Classificacao operacional segue a mesma fonte dos volumes.
  if ("GTYPE" %in% names(x)) {
    k <- which(!is.na(j))
    d$gtype[k] <- as.character(x$GTYPE[j[k]])
  }
  d$tipo_empreendimento <- as.character(x$TIPOEMPR[j])
  d$fator_empreendimento <- emp_num(x$FATOREMPR[j])
  negativos <- is.finite(d$fator_empreendimento) & d$fator_empreendimento < 0
  if (any(negativos)) avisos <- c(avisos, paste(sum(negativos),
    "fatores negativos no SQLite; tratados como ausentes nos indicadores."))
  d$fator_empreendimento[negativos] <- NA_real_
  d$beta_ponderado <- NA_real_; d$beta_distancia <- NA_real_; d$custo_r <- NA_real_
  # Parcela beta × distância separada do custo completo: não chama impedância de R$.
  if (!is.null(x)) {
    betas <- lapply(gs, function(g) {
      campo <- paste0("BETA_", g)
      if (!campo %in% names(x)) return(rep(NA_real_, nrow(d)))
      emp_num(x[[campo]][j])
    })
    peso <- Reduce(`+`, vols)
    beta_ton <- Reduce(`+`, Map(emp_soma_ponderada, vols, betas))
    d$beta_ponderado <- ifelse(is.finite(peso) & peso > 0, beta_ton / peso, NA_real_)
    km_modelo <- if ("LENGTH" %in% names(x)) emp_num(x$LENGTH[j]) else d$km_geometria
    d$beta_distancia <- emp_soma_ponderada(beta_ton, km_modelo)
  }
  custo <- file.path(emp_diretorio(pasta, id), "custos_links.csv")
  if (file.exists(custo)) {
    z <- read.csv2(custo, colClasses = "character", fileEncoding = "UTF-8-BOM")
    if (!all(c("chave", "grupo", "custo_unitario_r_t") %in% names(z))) stop("Colunas inválidas em custos_links.csv de ", id)
    if (anyDuplicated(paste(z$chave, z$grupo))) stop("Custo duplicado por link/grupo em ", id)
    parcelas <- lapply(seq_along(gs), function(k) {
      zz <- z[z$grupo == gs[k], , drop = FALSE]
      emp_soma_ponderada(vols[[k]], emp_num(zz$custo_unitario_r_t[match(d$chave, zz$chave)]))
    })
    d$custo_r <- Reduce(`+`, parcelas)
  }
  # Classificação identificada no LINK exportado. Transbordos ficam sem fator
  # específico: não inventa emissões de operação portuária/ferroviária.
  mapa <- data.frame(gtype = c("1", "2", "4", "15", "16", "17"),
    modo = c("Rodoviário", "Ferroviário", "Cabotagem", "Hidrovias", "Hidrovias", "Cabotagem"))
  arquivo <- file.path(pasta, "01_cadastros", "empreendimentos_modos_emissoes.csv")
  if (file.exists(arquivo)) {
    z <- read.csv2(arquivo, colClasses = "character", fileEncoding = "UTF-8-BOM")
    if (!all(c("gtype", "modo") %in% names(z)) || anyDuplicated(z$gtype) ||
        any(!z$modo %in% unique(emissoes_fatores$modo))) stop("Confira o cadastro de modos de emissões.")
    mapa <- z
  }
  modo <- mapa$modo[match(as.character(d$gtype), mapa$gtype)]
  parcelas <- lapply(seq_along(gs), function(k) {
    fator <- emissoes_fatores$fator_gco2e_tku[match(paste(modo, gs[k]),
                 paste(emissoes_fatores$modo, emissoes_fatores$grupo))]
    emp_soma_ponderada(vols[[k]], d$km_geometria * fator / 1e6)
  })
  d$emissao_tco2e <- Reduce(`+`, parcelas)
  for (k in seq_along(gs)) {
    d[[paste0("tu_", gs[k])]] <- vols[[k]]
    d[[paste0("emissao_", gs[k])]] <- parcelas[[k]]
  }
  if (!file.exists(custo)) avisos <- c(avisos,
    "Custo completo sem fonte por trecho/grupo; disponível somente a parcela beta × distância.")
  attr(d, "avisos") <- avisos
  d
}
emp_resumir <- function(d, id, esperado, problema = "") {
  if (length(problema) != 1L || is.na(problema)) problema <- ""
  r <- data.frame(cenario_id = id, estado = if (nzchar(problema)) problema else "Sem trechos nesta versão",
    links_fisicos = 0L, cobertura_pct = if (nzchar(problema)) NA_real_ else 0,
    extensao_km = NA_real_, tu_max = NA_real_, tku = NA_real_, emissao_tco2e = NA_real_,
    custo_r = NA_real_, beta_distancia = NA_real_, fatores_preenchidos_pct = NA_real_,
    emissao_cobertura_tku_pct = NA_real_, volumes_cobertura_pct = NA_real_,
    tku_cobertura_pct = NA_real_, extensao_cobertura_pct = NA_real_,
    emissao_cobertura_links_pct = NA_real_, custo_cobertura_pct = NA_real_,
    beta_cobertura_pct = NA_real_, links_direcionais = 0L, links_sem_sqlite = 0L)
  if (is.null(d) || !nrow(d)) return(r)
  ch <- unique(d$fisico); g <- match(d$fisico, ch)
  # Mesmo criterio do mapa; evita milhares de chamadas R por filtro.
  ii <- which(is.finite(d$km_geometria)); ii <- ii[order(d$km_geometria[ii], decreasing = TRUE)]
  km <- d$km_geometria[ii[match(seq_along(ch), g[ii])]]
  v <- d$tu; ok <- is.finite(v); v[!ok] <- 0
  tu <- as.vector(rowsum(v, g, reorder = FALSE)); cont <- as.vector(rowsum(as.integer(ok), g, reorder = FALSE))
  tu[cont == 0] <- NA_real_
  total_tku <- emp_soma(d$tku)
  cob <- if (is.finite(total_tku) && total_tku > 0)
    100 * sum(d$tku[is.finite(d$emissao_tco2e) & is.finite(d$tku)]) / total_tku else NA_real_
  sem <- if ("sqlite_encontrado" %in% names(d)) sum(!d$sqlite_encontrado) else 0L
  r$estado <- if (sem > 0 || length(ch) < length(unique(esperado)) || any(!is.finite(d$tku)) || any(!is.finite(d$emissao_tco2e)) ||
    (any(is.finite(d$custo_r)) && any(!is.finite(d$custo_r))))
    "Parcial: soma dos valores disponíveis" else "Disponível"
  r$links_fisicos <- length(ch)
  r$cobertura_pct <- 100 * length(ch) / max(1L, length(unique(esperado)))
  r$extensao_km <- emp_soma(km); r$tu_max <- emp_max(tu); r$tku <- total_tku
  r$emissao_tco2e <- emp_soma(d$emissao_tco2e); r$custo_r <- emp_soma(d$custo_r)
  r$beta_distancia <- emp_soma(d$beta_distancia)
  r$fatores_preenchidos_pct <- emp_cobertura(d$fator_empreendimento)
  r$emissao_cobertura_tku_pct <- cob
  r$volumes_cobertura_pct <- emp_cobertura(d$tu)
  r$tku_cobertura_pct <- emp_cobertura(d$tku)
  r$extensao_cobertura_pct <- emp_cobertura(km)
  r$emissao_cobertura_links_pct <- emp_cobertura(d$emissao_tco2e)
  r$custo_cobertura_pct <- emp_cobertura(d$custo_r)
  r$beta_cobertura_pct <- emp_cobertura(d$beta_distancia)
  r$links_direcionais <- nrow(d); r$links_sem_sqlite <- sem
  r
}
emp_estados <- function(pasta) {
  arquivo <- file.path(pasta, "01_cadastros", "fundo_estados_matrizes.csv")
  if (file.exists(arquivo)) {
    d <- if (requireNamespace("data.table", quietly = TRUE)) {
      tryCatch(data.table::fread(arquivo, data.table = FALSE, showProgress = FALSE), error = function(e) NULL)
    } else NULL
    if (is.null(d) || !all(c("long", "lat", "group") %in% names(d)))
      d <- tryCatch(read.csv2(arquivo, stringsAsFactors = FALSE), error = function(e) NULL)
    if (is.null(d) || !all(c("long", "lat", "group") %in% names(d)))
      d <- tryCatch(read.csv(arquivo, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(d) && all(c("long", "lat", "group") %in% names(d))) return(d)
  }
  if (!requireNamespace("sf", quietly = TRUE)) return(NULL)
  configurado <- Sys.getenv("PNL2050_UFS", unset = "")
  arquivos <- unique(c(configurado, file.path(pasta, "01_cadastros", c("estados.geojson",
    "BR_UF_2022.gpkg", "BR_UF_2022.shp", "estados.gpkg", "limites_estaduais.gpkg")),
    "S:/CGIP/Atividades_modelo/01_cadastros/BR_UF_2022.shp"))
  for (arq in arquivos[nzchar(arquivos) & file.exists(arquivos)]) {
    z <- tryCatch(sf::st_read(arq, quiet = TRUE), error = function(e) NULL)
    if (is.null(z) || nrow(z) < 20L || nrow(z) > 35L || is.na(sf::st_crs(z))) next
    co <- tryCatch(sf::st_coordinates(sf::st_boundary(sf::st_geometry(sf::st_transform(z, 4326)))), error = function(e) NULL)
    if (is.null(co) || !nrow(co)) next
    campos <- grep("^L[0-9]+$", colnames(co), value = TRUE)
    ids <- if (length(campos)) apply(co[, campos, drop = FALSE], 1, paste, collapse = "|") else rep("UF", nrow(co))
    return(data.frame(long = co[,"X"], lat = co[,"Y"], group = ids))
  }
  NULL
}


# Prepara exclusivamente 02_processados/empreendimentos.
# Divergencias com Carregamentos sao auditadas, nunca bloqueiam a preparacao.
emp_preparar_sqlite <- function(pasta, id, sqlite) {
  if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("RSQLite", quietly = TRUE))
    stop("Instale DBI e RSQLite.")
  if (!file.exists(sqlite)) stop("SQLite nao encontrado: ", sqlite)
  manifest <- file.path(pasta, "02_cenarios", id, "02_processados", "rede",
                        "carregamentos", "manifesto.rds")
  if (!file.exists(manifest)) stop("Prepare a geometria de Carregamentos primeiro.")
  m <- readRDS(manifest)
  m$diretorio <- file.path(dirname(manifest), m$geracao)
  meta <- readRDS(file.path(m$diretorio, "links.rds"))
  if (anyDuplicated(meta$chave)) stop("Chaves duplicadas na geometria.")
  base <- emp_ler_cadastro(pasta)
  fisico <- emp_fisico(meta$no, meta$from, meta$to)
  i <- which(fisico %in% base$associacao$fisico)
  if (!length(i)) stop("Nenhum link associado encontrado na geometria.")
  con <- DBI::dbConnect(RSQLite::SQLite(), sqlite, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!"LINK" %in% DBI::dbListTables(con)) stop("Tabela LINK ausente.")
  campos <- DBI::dbListFields(con, "LINK")
  obrig <- c("NO", "FROMNODENO", "TONODENO", "TIPOEMPR", "FATOREMPR", "T_TOTAL",
             paste0("T_", c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")))
  if (!all(obrig %in% campos)) stop("Colunas ausentes: ", paste(setdiff(obrig, campos), collapse = ", "))
  # Leitura completa do LINK, seguida de recorte exato por chave. Sem escrita no banco.
  d <- DBI::dbGetQuery(con, "SELECT * FROM LINK")
  d$chave <- paste(d$NO, d$FROMNODENO, d$TONODENO, sep = "|")
  if (anyDuplicated(d$chave)) stop("Chaves direcionais duplicadas no SQLite.")
  d <- d[d$chave %in% meta$chave[i], , drop = FALSE]
  if (!nrow(d)) stop("Nenhuma chave associada encontrada no SQLite.")
  j <- match(meta$chave[i], d$chave)
  destino <- emp_diretorio(pasta, id)
  dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  aud <- tempfile(paste0("validacao_sqlite_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"), tmpdir = destino)
  dir.create(aud)
  sem <- meta[i[is.na(j)], , drop = FALSE]
  write.csv2(sem, file.path(aud, "links_sem_sqlite.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  sqlite_tu <- emp_num(d$T_TOTAL[j])
  rede_tu <- rep(NA_real_, length(i))
  arquivo_volume <- file.path(m$diretorio, "volumes", "TOTAL.rds")
  if (file.exists(arquivo_volume)) {
    v <- readRDS(arquivo_volume)
    if (length(v) == nrow(meta)) rede_tu <- emp_num(v[i])
  }
  comparavel <- is.finite(rede_tu) & is.finite(sqlite_tu)
  divergente <- comparavel & abs(rede_tu - sqlite_tu) / pmax(1, abs(sqlite_tu)) > 1e-6
  comparacao <- data.frame(chave = meta$chave[i], volume_carregamentos = rede_tu,
    volume_sqlite = sqlite_tu, sqlite_encontrado = !is.na(j), divergente = divergente)
  write.csv2(comparacao, file.path(aud, "comparacao_volumes_por_link.csv"),
    row.names = FALSE, na = "", fileEncoding = "UTF-8")
  controle <- data.frame(cenario_id = id, fonte_volumes = "SQLite",
    links_geometria_associados = length(i), links_sqlite_encontrados = sum(!is.na(j)),
    links_sem_sqlite = sum(is.na(j)), volumes_divergentes_informativos = sum(divergente),
    fatores_negativos = sum(emp_num(d$FATOREMPR) < 0, na.rm = TRUE))
  write.csv2(controle, file.path(aud, "conferencia_fontes.csv"), row.names = FALSE,
    fileEncoding = "UTF-8")
  d$FATOREMPR <- emp_num(d$FATOREMPR)
  attr(d, "origem") <- list(cenario_id = id, fonte_volumes = "SQLite",
    sqlite = normalizePath(sqlite, winslash = "/"), preparado_em = Sys.time(),
    assinatura_carregamentos = m$assinatura, links_sem_sqlite = sum(is.na(j)))
  # Confere resultados antes de substituir os atributos existentes.
  tmp <- tempfile("atributos_", tmpdir = destino, fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(d, tmp)
  teste <- readRDS(tmp)
  if (!identical(teste$chave, d$chave)) stop("Falha na verificacao dos atributos.")
  alvo <- file.path(destino, "atributos.rds")
  if (file.exists(alvo)) {
    backup <- tempfile("atributos_backup_", tmpdir = destino, fileext = ".rds")
    if (!file.copy(alvo, backup)) stop("Falha ao preservar atributos anteriores.")
  }
  if (!file.copy(tmp, alvo, overwrite = TRUE)) stop("Falha ao salvar atributos.")
  links <- emp_recorte(m, unique(base$associacao$fisico), character(), pasta, id)
  cad <- base$cadastro
  resultados <- lapply(seq_len(nrow(cad)), function(k) {
    ch <- base$associacao$fisico[base$associacao$codigo_pnl == cad$codigo_pnl[k]]
    z <- links[links$fisico %in% ch, , drop = FALSE]
    r <- emp_resumir(z, id, ch)
    cbind(cad[k, c("codigo_pnl", "empreendimento", "modal"), drop = FALSE], r)
  })
  resultados <- do.call(rbind, resultados)
  write.csv2(resultados, file.path(aud, "resumo_por_empreendimento.csv"),
    row.names = FALSE, na = "", fileEncoding = "UTF-8")
  total <- emp_resumir(links, id, unique(base$associacao$fisico))
  write.csv2(total, file.path(aud, "resumo_uniao_sem_duplicar.csv"),
    row.names = FALSE, na = "", fileEncoding = "UTF-8")
  print(controle)
  cat("\nConcluido. Volumes de Empreendimentos: SQLite.\n",
      "GPKG e Carregamentos nao foram alterados.\nAuditoria: ", aud,
      "\nReinicie o Shiny.\n", sep = "")
  if (nrow(sem)) message(nrow(sem), " links sem SQLite: mantidos com indicadores ausentes.")
  invisible(list(resumo = total, empreendimentos = resultados, auditoria = aud))
}

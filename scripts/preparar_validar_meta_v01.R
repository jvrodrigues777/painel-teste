# PNL2050 — prepara e valida os dados locais de Empreendimentos.
# Execute este script completo antes de abrir o Shiny.
RAIZ_PAINEL <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
CENARIO_ID <- "meta_v01"
ARQUIVO_SQLITE <- ""  # deixe vazio para selecionar links_export.sqlite3 da meta_v01
BAIXAR_DIVISAS_SE_AUSENTES <- TRUE
ACEITAR_DIVERGENCIA_VOLUMES <- FALSE

preparar_validar_empreendimentos <- function(raiz, id, sqlite, baixar_divisas = TRUE, aceitar_divergencia = FALSE) {
  deps <- c("DBI", "RSQLite", "sf", "plotly", "htmlwidgets", "shiny", "ggplot2", "DT")
  faltam <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltam)) stop("Instale os pacotes ausentes: ", paste(faltam, collapse = ", "), call. = FALSE)
  if (!dir.exists(raiz)) stop("Raiz do painel não encontrada: ", raiz)
  env <- new.env(parent = globalenv())
  for (arq in c("dados.R", "produtos_portos.R", "ferrovias_rede.R", "carregamentos_dados.R", "emissoes_dados.R", "empreendimentos_dados.R"))
    source(file.path(raiz, "R", arq), local = env, encoding = "UTF-8")
  manifest <- file.path(raiz, "02_cenarios", id, "02_processados", "rede", "carregamentos", "manifesto.rds")
  if (!file.exists(manifest)) stop("Carregamentos não preparados para ", id, ". Execute a preparação de Carregamentos desta versão primeiro.")
  m <- readRDS(manifest); m$diretorio <- file.path(dirname(manifest), m$geracao)
  meta <- readRDS(file.path(m$diretorio, "links.rds"))
  if (anyDuplicated(meta$chave)) stop("Chave duplicada na rede preparada.")
  base <- env$emp_ler_cadastro(raiz)
  fisico <- env$emp_fisico(meta$no, meta$from, meta$to)
  recorte <- meta[fisico %in% base$associacao$fisico, , drop = FALSE]
  if (!nrow(recorte)) stop("Nenhum link associado encontrado na rede preparada.")
  con <- DBI::dbConnect(RSQLite::SQLite(), sqlite, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!"LINK" %in% DBI::dbListTables(con)) stop("Tabela LINK ausente no SQLite selecionado.")
  campos <- DBI::dbListFields(con, "LINK")
  obrig <- c("NO", "FROMNODENO", "TONODENO", "TIPOEMPR", "FATOREMPR", "T_TOTAL")
  if (!all(obrig %in% campos)) stop("Colunas ausentes: ", paste(setdiff(obrig, campos), collapse = ", "))
  adicionais <- campos[grepl("^(LENGTH|GTYPE|T_|ALFA_|BETA_|GAMA_|TCUR|IMPLINK)", campos)]
  selecionados <- unique(c(obrig, adicionais))
  DBI::dbWriteTable(con, "emp_chaves", unique(data.frame(NO = recorte$no,
    FROMNODENO = recorte$from, TONODENO = recorte$to)), temporary = TRUE)
  citados <- as.character(DBI::dbQuoteIdentifier(con, selecionados))
  consulta <- paste0("SELECT ", paste(paste0("l.", citados), collapse = ", "),
    " FROM LINK l JOIN emp_chaves e ON l.NO=e.NO AND l.FROMNODENO=e.FROMNODENO AND l.TONODENO=e.TONODENO")
  d <- DBI::dbGetQuery(con, consulta)
  d$chave <- paste(d$NO, d$FROMNODENO, d$TONODENO, sep = "|")
  if (!nrow(d)) stop("Nenhuma chave da rede encontrada no SQLite. Confira se a versão está correta.")
  if (anyDuplicated(d$chave)) stop("SQLite com chaves direcionais duplicadas.")
  destino <- env$emp_diretorio(raiz, id)
  dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  aud <- file.path(destino, paste0("validacao_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  dir.create(aud)
  vol <- readRDS(file.path(m$diretorio, "volumes", "TOTAL.rds"))
  j <- match(d$chave, meta$chave)
  rede_tu <- env$emp_num(vol[j]); sqlite_tu <- env$emp_num(d$T_TOTAL)
  comparavel <- is.finite(rede_tu) & is.finite(sqlite_tu)
  relativo <- abs(rede_tu - sqlite_tu) / pmax(1, abs(sqlite_tu))
  n_div <- sum(comparavel & relativo > 1e-6)
  controle <- data.frame(cenario_id = id, links_rede_associados = nrow(recorte),
    links_sqlite_encontrados = nrow(d), links_sem_sqlite = nrow(recorte) - nrow(d),
    volumes_comparaveis = sum(comparavel), volumes_divergentes = n_div,
    tipos_preenchidos = sum(!is.na(d$TIPOEMPR) & nzchar(trimws(d$TIPOEMPR))),
    fatores_validos = sum(is.finite(env$emp_num(d$FATOREMPR)) & env$emp_num(d$FATOREMPR) >= 0),
    fatores_negativos = sum(env$emp_num(d$FATOREMPR) < 0, na.rm = TRUE))
  write.csv2(controle, file.path(aud, "conferencia_fontes.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv2(as.data.frame(table(d$TIPOEMPR, d$FATOREMPR)), file.path(aud, "tipos_e_fatores.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  if (n_div > 0 && !aceitar_divergencia) stop(n_div,
    " links têm volumes diferentes entre SQLite e Carregamentos. Nenhum atributo anterior foi substituído. ",
    "Confira a versão e atualize Carregamentos. Conferência salva em: ", aud)
  d$FATOREMPR <- env$emp_num(d$FATOREMPR)
  attr(d, "origem") <- list(cenario_id = id, sqlite = normalizePath(sqlite, winslash = "/"),
    preparado_em = Sys.time(), assinatura_carregamentos = m$assinatura, volumes_divergentes = n_div)
  alvo <- file.path(destino, "atributos.rds")
  if (file.exists(alvo)) {
    backup <- paste0(alvo, ".backup_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    if (!file.copy(alvo, backup, overwrite = FALSE)) stop("Falha ao preservar atributos anteriores.")
  }
  saveRDS(d, alvo)
  cat("\nCalculando resultados locais de ", id, "...\n", sep = "")
  links <- env$emp_recorte(m, unique(base$associacao$fisico), character(), raiz, id)
  cad <- base$cadastro
  resultados <- lapply(seq_len(nrow(cad)), function(i) {
    ch <- base$associacao$fisico[base$associacao$codigo_pnl == cad$codigo_pnl[i]]
    z <- links[links$fisico %in% ch, , drop = FALSE]
    r <- env$emp_resumir(z, id, ch)
    cat(sprintf("[%d/%d] %s | %d trechos\n", i, nrow(cad), cad$codigo_pnl[i], r$links_fisicos))
    cbind(cad[i, c("codigo_pnl", "empreendimento", "modal"), drop = FALSE], r)
  })
  resultados <- do.call(rbind, resultados)
  write.csv2(resultados, file.path(aud, "resumo_por_empreendimento.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  total <- env$emp_resumir(links, id, unique(base$associacao$fisico))
  write.csv2(total, file.path(aud, "resumo_uniao_sem_duplicar.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  sem_fator <- links[!is.finite(links$emissao_tco2e) & is.finite(links$tu) & links$tu > 0, , drop = FALSE]
  tab <- if (nrow(sem_fator)) as.data.frame(table(sem_fator$gtype)) else data.frame(GTYPE = character(), Links = integer())
  write.csv2(tab, file.path(aud, "classes_sem_estimativa_completa_emissoes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  estados <- env$emp_estados(raiz)
  if (is.null(estados) && baixar_divisas) {
    arq <- file.path(raiz, "01_cadastros", "estados.geojson")
    tmp <- tempfile(fileext = ".geojson")
    timeout_antigo <- getOption("timeout"); options(timeout = 25)
    on.exit(options(timeout = timeout_antigo), add = TRUE)
    tryCatch({
      utils::download.file("https://raw.githubusercontent.com/henriquemalvar/br-geojson/main/dist/estados.geojson", tmp, mode = "wb", quiet = TRUE)
      ufs <- sf::st_read(tmp, quiet = TRUE)
      if (nrow(ufs) == 27L && !is.na(sf::st_crs(ufs))) file.copy(tmp, arq, overwrite = FALSE)
    }, error = function(e) message("Divisas não obtidas: use PNL2050_UFS ou a malha local de Ferrovias."))
    unlink(tmp); estados <- env$emp_estados(raiz)
  }
  txt <- c(paste("VALIDAÇÃO", id), paste("Preparado em", Sys.time()),
    paste("Empreendimentos com trechos nesta rede:", sum(resultados$links_fisicos > 0)),
    paste("Links direcionais encontrados no SQLite:", nrow(d)),
    paste("Tipos/fatores gravados em:", alvo), paste("Volumes divergentes:", n_div),
    paste("Divisas estaduais:", if (is.null(estados)) "AUSENTES" else "disponíveis"),
    paste("Custo completo:", if (any(is.finite(links$custo_r))) "há valores disponíveis" else "não fornecido; a parcela beta × distância permanece separada"),
    "TKU do painel usa extensão geométrica original; LENGTH do modelo pode diferir.",
    "Empreendimentos com trechos compartilhados não devem ser somados entre si.")
  writeLines(enc2utf8(txt), file.path(aud, "validacao_meta_v01.txt"), useBytes = TRUE)
  cat("\n", paste(txt, collapse = "\n"), "\n\nAuditoria: ", aud, "\nReinicie o app para carregar os dados.\n", sep = "")
  invisible(list(resumo = total, empreendimentos = resultados, auditoria = aud))
}
if (!nzchar(ARQUIVO_SQLITE)) ARQUIVO_SQLITE <- file.choose()
resultado_validacao <- preparar_validar_empreendimentos(RAIZ_PAINEL, CENARIO_ID, ARQUIVO_SQLITE,
  BAIXAR_DIVISAS_SE_AUSENTES, ACEITAR_DIVERGENCIA_VOLUMES)

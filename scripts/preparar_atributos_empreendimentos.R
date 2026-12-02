# Execute no RStudio. Preparação dos dois atributos adicionais, uma versão por vez.
RAIZ_PAINEL <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
CENARIO_ID <- "meta_v01"
# Informe o caminho ou deixe vazio para selecionar o SQLite exportado desta versão.
ARQUIVO_SQLITE <- ""

preparar_atributos_empreendimentos <- function(raiz, id, arquivo) {
  for (p in c("DBI", "RSQLite")) if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  if (!file.exists(arquivo)) stop("SQLite não encontrado.")
  cenario <- file.path(raiz, "02_cenarios", id)
  if (!dir.exists(cenario)) stop("Cenário não encontrado: ", id)
  manifest <- file.path(cenario, "02_processados", "rede", "carregamentos", "manifesto.rds")
  if (!file.exists(manifest)) stop("Prepare primeiro Carregamentos para ", id)
  m <- readRDS(manifest)
  links <- readRDS(file.path(dirname(manifest), m$geracao, "links.rds"))
  assoc <- read.csv2(file.path(raiz, "01_cadastros", "associacao_empreendimentos_links.csv"),
                     colClasses = "character", fileEncoding = "UTF-8-BOM")
  menor <- as.numeric(links$from) <= as.numeric(links$to)
  fisico <- paste(links$no, ifelse(menor, links$from, links$to), ifelse(menor, links$to, links$from), sep = "|")
  recorte <- links[fisico %in% assoc$fisico, , drop = FALSE]
  if (!nrow(recorte)) stop("Nenhum link associado encontrado na rede preparada.")
  con <- DBI::dbConnect(RSQLite::SQLite(), arquivo, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  if (!"LINK" %in% DBI::dbListTables(con)) stop("Tabela LINK ausente.")
  campos <- DBI::dbListFields(con, "LINK")
  obrig <- c("NO", "FROMNODENO", "TONODENO", "TIPOEMPR", "FATOREMPR")
  if (!all(obrig %in% campos)) stop("Colunas ausentes: ", paste(setdiff(obrig, campos), collapse = ", "))
  # A tabela temporária fica na conexão, sem modificar o SQLite original.
  DBI::dbWriteTable(con, "emp_chaves", unique(data.frame(NO = recorte$no,
      FROMNODENO = recorte$from, TONODENO = recorte$to)), temporary = TRUE)
  consulta <- paste0("SELECT CAST(l.NO AS TEXT) AS NO, CAST(l.FROMNODENO AS TEXT) AS FROMNODENO, ",
    "CAST(l.TONODENO AS TEXT) AS TONODENO, l.TIPOEMPR, l.FATOREMPR FROM LINK l JOIN emp_chaves e ON ",
    "l.NO=e.NO AND l.FROMNODENO=e.FROMNODENO AND l.TONODENO=e.TONODENO")
  d <- DBI::dbGetQuery(con, consulta)
  d$chave <- paste(d$NO, d$FROMNODENO, d$TONODENO, sep = "|")
  if (anyDuplicated(d$chave)) stop("SQLite com chave direcional duplicada; confira a exportação.")
  d$FATOREMPR <- suppressWarnings(as.numeric(gsub(",", ".", as.character(d$FATOREMPR), fixed = TRUE)))
  destino <- file.path(cenario, "02_processados", "empreendimentos")
  dir.create(destino, recursive = TRUE, showWarnings = FALSE)
  # Guarda metadados para rastrear a versão e a origem usadas.
  attr(d, "origem") <- list(cenario_id = id, sqlite = normalizePath(arquivo, winslash = "/"),
    preparado_em = Sys.time(), assinatura_carregamentos = m$assinatura)
  alvo <- file.path(destino, "atributos.rds")
  if (file.exists(alvo)) file.copy(alvo, paste0(alvo, ".backup_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  saveRDS(d, alvo)
  message("Cenário: ", id, " | links da rede associados: ", nrow(recorte), " | encontrados no SQLite: ", nrow(d))
  message("Fatores negativos (exibidos como sem informação): ", sum(d$FATOREMPR < 0, na.rm = TRUE))
  message("Salvo: ", alvo, "\nReabra o Shiny ou atualize os dados pelo painel.")
}
if (!nzchar(ARQUIVO_SQLITE)) ARQUIVO_SQLITE <- file.choose()
preparar_atributos_empreendimentos(RAIZ_PAINEL, CENARIO_ID, ARQUIVO_SQLITE)

# ==============================================================================
# DIAGNÓSTICO DA ESTRUTURA PRIMÁRIA DOS PORTOS - PNL2050 11A
#
# SOMENTE LEITURA.
# NÃO altera portos.csv, portos_produtos.csv, associações, GPKG ou caches.
#
# Objetivo:
# rastrear Base 13A e Meta V01:
# GPKG bruto -> produto 501/Minério de Ferro -> GTYPE 12 ->
# cache P_501.rds -> portos.csv -> portos_produtos.csv -> associação de complexos.
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(stringi)
})

RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
CENARIOS <- c("base_13a", "meta_v01")

if (!dir.exists(RAIZ)) stop("Raiz não encontrada: ", RAIZ)

PASTA_SAIDA <- file.path(
  RAIZ, "04_auditorias_locais",
  paste0("diagnostico_estrutura_portos_", format(Sys.time(), "%Y%m%d_%H%M%S"))
)
dir.create(PASTA_SAIDA, recursive = TRUE, showWarnings = FALSE)

cat("\n============================================================\n")
cat("DIAGNÓSTICO DA ESTRUTURA PRIMÁRIA DOS PORTOS\n")
cat("SOMENTE LEITURA - nenhum dado será alterado\n")
cat("Saída:", PASTA_SAIDA, "\n")
cat("============================================================\n\n")

# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

normalizar <- function(x) {
  z <- as.character(x)
  z[is.na(z)] <- ""
  z <- stringi::stri_trans_general(z, "Latin-ASCII")
  z <- tolower(z)
  z <- gsub("[^a-z0-9]+", "", z)
  z
}

texto <- function(x) {
  z <- trimws(as.character(x))
  z[is.na(z)] <- ""
  z
}

numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  z <- trimws(as.character(x))
  z[z %in% c("", "NA", "NaN", "NULL", "-", "—")] <- NA_character_
  z <- gsub(",", ".", z, fixed = TRUE)
  suppressWarnings(as.numeric(z))
}

ler_csv_auto <- function(path) {
  if (!file.exists(path)) return(NULL)
  primeira <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  ns <- lengths(regmatches(primeira, gregexpr(";", primeira, fixed = TRUE)))
  nc <- lengths(regmatches(primeira, gregexpr(",", primeira, fixed = TRUE)))
  sep <- if (length(ns) && ns > nc) ";" else ","
  read.table(
    path, header = TRUE, sep = sep, quote = "\"", comment.char = "",
    check.names = FALSE, stringsAsFactors = FALSE,
    fileEncoding = "UTF-8-BOM", na.strings = c("NA", "NaN")
  )
}

escrever <- function(d, nome) {
  path <- file.path(PASTA_SAIDA, nome)
  write.table(
    d, path, sep = ";", row.names = FALSE, quote = TRUE,
    na = "", fileEncoding = "UTF-8"
  )
  cat("Gerado:", path, "\n")
}

coluna_por_normalizacao <- function(nomes, alvo) {
  n <- normalizar(nomes)
  a <- normalizar(alvo)
  nomes[n == a]
}

ler_camada_portos <- function(arquivo, camada, colunas_desejadas = character()) {
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = arquivo,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tabelas <- DBI::dbListTables(con)
  if (!camada %in% tabelas) {
    stop(
      "Camada/tabela '", camada, "' não encontrada no GPKG. Tabelas: ",
      paste(tabelas, collapse = ", "),
      call. = FALSE
    )
  }

  campos <- DBI::dbListFields(con, camada)

  obrig <- c("NO", "FROMNODENO", "TONODENO", "GTYPE")
  faltam <- setdiff(obrig, campos)
  if (length(faltam)) {
    stop(
      "Tabela ", camada, " sem campos obrigatórios: ",
      paste(faltam, collapse = ", "),
      call. = FALSE
    )
  }

  extras <- intersect(colunas_desejadas, campos)
  basicos <- intersect(c(
    "NO", "FROMNODENO", "TONODENO", "GTYPE",
    "LINK_TYPE", "LINK_NAME", "T_GSM", "T_TOTAL"
  ), campos)

  selecionar <- unique(c(basicos, extras))
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))

  sql <- paste0(
    "SELECT ",
    paste(qi(selecionar), collapse = ", "),
    " FROM ", qi(camada),
    " WHERE CAST(", qi("GTYPE"), " AS INTEGER) = 12"
  )

  DBI::dbGetQuery(con, sql)
}

campos_gpkg <- function(arquivo, camada) {
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = arquivo,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  if (!camada %in% DBI::dbListTables(con)) {
    stop("Tabela/camada não encontrada: ", camada, call. = FALSE)
  }

  DBI::dbListFields(con, camada)
}


# ------------------------------------------------------------------------------
# Cadastro de produtos
# ------------------------------------------------------------------------------

cad_prod <- ler_csv_auto(file.path(RAIZ, "01_cadastros", "produtos_portuarios.csv"))
if (is.null(cad_prod)) stop("produtos_portuarios.csv não encontrado.")
if (!all(c("produto_id", "produto", "perfil") %in% names(cad_prod))) {
  stop("produtos_portuarios.csv sem produto_id/produto/perfil.")
}

cad_prod$produto_id <- texto(cad_prod$produto_id)
cad_prod$produto <- texto(cad_prod$produto)
cad_prod$perfil <- toupper(texto(cad_prod$perfil))

prod501 <- cad_prod[cad_prod$produto_id == "501", , drop = FALSE]
if (!nrow(prod501)) stop("Produto 501 não está em produtos_portuarios.csv.")

cat("Produto 501 cadastrado como:", prod501$produto[1],
    "| perfil:", prod501$perfil[1], "\n\n")

# ------------------------------------------------------------------------------
# Diagnóstico por cenário
# ------------------------------------------------------------------------------

resumo <- list()
map_colunas <- list()
brutos_porto <- list()
itaqui_bruto <- list()
gsm501_bruto <- list()
cache501 <- list()
proc_portos <- list()
proc_produtos <- list()
assoc_itaqui <- list()
manifestos_campos <- list()

for (id in CENARIOS) {

  cat("\n------------------------------------------------------------\n")
  cat("CENÁRIO:", id, "\n")
  cat("------------------------------------------------------------\n")

  cen <- file.path(RAIZ, "02_cenarios", id)
  raiz_cache <- file.path(cen, "02_processados", "rede", "carregamentos")
  arq_man <- file.path(raiz_cache, "manifesto.rds")

  if (!file.exists(arq_man)) {
    warning(id, ": manifesto.rds não encontrado.")
    next
  }

  man <- readRDS(arq_man)
  origem <- man$origem$arquivo
  camada <- man$origem$camada
  geracao <- man$geracao

  cat("Fonte primária:", origem, "\n")
  cat("Camada:", camada, "\n")
  cat("Cache ativo:", geracao, "\n")

  if (!file.exists(origem)) {
    warning(id, ": fonte primária indicada no manifesto não existe.")
    next
  }

  # Estrutura da tabela primária sem carregar geometria.
  nomes_brutos <- campos_gpkg(origem, camada)

  candidatos501 <- coluna_por_normalizacao(nomes_brutos, prod501$produto[1])
  candidatos_gsm <- coluna_por_normalizacao(nomes_brutos, "T_GSM")

  mapa <- data.frame(
    cenario_id = id,
    produto_id = "501",
    produto_cadastro = prod501$produto[1],
    nome_normalizado_produto = normalizar(prod501$produto[1]),
    coluna_bruta_encontrada = if (length(candidatos501))
      paste(candidatos501, collapse = " | ") else "",
    coluna_T_GSM = if (length(candidatos_gsm))
      paste(candidatos_gsm, collapse = " | ") else "",
    stringsAsFactors = FALSE
  )
  map_colunas[[id]] <- mapa

  cat("Coluna bruta do produto 501:",
      if (length(candidatos501)) paste(candidatos501, collapse = " | ")
      else "NÃO ENCONTRADA", "\n")
  cat("Coluna T_GSM:",
      if (length(candidatos_gsm)) paste(candidatos_gsm, collapse = " | ")
      else "NÃO ENCONTRADA", "\n")

  # Campos efetivamente registrados pelo preparador do cache.
  if (!is.null(man$campos) && is.data.frame(man$campos)) {
    mc <- man$campos
    mc$cenario_id <- id
    manifestos_campos[[id]] <- mc
  }

  # Links portuários primários.
  colunas_extras <- unique(c(
    if (length(candidatos501)) candidatos501 else character(),
    if (length(candidatos_gsm)) candidatos_gsm else character()
  ))
  a <- ler_camada_portos(origem, camada, colunas_extras)

  obrig <- c("NO", "FROMNODENO", "TONODENO", "GTYPE")
  if (!all(obrig %in% names(a))) {
    stop(id, ": GPKG sem NO/FROMNODENO/TONODENO/GTYPE.")
  }

  nome_link <- if ("LINK_TYPE" %in% names(a)) texto(a$LINK_TYPE) else rep("", nrow(a))
  nome_link2 <- if ("LINK_NAME" %in% names(a)) texto(a$LINK_NAME) else rep("", nrow(a))
  nome_busca <- paste(nome_link, nome_link2)

  col501 <- if (length(candidatos501) == 1L) candidatos501[1] else NA_character_
  colgsm <- if (length(candidatos_gsm) == 1L) candidatos_gsm[1] else NA_character_

  dporto <- data.frame(
    cenario_id = id,
    no = texto(a$NO),
    fromno = texto(a$FROMNODENO),
    tono = texto(a$TONODENO),
    gtype = texto(a$GTYPE),
    link_type = nome_link,
    link_name = nome_link2,
    t_gsm = if (!is.na(colgsm)) numero(a[[colgsm]]) else NA_real_,
    produto_501 = if (!is.na(col501)) numero(a[[col501]]) else NA_real_,
    stringsAsFactors = FALSE
  )
  brutos_porto[[id]] <- dporto

  ii <- grepl("itaqui|sao luis|são luís|ão luís", nome_busca, ignore.case = TRUE)
  itaqui_bruto[[id]] <- dporto[ii, , drop = FALSE]

  # GSM/501 com maior volume no bruto.
  g501 <- dporto
  g501 <- g501[is.finite(g501$t_gsm) | is.finite(g501$produto_501), , drop = FALSE]
  g501 <- g501[order(-ifelse(is.finite(g501$t_gsm), g501$t_gsm, -Inf),
                     -ifelse(is.finite(g501$produto_501), g501$produto_501, -Inf)), ]
  gsm501_bruto[[id]] <- head(g501, 200)

  # Cache P_501 ativo.
  pasta_ger <- file.path(raiz_cache, geracao)
  arq_links <- file.path(pasta_ger, "links.rds")
  arq_501 <- file.path(pasta_ger, "volumes", "P_501.rds")
  arq_gsm <- file.path(pasta_ger, "volumes", "G_GSM.rds")

  if (file.exists(arq_links) && file.exists(arq_501)) {
    links <- readRDS(arq_links)
    v501 <- readRDS(arq_501)
    vgsm <- if (file.exists(arq_gsm)) readRDS(arq_gsm) else rep(NA_real_, nrow(links))

    if (nrow(links) != length(v501)) {
      stop(id, ": tamanho de links.rds e P_501.rds é diferente.")
    }

    dc <- data.frame(
      cenario_id = id,
      no = texto(links$no),
      fromno = texto(links$from),
      tono = texto(links$to),
      gtype = texto(links$gtype),
      nome = texto(links$nome),
      tipo = texto(links$tipo),
      g_gsm = as.numeric(vgsm),
      p_501 = as.numeric(v501),
      stringsAsFactors = FALSE
    )

    dc <- dc[dc$gtype == "12", , drop = FALSE]
    dc <- dc[order(-ifelse(is.finite(dc$g_gsm), dc$g_gsm, -Inf),
                       -ifelse(is.finite(dc$p_501), dc$p_501, -Inf)), ]
    cache501[[id]] <- dc
  }

  # Arquivos finais atuais.
  pp <- ler_csv_auto(file.path(cen, "02_processados", "portos.csv"))
  if (!is.null(pp)) {
    pp$cenario_id <- id
    proc_portos[[id]] <- pp[
      grepl("itaqui|sao luis|são luís|ão luís",
            paste(pp$porto_nome), ignore.case = TRUE), , drop = FALSE
    ]
  }

  pprod <- ler_csv_auto(file.path(cen, "02_processados", "portos_produtos.csv"))
  if (!is.null(pprod)) {
    pprod$cenario_id <- id
    keep <- texto(pprod$produto_id) == "501" |
      grepl("itaqui|sao luis|são luís|ão luís",
            paste(pprod$porto_nome), ignore.case = TRUE)
    proc_produtos[[id]] <- pprod[keep, , drop = FALSE]
  }

  resumo[[id]] <- data.frame(
    cenario_id = id,
    fonte_primaria = origem,
    camada = camada,
    geracao_cache = geracao,
    coluna_produto_501 = if (length(candidatos501))
      paste(candidatos501, collapse = " | ") else "",
    n_links_gtype12_bruto = nrow(dporto),
    n_itaqui_sao_luis_bruto = sum(ii),
    n_cache_gtype12 = if (id %in% names(cache501)) nrow(cache501[[id]]) else NA_integer_,
    n_portos_final_itaqui = if (id %in% names(proc_portos)) nrow(proc_portos[[id]]) else NA_integer_,
    n_produtos_final_501 = if (id %in% names(proc_produtos))
      sum(texto(proc_produtos[[id]]$produto_id) == "501") else NA_integer_,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Associação de complexos atual
# ------------------------------------------------------------------------------

assoc <- ler_csv_auto(file.path(RAIZ, "01_cadastros", "associacao_pontos_complexos.csv"))
if (!is.null(assoc)) {
  k <- grepl("itaqui|sao luis|são luís",
             paste(assoc$complexo_nome, assoc$municipio_modelo),
             ignore.case = TRUE)
  assoc_itaqui[["associacao"]] <- assoc[k, , drop = FALSE]
}

# ------------------------------------------------------------------------------
# Exportar
# ------------------------------------------------------------------------------

bind <- function(x) if (length(x)) dplyr::bind_rows(x) else data.frame()

escrever(bind(resumo), "01_resumo_fluxo_dados.csv")
escrever(bind(map_colunas), "02_mapeamento_produto_501_coluna_bruta.csv")
escrever(bind(manifestos_campos), "03_manifesto_campos_cache.csv")
escrever(bind(brutos_porto), "04_links_GTYPE12_bruto.csv")
escrever(bind(itaqui_bruto), "05_itaqui_sao_luis_BRUTO.csv")
escrever(bind(gsm501_bruto), "06_GSM_501_maiores_BRUTO.csv")
escrever(bind(cache501), "07_GSM_501_CACHE_ATIVO.csv")
escrever(bind(proc_portos), "08_itaqui_sao_luis_portos_FINAL.csv")
escrever(bind(proc_produtos), "09_produto_501_portos_produtos_FINAL.csv")
escrever(bind(assoc_itaqui), "10_associacao_itaqui_sao_luis.csv")

# Comparação chave a chave bruto x cache para 501, quando possível.
b <- bind(brutos_porto)
c <- bind(cache501)
if (nrow(b) && nrow(c)) {
  comp <- merge(
    b[, c("cenario_id","no","fromno","tono","link_type","link_name","t_gsm","produto_501")],
    c[, c("cenario_id","no","fromno","tono","g_gsm","p_501")],
    by = c("cenario_id","no","fromno","tono"),
    all = TRUE
  )
  comp$dif_gsm_bruto_cache <- comp$g_gsm - comp$t_gsm
  comp$dif_501_bruto_cache <- comp$p_501 - comp$produto_501
  escrever(comp, "11_comparacao_BRUTO_x_CACHE_GSM_501.csv")
}

txt <- c(
  "DIAGNÓSTICO ESTRUTURA PORTOS - PNL2050 11A",
  "",
  paste("Gerado em:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  paste("Raiz:", RAIZ),
  "",
  "Este diagnóstico NÃO altera nenhum arquivo do painel.",
  "",
  "Ordem conceitual verificada:",
  "1. GPKG/rede primária indicada pelo manifesto de carregamentos",
  "2. Produto do cadastro é associado à coluna bruta pelo NOME normalizado",
  "3. Preparador grava links.rds + P_501.rds/G_GSM.rds",
  "4. Portos finais usam portos.csv / portos_produtos.csv",
  "5. Complexo é aplicado por associacao_pontos_complexos.csv",
  "",
  "Arquivos mais importantes para enviar:",
  "01_resumo_fluxo_dados.csv",
  "02_mapeamento_produto_501_coluna_bruta.csv",
  "05_itaqui_sao_luis_BRUTO.csv",
  "07_GSM_501_CACHE_ATIVO.csv",
  "08_itaqui_sao_luis_portos_FINAL.csv",
  "09_produto_501_portos_produtos_FINAL.csv",
  "10_associacao_itaqui_sao_luis.csv",
  "11_comparacao_BRUTO_x_CACHE_GSM_501.csv"
)
writeLines(txt, file.path(PASTA_SAIDA, "00_LEIA_ME_RESULTADO.txt"), useBytes = TRUE)

cat("\n============================================================\n")
cat("DIAGNÓSTICO CONCLUÍDO\n")
cat("NENHUM ARQUIVO DO PAINEL FOI ALTERADO\n")
cat("Saída:", PASTA_SAIDA, "\n")
cat("============================================================\n\n")

print(bind(resumo))

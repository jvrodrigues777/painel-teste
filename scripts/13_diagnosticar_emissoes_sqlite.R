# Conferência dos SQLite da Base e da Meta: não calcula emissões nem altera o painel.
# Execute este arquivo com source(..., encoding = "UTF-8").
local({
  pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
  pastas_sqlite <- c(
    base_13a = file.path(pasta_painel, "02_cenarios/base_13a/01_brutos/03_carregamentos"),
    meta_v01 = file.path(pasta_painel, "02_cenarios/meta_v01/01_brutos/03_carregamentos")
  )
  pasta_saida <- file.path(pasta_painel, "03_comparacoes/diagnostico_emissoes")

  faltantes <- c("DBI", "RSQLite")
  faltantes <- faltantes[!vapply(faltantes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes)) stop(
    "Instale os pacotes e execute novamente: install.packages(c(\"DBI\", \"RSQLite\"))",
    call. = FALSE)
  if (!dir.exists(pasta_painel)) stop("Pasta do painel não encontrada: ", pasta_painel, call. = FALSE)

  grupos <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")
  normalizar <- function(x) {
    x <- sub("^(Cmp|Grp|Sum|Avg)\\((.*)\\)$", "\\2", x, ignore.case = TRUE)
    toupper(gsub("[^a-zA-Z0-9]", "", x))
  }
  texto_valor <- function(x) {
    if (is.na(x)) return("<NULL: ausente>")
    gsub("[\r\n\t]+", " ", x)
  }
  descrever_banco <- function(arquivo) {
    con <- DBI::dbConnect(RSQLite::SQLite(), dbname = arquivo,
      flags = RSQLite::SQLITE_RO, bigint = "character", loadable.extensions = FALSE,
      synchronous = NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    citar <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
    tabelas <- DBI::dbListTables(con)
    tabelas <- tabelas[!grepl("^(sqlite_|rtree_|idx_)", tabelas, ignore.case = TRUE)]
    linhas <- c(paste("ARQUIVO:", normalizePath(arquivo, winslash = "/")),
      paste("Tamanho (bytes):", format(file.info(arquivo)$size, scientific = FALSE)),
      paste("Tabelas:", paste(tabelas, collapse = ", ")))
    if (!length(tabelas)) return(c(linhas, "Nenhuma tabela de dados encontrada."))
    for (tb in tabelas) {
      detalhe <- tryCatch({
        info <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", citar(tb), ")"))
        nomes <- info$name
        norm <- normalizar(nomes)
        n <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) AS n FROM ", citar(tb)))$n[1]
        out <- c("", paste("TABELA:", tb), paste("Registros:", n), "COLUNAS (nome | tipo | chave primária):",
          paste0("  ", nomes, " | ", info$type, " | ", info$pk))
        encontrados <- function(alvos) {
          z <- nomes[norm %in% alvos]
          if (length(z)) paste(z, collapse = ", ") else "Não identificado pelo nome; conferir lista completa."
        }
        out <- c(out,
          paste("Identificação:", encontrados(c("NO", "FROMNODENO", "TONODENO", "FROMNO", "TONO", "FROM", "TO"))),
          paste("Modo:", encontrados("GTYPE")),
          paste("Carregamentos:", encontrados(paste0("T", grupos))),
          paste("Fatores de carga:", encontrados(paste0("FATOREMISSAOTCO2EPORTKU", grupos))),
          paste("Comprimento/TKU candidatos:", encontrados(c("LENGTH", "LENGTHKM", "COMPRIMENTO", "COMPRIMENTOKM",
            "TKUTOTAL", paste0("TKU", grupos)))))
        modo <- nomes[norm == "GTYPE"]
        if (length(modo) == 1) {
          q <- citar(modo)
          g <- DBI::dbGetQuery(con, paste0("SELECT CAST(", q,
            " AS TEXT) AS gtype, COUNT(*) AS registros FROM ", citar(tb),
            " GROUP BY ", q, " ORDER BY ", q))
          out <- c(out, "CONTAGEM POR GTYPE:",
            paste0("  ", ifelse(is.na(g$gtype), "<NULL>", g$gtype), " | ", g$registros))
        }
        # Três registros são suficientes para conferir nomes, formatos e valores.
        # O SQL omite BLOBs e limita textos: a geometria não é carregada no R.
        if (length(nomes)) {
          expressoes <- vapply(nomes, function(col) {
            q <- citar(col)
            paste0("CASE WHEN typeof(", q, ") = 'blob' THEN '<BLOB omitido>' ",
              "ELSE substr(CAST(", q, " AS TEXT), 1, 200) END AS ", q)
          }, character(1))
          a <- DBI::dbGetQuery(con, paste0("SELECT ", paste(expressoes, collapse = ", "),
            " FROM ", citar(tb), " LIMIT 3"))
          out <- c(out, "AMOSTRA (até 3 registros; textos limitados a 200 caracteres):")
          if (!nrow(a)) out <- c(out, "  Tabela vazia.")
          for (i in seq_len(nrow(a))) {
            out <- c(out, paste0("  Registro ", i, ":"),
              paste0("    ", names(a), " = ", vapply(a, function(v) texto_valor(v[i]), character(1))))
          }
        }
        out
      }, error = function(e) c("", paste("TABELA:", tb), paste("ERRO ao consultar:", conditionMessage(e))))
      linhas <- c(linhas, detalhe)
    }
    linhas
  }

  resumo <- c("CONFERÊNCIA DOS SQLITE PARA EMISSÕES — PNL2050", paste("Gerado em:", Sys.time()),
    "Os bancos foram abertos somente para leitura. Nenhuma emissão foi calculada.",
    "Nomes de colunas são candidatos; confirmar as unidades e o significado dos campos.",
    "Campos de fatores por km para Auto/Bus não são fatores por TKU de carga.", "")
  arquivos_lidos <- 0L
  for (id in names(pastas_sqlite)) {
    pasta <- pastas_sqlite[[id]]
    resumo <- c(resumo, paste("CENÁRIO:", id), paste("PASTA:", pasta))
    if (!dir.exists(pasta)) {
      resumo <- c(resumo, "Pasta não encontrada.", "")
      next
    }
    arquivos <- list.files(pasta, pattern = "\\.(sqlite3|sqlite|db)$", full.names = TRUE, ignore.case = TRUE)
    arquivos <- arquivos[!file.info(arquivos)$isdir]
    if (!length(arquivos)) {
      resumo <- c(resumo, "Nenhum SQLite encontrado diretamente nesta pasta.", "")
      next
    }
    for (arq in arquivos) {
      message("Conferindo ", id, ": ", basename(arq))
      resultado <- tryCatch({
        z <- descrever_banco(arq)
        arquivos_lidos <- arquivos_lidos + 1L
        z
      }, error = function(e) c(paste("ARQUIVO:", arq), paste("ERRO:", conditionMessage(e))))
      resumo <- c(resumo, resultado, "")
    }
  }
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  destino <- file.path(pasta_saida, "00_resumo_para_enviar.txt")
  out <- file(destino, open = "wt", encoding = "UTF-8")
  tryCatch(writeLines(resumo, out), finally = close(out))
  message("Bancos lidos: ", arquivos_lidos, ". Resumo salvo em:\n", destino)
  if (!arquivos_lidos) message("Confira as pastas e os arquivos indicados no resumo.")
})

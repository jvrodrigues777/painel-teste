# ============================================================
# EMPREENDIMENTOS — TODOS OS CENÁRIOS DO CADASTRO
# Execute completo no RStudio, com o Shiny parado.
# Salve este arquivo em scripts/, nunca na pasta R/ do app.
# ============================================================
RAIZ_PAINEL <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"

# Vazio = usa 01_cadastros/cenarios.csv da raiz acima.
ARQUIVO_CADASTRO <- ""

# Opcional: informe caminhos quando o SQLite estiver fora da pasta do cenário.
# Exemplo: c(meta_v01 = "S:/outra_pasta/links_export.sqlite3")
SQLITES_MANUAIS <- character()

rodar_empreendimentos_cadastro <- function(raiz, arquivo_cadastro = "", sqlites_manuais = character(), cenarios = character()) {
  if (!dir.exists(raiz)) stop("Raiz do painel não encontrada: ", raiz, call. = FALSE)
  if (!nzchar(arquivo_cadastro)) arquivo_cadastro <- file.path(raiz, "01_cadastros", "cenarios.csv")
  if (!file.exists(arquivo_cadastro)) stop("Cadastro não encontrado: ", arquivo_cadastro, call. = FALSE)

  # Lê diretamente o CSV: inclui ativos e inativos, sem lista fixa de IDs.
  cabecalho <- readLines(arquivo_cadastro, n = 1L, warn = FALSE, encoding = "UTF-8")
  separador <- if (grepl(";", cabecalho, fixed = TRUE)) ";" else ","
  cad <- read.table(arquivo_cadastro, header = TRUE, sep = separador, quote = "\"",
    comment.char = "", colClasses = "character", stringsAsFactors = FALSE,
    check.names = FALSE, fileEncoding = "UTF-8-BOM", na.strings = "")
  names(cad) <- sub("^\ufeff", "", trimws(names(cad)))
  if (!"cenario_id" %in% names(cad)) stop("O cadastro precisa da coluna cenario_id.", call. = FALSE)
  cad$cenario_id <- trimws(cad$cenario_id)
  cad <- cad[!is.na(cad$cenario_id) & nzchar(cad$cenario_id), , drop = FALSE]
  if (!nrow(cad)) stop("O cadastro não contém IDs preenchidos.", call. = FALSE)
  if (any(grepl("[/\\\\]", cad$cenario_id)) || any(cad$cenario_id %in% c(".", "..")))
    stop("Há IDs que não representam uma pasta simples de cenário. Confira cenario_id.")
  repetidos <- sum(duplicated(cad$cenario_id))
  if (repetidos > 0L) message(repetidos, " registro(s) repetidos: cada ID será processado uma vez.")
  cad <- cad[!duplicated(cad$cenario_id), , drop = FALSE]
  if (!"nome" %in% names(cad)) cad$nome <- cad$cenario_id
  ausentes <- is.na(cad$nome) | !nzchar(trimws(cad$nome))
  cad$nome[ausentes] <- cad$cenario_id[ausentes]

  # O lote principal pode chamar esta função apenas para o cenário atual.
  if (length(cenarios)) {
    cenarios <- unique(trimws(as.character(cenarios)))
    faltantes <- setdiff(cenarios, cad$cenario_id)
    if (length(faltantes)) stop("Cenários não encontrados no cadastro: ", paste(faltantes, collapse = ", "))
    cad <- cad[match(cenarios, cad$cenario_id), , drop = FALSE]
  }

  deps <- c("DBI", "RSQLite", "sf")
  faltam <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltam)) stop("Pacotes ausentes: ", paste(faltam, collapse = ", "), call. = FALSE)
  env <- new.env(parent = globalenv())
  fontes <- c("dados.R", "produtos_portos.R", "ferrovias_rede.R", "carregamentos_dados.R",
              "emissoes_dados.R", "empreendimentos_dados.R")
  for (arq in fontes) {
    caminho <- file.path(raiz, "R", arq)
    if (!file.exists(caminho)) stop("Módulo não encontrado: ", caminho, call. = FALSE)
    source(caminho, local = env, encoding = "UTF-8")
  }
  if (!is.function(env$emp_preparar_sqlite)) stop(
    "A função emp_preparar_sqlite não existe no R/empreendimentos_dados.R instalado. ",
    "É necessário o módulo de Empreendimentos que usa volumes do SQLite.", call. = FALSE)

  localizar_sqlite <- function(id) {
    if (id %in% names(sqlites_manuais)) {
      x <- unname(sqlites_manuais[id])
      if (length(x) != 1L || is.na(x) || !file.exists(x))
        return(list(status = "SEM_SQLITE", arquivo = "", mensagem = paste("SQLite manual não encontrado:", x)))
      return(list(status = "OK", arquivo = x, mensagem = ""))
    }
    brutos <- file.path(raiz, "02_cenarios", id, "01_brutos")
    padrao <- file.path(brutos, "03_carregamentos", "links_export.sqlite3")
    if (file.exists(padrao)) return(list(status = "OK", arquivo = padrao, mensagem = ""))
    candidatos <- if (dir.exists(brutos)) list.files(brutos,
      pattern = "^links_export\\.(sqlite3|sqlite|db)$", full.names = TRUE,
      recursive = TRUE, ignore.case = TRUE) else character()
    if (!length(candidatos)) return(list(status = "SEM_SQLITE", arquivo = "",
      mensagem = paste("Exportação links_export.sqlite3 ausente. Caminho esperado:", padrao)))
    if (length(candidatos) > 1L) return(list(status = "SQLITE_AMBIGUO", arquivo = "",
      mensagem = paste("Há vários bancos. Configure SQLITES_MANUAIS para este cenário:", paste(candidatos, collapse = " | "))))
    list(status = "OK", arquivo = candidatos[1], mensagem = "")
  }

  auditoria_raiz <- file.path(raiz, "04_auditoria")
  dir.create(auditoria_raiz, recursive = TRUE, showWarnings = FALSE)
  saida <- tempfile(paste0("empreendimentos_todos_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"), tmpdir = auditoria_raiz)
  dir.create(saida, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(saida)) stop("Não foi possível criar a auditoria: ", saida)
  relatorio_arq <- file.path(saida, "resultado_empreendimentos.csv")
  # Testa a gravação antes de iniciar o processamento demorado.
  teste <- file.path(saida, "teste_escrita.tmp")
  writeLines("OK", teste); unlink(teste)

  cat("\nCadastro: ", arquivo_cadastro, "\n", sep = "")
  cat("Cenários encontrados: ", nrow(cad), " (incluindo os inativos)\n", sep = "")
  cat(paste(cad$cenario_id, collapse = ", "), "\n")
  resultados <- vector("list", nrow(cad))
  valor <- function(x, campo) {
    if (is.null(x) || !campo %in% names(x) || !length(x[[campo]])) return(NA_real_)
    suppressWarnings(as.numeric(x[[campo]][1]))
  }
  for (i in seq_len(nrow(cad))) {
    id <- cad$cenario_id[i]; inicio <- Sys.time()
    cat(sprintf("\n[%d/%d] EMPREENDIMENTOS — %s\n", i, nrow(cad), id))
    linha <- data.frame(cenario_id = id, nome = cad$nome[i], status = "ERRO",
      sqlite = "", links_sem_sqlite = NA_real_, cobertura_tu_pct = NA_real_,
      cobertura_emissoes_pct = NA_real_, cobertura_custo_pct = NA_real_,
      auditoria = "", mensagem = "", segundos = NA_real_, stringsAsFactors = FALSE)
    linha <- tryCatch({
      pasta_cenario <- file.path(raiz, "02_cenarios", id)
      banco <- localizar_sqlite(id)
      manifesto <- file.path(pasta_cenario, "02_processados", "rede", "carregamentos", "manifesto.rds")
      if (!dir.exists(pasta_cenario)) {
        linha$status <- "PASTA_AUSENTE"; linha$mensagem <- paste("Pasta não encontrada:", pasta_cenario)
      } else if (banco$status != "OK") {
        linha$status <- banco$status; linha$mensagem <- banco$mensagem
      } else if (!file.exists(manifesto)) {
        linha$status <- "SEM_CARREGAMENTOS"; linha$mensagem <- paste("Prepare Carregamentos desta versão. Manifesto ausente:", manifesto)
      } else {
        linha$sqlite <- banco$arquivo
        cat("SQLite: ", banco$arquivo, "\n", sep = "")
        # Usa o mesmo preparador SQLite que o script individual atual.
        r <- env$emp_preparar_sqlite(pasta = raiz, id = id, sqlite = banco$arquivo)
        linha$status <- "CONCLUIDO"
        if (!is.null(r$auditoria) && length(r$auditoria)) linha$auditoria <- as.character(r$auditoria[1])
        resumo <- r$resumo
        linha$cobertura_tu_pct <- valor(resumo, "volumes_cobertura_pct")
        linha$cobertura_emissoes_pct <- valor(resumo, "emissao_cobertura_links_pct")
        linha$cobertura_custo_pct <- valor(resumo, "custo_cobertura_pct")
        conferencia <- file.path(linha$auditoria, "conferencia_fontes.csv")
        if (nzchar(linha$auditoria) && file.exists(conferencia)) {
          a <- tryCatch(read.csv2(conferencia, stringsAsFactors = FALSE), error = function(e) NULL)
          linha$links_sem_sqlite <- valor(a, "links_sem_sqlite")
        }
        if (any(c(linha$cobertura_tu_pct, linha$cobertura_emissoes_pct, linha$cobertura_custo_pct) < 100, na.rm = TRUE) ||
            isTRUE(linha$links_sem_sqlite > 0)) linha$status <- "CONCLUIDO_COM_RESSALVAS"
      }
      linha
    }, error = function(e) { linha$status <- "ERRO"; linha$mensagem <- conditionMessage(e); linha })
    linha$segundos <- round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 2)
    resultados[[i]] <- linha
    write.csv2(do.call(rbind, resultados[seq_len(i)]), relatorio_arq,
      row.names = FALSE, na = "", fileEncoding = "UTF-8")
    cat("Resultado: ", linha$status, "\n", sep = "")
    if (nzchar(linha$mensagem)) cat("Motivo: ", linha$mensagem, "\n", sep = "")
    if (is.environment(env$memoria_carregamentos)) {
      objetos <- ls(env$memoria_carregamentos, all.names = TRUE)
      if (length(objetos)) rm(list = objetos, envir = env$memoria_carregamentos)
    }
    invisible(gc(FALSE))
  }
  resultado <- do.call(rbind, resultados)
  cat("\nRESULTADO DO LOTE\n")
  print(resultado[c("cenario_id", "status", "links_sem_sqlite", "segundos", "mensagem")], row.names = FALSE)
  cat("\nRelatório salvo em:\n", relatorio_arq, "\n", sep = "")
  cat("Reabra o Shiny após conferir o relatório.\n")
  invisible(list(resultados = resultado, arquivo_relatorio = relatorio_arq))
}

# Ao abrir este arquivo sozinho, executa todos os cenários do cadastro.
# O lote principal carrega só a função em um ambiente separado.
if (!exists("EXECUTAR_LOTE_EMPREENDIMENTOS", inherits = FALSE) ||
    isTRUE(EXECUTAR_LOTE_EMPREENDIMENTOS)) {
  resultado_lote <- rodar_empreendimentos_cadastro(
    raiz = RAIZ_PAINEL,
    arquivo_cadastro = ARQUIVO_CADASTRO,
    sqlites_manuais = SQLITES_MANUAIS
  )
}

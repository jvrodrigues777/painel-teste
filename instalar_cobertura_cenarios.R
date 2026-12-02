# Execute com o Shiny parado. Altera somente a tabela inicial de cobertura.
# Para instalar em outra copia, ajuste a linha abaixo ou a opcao pnl2050.pasta.
RAIZ_PAINEL <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11a_painel_PNL2050")

patch_cobertura_cenarios <- function(linhas) {
  inicio <- grep("^[[:space:]]*output\\$cadastro_tabela[[:space:]]*<-[[:space:]]*", linhas)
  if (length(inicio) != 1L) stop("Nao foi encontrada uma unica definicao de output$cadastro_tabela no app.R.", call. = FALSE)
  fim <- NA_integer_
  for (i in seq.int(inicio, min(length(linhas), inicio + 300L))) {
    expr <- tryCatch(parse(text = paste(linhas[inicio:i], collapse = "\n")), error = function(e) NULL)
    if (!is.null(expr) && length(expr) == 1L) { fim <- i; break }
  }
  if (is.na(fim)) stop("Nao foi possivel delimitar a tabela atual. Nenhum arquivo foi alterado.", call. = FALSE)
  novo <- c(
    '  output$cadastro_tabela <- DT::renderDT({',
    '    # cobertura-cenarios-v1: matriz e fatores da aba Cenarios do Excel.',
    '    revisao()',
    '    source(file.path(APP_DIR, "R", "cobertura_cenarios.R"), local = TRUE, encoding = "UTF-8")',
    '    z <- compor_cobertura_cenarios(disponibilidade(), cadastro(), APP_DIR)',
    '    tabela_cobertura_cenarios(z)',
    '  }, server = FALSE)')
  antes <- if (inicio > 1L) linhas[seq_len(inicio - 1L)] else character()
  depois <- if (fim < length(linhas)) linhas[seq.int(fim + 1L, length(linhas))] else character()
  resultado <- c(antes, novo, depois)
  parse(text = resultado)
  resultado
}

instalar_cobertura_cenarios <- function(raiz, pasta_pacote) {
  app <- file.path(raiz, "app.R")
  if (!file.exists(app)) stop("app.R nao encontrado em: ", raiz, call. = FALSE)
  relativos <- c("R/cobertura_cenarios.R", "01_cadastros/caracteristicas_cenarios.csv",
    "01_cadastros/FatoresEmpreendimentos.xlsx")
  fontes <- file.path(pasta_pacote, relativos)
  if (!all(file.exists(fontes))) stop("Extraia o ZIP completo antes de executar o instalador.", call. = FALSE)
  linhas <- readLines(app, warn = FALSE, encoding = "UTF-8")
  if (length(linhas)) linhas[1] <- sub("^\ufeff", "", linhas[1])
  novo <- patch_cobertura_cenarios(linhas)
  # O parse ocorre antes de qualquer alteracao. As demais linhas do app sao preservadas.
  pasta_backup <- file.path(raiz, "03_comparacoes", "backup_cobertura_cenarios",
    paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", basename(tempfile())))
  destinos <- c(app, file.path(raiz, relativos))
  mudancas <- c(!identical(linhas, novo), vapply(seq_along(fontes), function(i) {
    !file.exists(destinos[i + 1L]) || !identical(unname(tools::md5sum(fontes[i])), unname(tools::md5sum(destinos[i + 1L])))
  }, logical(1)))
  if (!any(mudancas)) { message("Cobertura dos cenarios ja esta atualizada."); return(invisible(raiz)) }
  dir.create(pasta_backup, recursive = TRUE, showWarnings = FALSE)
  existentes <- file.exists(destinos)
  backups <- file.path(pasta_backup, c("app.R", relativos))
  for (i in which(mudancas & existentes)) {
    dir.create(dirname(backups[i]), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(destinos[i], backups[i], overwrite = FALSE)) stop("Falha ao guardar a versao anterior: ", destinos[i])
  }
  alterados <- integer()
  tryCatch({
    for (i in which(mudancas)) {
      dir.create(dirname(destinos[i]), recursive = TRUE, showWarnings = FALSE)
      alterados <- c(alterados, i)
      if (i == 1L) writeLines(novo, destinos[i], useBytes = TRUE) else
        if (!file.copy(fontes[i - 1L], destinos[i], overwrite = TRUE)) stop("Falha ao instalar: ", destinos[i])
    }
    parse(app)
  }, error = function(e) {
    for (i in alterados) {
      if (existentes[i]) file.copy(backups[i], destinos[i], overwrite = TRUE) else if (file.exists(destinos[i])) unlink(destinos[i])
    }
    stop("Instalacao interrompida; restauracao dos arquivos anteriores solicitada. ", conditionMessage(e), call. = FALSE)
  })
  message("Cobertura dos cenarios atualizada em: ", raiz,
    "\nReinicie o Shiny. Backup em: ", pasta_backup)
  invisible(raiz)
}

if (!isTRUE(getOption("pnl2050.cobertura.somente_funcoes", FALSE))) {
  origens <- vapply(sys.frames(), function(e) {
    z <- if (exists("ofile", envir = e, inherits = FALSE)) get("ofile", envir = e) else NULL
    if (is.character(z) && length(z) == 1L) z else ""
  }, character(1))
  origens <- origens[nzchar(origens) & basename(origens) == "instalar_cobertura_cenarios.R"]
  if (!length(origens)) stop("Execute o instalador com source() para localizar a pasta do pacote.", call. = FALSE)
  pasta_pacote <- dirname(normalizePath(tail(origens, 1L), winslash = "/", mustWork = TRUE))
  instalar_cobertura_cenarios(RAIZ_PAINEL, pasta_pacote)
}

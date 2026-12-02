# Integra a aba sem substituir o app inteiro nem os cadastros existentes.
# Primeiro prepara e valida os dois textos; depois cria backup e grava.
matriz_substituir_aba <- function(texto_ui) {
  if (grepl("construir_aba_matrizes()", texto_ui, fixed = TRUE)) return(texto_ui)
  inicio <- regexpr('aba_futura\\(\\s*["\u0027]Matrizes OD["\u0027]', texto_ui, perl = TRUE)[1]
  if (inicio < 1L) stop("Não encontrei a aba planejada Matrizes OD em R/ui.R. Envie esse arquivo para ajustar a integração.", call. = FALSE)
  chars <- strsplit(texto_ui, "", fixed = TRUE)[[1]]
  nivel <- 0L; quote <- ""; escape <- FALSE; comentario <- FALSE; abriu <- FALSE; fim <- NA_integer_
  for (i in seq.int(inicio, length(chars))) {
    c <- chars[i]
    if (comentario) { if (c == "\n") comentario <- FALSE; next }
    if (nzchar(quote)) {
      if (escape) escape <- FALSE else if (c == "\\") escape <- TRUE else if (c == quote) quote <- ""
      next
    }
    if (c == "#") { comentario <- TRUE; next }
    if (c %in% c('"', "'", "`")) { quote <- c; next }
    if (c == "(") { nivel <- nivel + 1L; abriu <- TRUE }
    if (c == ")") { nivel <- nivel - 1L; if (abriu && nivel == 0L) { fim <- i; break } }
  }
  if (is.na(fim)) stop("Não foi possível delimitar a aba Matrizes OD.", call. = FALSE)
  paste0(substr(texto_ui, 1L, inicio - 1L), "construir_aba_matrizes()", substr(texto_ui, fim + 1L, nchar(texto_ui)))
}

matriz_integrar <- function(pasta) {
  arquivos <- c(app = file.path(pasta, "app.R"), ui = file.path(pasta, "R", "ui.R"))
  if (any(!file.exists(arquivos))) stop("Confira a pasta_painel: app.R e R/ui.R precisam existir.", call. = FALSE)
  antigo <- lapply(arquivos, function(x) paste(readLines(x, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
  novo <- antigo
  if (!grepl('"matrizes_dados.R"', novo$app, fixed = TRUE)) {
    if (!grepl('"ui.R"', novo$app, fixed = TRUE)) stop("Não encontrei a lista de módulos no app.R.", call. = FALSE)
    novo$app <- sub('"ui.R"', '"matrizes_dados.R", "matrizes_regioes.R", "matrizes_ui.R", "matrizes_server.R", "ui.R"', novo$app, fixed = TRUE)
  }
  if (!grepl('"matrizes_regioes.R"', novo$app, fixed = TRUE))
    novo$app <- sub('"matrizes_ui.R"', '"matrizes_regioes.R", "matrizes_ui.R"', novo$app, fixed = TRUE)
  if (!grepl("matrizes_estado <- registrar_matrizes(", novo$app, fixed = TRUE)) {
    ancora <- "  associacao_complexos <- reactive"
    if (!grepl(ancora, novo$app, fixed = TRUE)) stop("Não encontrei o ponto de integração no servidor do app.R.", call. = FALSE)
    novo$app <- sub(ancora, paste0("  matrizes_estado <- registrar_matrizes(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)\n", ancora), novo$app, fixed = TRUE)
  }
  novo$ui <- matriz_substituir_aba(novo$ui)
  for (texto in novo) parse(text = texto)
  if (identical(antigo, novo)) return(invisible("Integração já instalada"))
  backup <- file.path(pasta, "04_exportacoes", paste0("backup_antes_matrizes_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  if (dir.exists(backup)) backup <- tempfile(pattern = "backup_antes_matrizes_", tmpdir = file.path(pasta, "04_exportacoes"))
  dir.create(backup, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(arquivos, file.path(backup, c("app.R", "ui.R")), overwrite = FALSE)))
    stop("Não foi possível criar o backup da integração.", call. = FALSE)
  tryCatch({
    for (id in names(arquivos)) writeLines(novo[[id]], arquivos[[id]], useBytes = TRUE)
  }, error = function(e) {
    file.copy(file.path(backup, c("app.R", "ui.R")), arquivos, overwrite = TRUE)
    stop("A integração foi revertida: ", conditionMessage(e), call. = FALSE)
  })
  message("Aba Matrizes OD integrada. Backup de app.R e R/ui.R: ", backup)
  invisible(backup)
}

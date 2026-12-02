substituir_aba_carregamentos <- function(ui) {
  if (grepl("construir_aba_carregamentos()", ui, fixed = TRUE)) return(ui)
  inicio <- regexpr('aba_futura\\(\\s*["\u0027]Rede e carregamento["\u0027]', ui, perl = TRUE)[1]
  if (inicio < 1L) stop("Não encontrei a aba planejada Rede e carregamento em R/ui.R.", call. = FALSE)
  chars <- strsplit(ui, "", fixed = TRUE)[[1]]
  nivel <- 0L; aspas <- ""; escape <- FALSE; comentario <- FALSE; fim <- NA_integer_
  for (i in seq.int(inicio, length(chars))) {
    c <- chars[i]
    if (comentario) { if (c == "\n") comentario <- FALSE; next }
    if (nzchar(aspas)) {
      if (escape) escape <- FALSE else if (c == "\\") escape <- TRUE else if (c == aspas) aspas <- ""
      next
    }
    if (c == "#") { comentario <- TRUE; next }
    if (c %in% c('"', "'", intToUtf8(96))) { aspas <- c; next }
    if (c == "(") nivel <- nivel + 1L
    if (c == ")") { nivel <- nivel - 1L; if (nivel == 0L) { fim <- i; break } }
  }
  if (is.na(fim)) stop("Não foi possível delimitar a aba de carregamentos.", call. = FALSE)
  paste0(substr(ui, 1L, inicio - 1L), "construir_aba_carregamentos()", substr(ui, fim + 1L, nchar(ui)))
}

integrar_carregamentos <- function(pasta) {
  arquivos <- c(app = file.path(pasta, "app.R"), ui = file.path(pasta, "R", "ui.R"))
  if (any(!file.exists(arquivos))) stop("Confira a pasta do painel: app.R e R/ui.R são necessários.", call. = FALSE)
  anterior <- lapply(arquivos, function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
  novo <- anterior
  if (!grepl('"carregamentos_dados.R"', novo$app, fixed = TRUE)) {
    if (!grepl('"ui.R"', novo$app, fixed = TRUE)) stop("Não encontrei a lista de módulos em app.R.", call. = FALSE)
    novo$app <- sub('"ui.R"', '"carregamentos_dados.R", "carregamentos_mapas.R", "carregamentos_ui.R", "carregamentos_server.R", "ui.R"', novo$app, fixed = TRUE)
  }
  if (!grepl('"carregamentos_arquivos.R"', novo$app, fixed = TRUE)) {
    if (!grepl('"carregamentos_mapas.R"', novo$app, fixed = TRUE))
      stop("Não encontrei o módulo de mapas para integrar o catálogo de imagens.", call. = FALSE)
    novo$app <- sub('"carregamentos_mapas.R"', '"carregamentos_mapas.R", "carregamentos_arquivos.R"', novo$app, fixed = TRUE)
  }
  if (!grepl("carregamentos_estado <- registrar_carregamentos(", novo$app, fixed = TRUE)) {
    ancora <- "  associacao_complexos <- reactive"
    if (!grepl(ancora, novo$app, fixed = TRUE)) stop("Não encontrei o ponto de integração no servidor de app.R.", call. = FALSE)
    novo$app <- sub(ancora, paste0("  carregamentos_estado <- registrar_carregamentos(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)\n", ancora), novo$app, fixed = TRUE)
  }
  novo$ui <- substituir_aba_carregamentos(novo$ui)
  for (t in novo) parse(text = t)
  if (identical(anterior, novo)) return(invisible("Integração já instalada"))
  backup <- file.path(pasta, "04_exportacoes", paste0("backup_antes_carregamentos_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  if (dir.exists(backup)) backup <- tempfile("backup_antes_carregamentos_", tmpdir = dirname(backup))
  dir.create(backup, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(arquivos, file.path(backup, c("app.R", "ui.R")))))
    stop("Falha ao criar backup; integração não gravada.", call. = FALSE)
  tryCatch(for (id in names(arquivos)) writeLines(novo[[id]], arquivos[[id]], useBytes = TRUE),
    error = function(e) {
      file.copy(file.path(backup, c("app.R", "ui.R")), arquivos, overwrite = TRUE)
      stop("A integração foi revertida: ", conditionMessage(e), call. = FALSE)
    })
  message("Rede e carregamento integrada. Backup: ", backup)
  invisible(backup)
}

substituir_aba_distancia <- function(ui) {
  if (grepl("construir_aba_distancia()", ui, fixed = TRUE)) return(ui)
  inicio <- regexpr('aba_futura\\(\\s*["\u0027]Distância média["\u0027]', ui, perl = TRUE)[1]
  if (inicio < 1L) stop("Não encontrei a aba planejada Distância média em R/ui.R. Nenhum arquivo alterado.", call. = FALSE)
  chars <- strsplit(ui, "", fixed = TRUE)[[1]]
  nivel <- 0L; aspas <- ""; escape <- FALSE; comentario <- FALSE; fim <- NA_integer_
  for (i in seq.int(inicio, length(chars))) {
    c <- chars[i]
    if (comentario) {if (c == "\n") comentario <- FALSE; next}
    if (nzchar(aspas)) {
      if (escape) escape <- FALSE else if (c == "\\") escape <- TRUE else if (c == aspas) aspas <- ""
      next
    }
    if (c == "#") {comentario <- TRUE; next}
    if (c %in% c('"', "'", intToUtf8(96))) {aspas <- c; next}
    if (c == "(") nivel <- nivel + 1L
    if (c == ")") {nivel <- nivel - 1L; if (nivel == 0L) {fim <- i; break}}
  }
  if (is.na(fim)) stop("Não foi possível delimitar a aba de distância.", call. = FALSE)
  paste0(substr(ui, 1L, inicio - 1L), "construir_aba_distancia()", substr(ui, fim + 1L, nchar(ui)))
}
integrar_distancia <- function(pasta) {
  modulos <- c("distancia_dados.R", "distancia_sqlite.R", "distancia_graficos.R", "distancia_ui.R", "distancia_server.R")
  arquivos <- c(app = file.path(pasta, "app.R"), ui = file.path(pasta, "R", "ui.R"))
  if (any(!file.exists(arquivos)) || any(!file.exists(file.path(pasta, "R", modulos))))
    stop("Extraia todos os arquivos dentro da pasta do painel existente.", call. = FALSE)
  for (f in file.path(pasta, "R", modulos)) parse(file = f, encoding = "UTF-8")
  anterior <- lapply(arquivos, function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
  novo <- anterior
  for (m in modulos) {
    token <- paste0('"', m, '"')
    if (!grepl(token, novo$app, fixed = TRUE)) {
      if (!grepl('"ui.R"', novo$app, fixed = TRUE)) stop("Não encontrei a lista de módulos em app.R.", call. = FALSE)
      ancora <- if (m == "distancia_sqlite.R" && grepl('"distancia_dados.R"', novo$app, fixed = TRUE))
        '"distancia_dados.R"' else '"ui.R"'
      novo$app <- sub(ancora, if (m == "distancia_sqlite.R" && ancora == '"distancia_dados.R"')
        paste0(ancora, ', ', token) else paste0(token, ', ', ancora), novo$app, fixed = TRUE)
    }
  }
  if (!grepl("distancia_estado <- registrar_distancia(", novo$app, fixed = TRUE)) {
    ancora <- "  associacao_complexos <- reactive"
    if (!grepl(ancora, novo$app, fixed = TRUE)) stop("Não encontrei o ponto de integração no servidor de app.R.", call. = FALSE)
    novo$app <- sub(ancora, paste0("  distancia_estado <- registrar_distancia(input, output, session, selecionados, referencia, cadastro, revisao, APP_DIR)\n", ancora), novo$app, fixed = TRUE)
  }
  novo$ui <- substituir_aba_distancia(novo$ui)
  for (t in novo) parse(text = t)
  if (identical(anterior, novo)) return(invisible("Integração já instalada"))
  backup <- file.path(pasta, "04_exportacoes", paste0("backup_antes_distancia_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  if (dir.exists(backup)) backup <- tempfile("backup_antes_distancia_", tmpdir = dirname(backup))
  dir.create(backup, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(arquivos, file.path(backup, c("app.R", "ui.R"))))) stop("Falha no backup; integração não gravada.", call. = FALSE)
  tryCatch(for (id in names(arquivos)) writeLines(novo[[id]], arquivos[[id]], useBytes = TRUE), error = function(e) {
    file.copy(file.path(backup, c("app.R", "ui.R")), arquivos, overwrite = TRUE)
    stop("A integração foi revertida: ", conditionMessage(e), call. = FALSE)
  })
  message("Aba Distância média integrada. Backup: ", backup)
  invisible(backup)
}

# APLICAÇÃO SEGURA DA CORREÇÃO ANTAQ POR COMPLEXO
RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
if (!dir.exists(RAIZ)) stop("Raiz não encontrada: ", RAIZ, call. = FALSE)

arquivos <- unique(c(
  file.path(RAIZ, "app.R"),
  list.files(file.path(RAIZ, "R"), pattern = "\\.R$", full.names = TRUE, recursive = TRUE)
))
arquivos <- arquivos[file.exists(arquivos)]

antigo <- "comparar_portos_antaq(antaq_recorte(), a$pontos, portos_atuais(), selecionados(), cadastro())"
novo   <- "comparar_portos_antaq(antaq_recorte(), a$pontos, portos_associados(), selecionados(), cadastro())"

achados <- character()
for (a in arquivos) {
  x <- readLines(a, warn = FALSE, encoding = "UTF-8")
  if (any(grepl(antigo, x, fixed = TRUE))) achados <- c(achados, a)
}

if (!length(achados)) {
  # Talvez a correção já tenha sido aplicada.
  ja <- character()
  for (a in arquivos) {
    x <- readLines(a, warn = FALSE, encoding = "UTF-8")
    if (any(grepl(novo, x, fixed = TRUE))) ja <- c(ja, a)
  }
  if (length(ja)) {
    cat("Correção da chamada já estava aplicada em:\n", paste(ja, collapse = "\n"), "\n")
  } else {
    stop("Não encontrei a chamada comparar_portos_antaq esperada. Nada foi alterado.", call. = FALSE)
  }
} else {
  if (length(achados) > 1L) {
    stop("A chamada apareceu em mais de um arquivo. Nada foi alterado: ", paste(achados, collapse = ", "), call. = FALSE)
  }
  alvo <- achados[[1]]
  backup <- paste0(alvo, ".backup_antaq_complexo_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  if (!file.copy(alvo, backup, overwrite = FALSE)) stop("Falha ao criar backup de ", alvo, call. = FALSE)
  x <- readLines(alvo, warn = FALSE, encoding = "UTF-8")
  x <- gsub(antigo, novo, x, fixed = TRUE)
  writeLines(x, alvo, useBytes = TRUE)
  cat("Chamada corrigida em:", alvo, "\n")
  cat("Backup criado em:", backup, "\n")
}

cat("\nCORREÇÃO ANTAQ POR COMPLEXO APLICADA.\n")
cat("Feche e abra novamente o painel para recarregar R/antaq.R e o servidor.\n")

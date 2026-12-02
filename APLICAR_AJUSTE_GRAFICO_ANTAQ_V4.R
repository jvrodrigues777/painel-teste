# ==============================================================================
# AJUSTE VISUAL ANTAQ V4 - RÓTULOS TOTALMENTE FORA DA BARRA
# ==============================================================================
RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
UI <- file.path(RAIZ, "R", "ui.R")
JS <- file.path(RAIZ, "www", "ajuste_grafico_antaq.js")

if (!file.exists(UI)) stop("Não encontrei R/ui.R em: ", UI, call. = FALSE)
if (!file.exists(JS)) stop("Não encontrei www/ajuste_grafico_antaq.js. Extraia o ZIP na raiz da 11A.", call. = FALSE)

x <- readLines(UI, warn = FALSE, encoding = "UTF-8")
backup <- paste0(UI, ".backup_grafico_antaq_v2_", format(Sys.time(), "%Y%m%d_%H%M%S"))
if (!file.copy(UI, backup, overwrite = FALSE)) stop("Falha ao criar backup de R/ui.R.", call. = FALSE)

# Atualiza a versão do JS para forçar o navegador a carregar o arquivo novo.
if (any(grepl("ajuste_grafico_antaq.js", x, fixed = TRUE))) {
  x <- gsub(
    'ajuste_grafico_antaq\\.js\\?v=[0-9-]+',
    'ajuste_grafico_antaq.js?v=20261021-4',
    x
  )

  # Caso a referência exista sem ?v=...
  x <- gsub(
    'ajuste_grafico_antaq\\.js"',
    'ajuste_grafico_antaq.js?v=20261021-4"',
    x,
    fixed = FALSE
  )
} else {
  alvo <- grep('tags\\$script\\(src = "mapas_portos\\.js', x)
  if (!length(alvo)) stop("Não encontrei mapas_portos.js em R/ui.R. Nada foi alterado.", call. = FALSE)
  i <- alvo[[1]]
  x[i] <- sub(
    '(tags\\$script\\(src = "mapas_portos\\.js[^)]*\\))',
    '\\1, tags$script(src = "ajuste_grafico_antaq.js?v=20261021-4")',
    x[i]
  )
}

if (!any(grepl("ajuste_grafico_antaq.js?v=20261021-4", x, fixed = TRUE))) {
  stop("Não consegui atualizar a referência do JavaScript. Nada será salvo.", call. = FALSE)
}

writeLines(x, UI, useBytes = TRUE)
cat("\nAJUSTE V4 APLICADO.\n")
cat("- Meta_v01: rótulos posicionados fora da barra escura.\n")
cat("- margem direita ampliada para não cortar os valores.\n")
cat("- cache do JS atualizado para v=20261021-4.\n")
cat("Backup:", backup, "\n")
cat("Feche e abra o painel novamente.\n")

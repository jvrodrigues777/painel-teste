# ==============================================================================
# AJUSTE VISUAL DO GRÁFICO DE DIFERENÇA PERCENTUAL ANTAQ - PNL2050 11A
#
# - gráfico fica acima do ranking;
# - altura dinâmica conforme nº de complexos e cenários;
# - maior espaçamento entre grupos de barras;
# - margens ajustadas para nomes e rótulos;
# - nenhuma alteração nos dados ou cálculos.
# ==============================================================================

RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
UI <- file.path(RAIZ, "R", "ui.R")
JS <- file.path(RAIZ, "www", "ajuste_grafico_antaq.js")

if (!file.exists(UI)) stop("Não encontrei R/ui.R em: ", UI, call. = FALSE)
if (!file.exists(JS)) stop("Não encontrei www/ajuste_grafico_antaq.js. Extraia o ZIP na raiz da 11A.", call. = FALSE)

x <- readLines(UI, warn = FALSE, encoding = "UTF-8")

# Não duplica se já estiver instalado.
if (any(grepl("ajuste_grafico_antaq.js", x, fixed = TRUE))) {
  cat("O ajuste visual já está referenciado em R/ui.R. Nada a alterar.\n")
} else {
  backup <- paste0(UI, ".backup_grafico_antaq_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  if (!file.copy(UI, backup, overwrite = FALSE)) stop("Falha ao criar backup de R/ui.R.", call. = FALSE)

  # A função construir_ui possui o header com tags$head(...). Inserimos o JS
  # após mapas_portos.js, preservando todo o resto da UI atual.
  alvo <- grep('tags\\$script\\(src = "mapas_portos\\.js', x)
  if (!length(alvo)) {
    stop(
      "Não encontrei a referência mapas_portos.js em R/ui.R. Nada foi alterado. Backup: ",
      backup,
      call. = FALSE
    )
  }
  i <- alvo[[1]]

  # O header normalmente está numa única linha ou continua na seguinte.
  # Acrescenta o script imediatamente após a chamada mapas_portos.js.
  x[i] <- sub(
    '(tags\\$script\\(src = "mapas_portos\\.js[^)]*\\))',
    '\\1, tags$script(src = "ajuste_grafico_antaq.js?v=20261021-1")',
    x[i]
  )

  # Caso a expressão esteja repartida de forma inesperada, valida antes de salvar.
  if (!any(grepl("ajuste_grafico_antaq.js", x, fixed = TRUE))) {
    stop("Não consegui inserir a referência ao JS. Nada foi salvo. Backup: ", backup, call. = FALSE)
  }

  writeLines(x, UI, useBytes = TRUE)
  cat("Referência adicionada em R/ui.R.\n")
  cat("Backup:", backup, "\n")
}

cat("\n============================================================\n")
cat("AJUSTE VISUAL DO GRÁFICO ANTAQ INSTALADO\n")
cat("============================================================\n")
cat("Feche o painel e abra novamente para carregar o novo JavaScript.\n")
cat("Nenhum dado, associação ou cálculo foi alterado.\n")

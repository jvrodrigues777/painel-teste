# ==============================================================================
# 26_preparar_ferrovias_cenario.R
# Prepara o cache ferroviário do cenário atual para o Painel PNL2050.
# Saída principal: 02_processados/rede_ferroviaria.rds
# ==============================================================================

RAIZ_PAINEL <- getOption(
  "pnl2050.pasta",
  "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
)

CENARIO_ID <- getOption(
  "pnl2050.cenario_id",
  Sys.getenv("PNL_CENARIO_ID", unset = "")
)

if (!nzchar(CENARIO_ID)) {
  stop("Defina options(pnl2050.cenario_id=...) ou PNL_CENARIO_ID.", call. = FALSE)
}

if (!grepl("^[a-z0-9_]+$", CENARIO_ID)) {
  stop("CENARIO_ID deve usar somente letras minúsculas, números e _.", call. = FALSE)
}

APP_DIR <- RAIZ_PAINEL

source(
  file.path(APP_DIR, "00_config", "configuracao.R"),
  local = TRUE,
  encoding = "UTF-8"
)

for (f in c("dados.R", "ferrovias_rede.R")) {
  source(
    file.path(APP_DIR, "R", f),
    local = TRUE,
    encoding = "UTF-8"
  )
}

cat("\n============================================================\n")
cat("FERROVIAS - ", CENARIO_ID, "\n", sep = "")
cat("============================================================\n")

resultado_ferro <- importar_rede_ferro(
  APP_DIR,
  CENARIO_ID,
  forcar = TRUE
)

arquivo_saida <- file.path(
  APP_DIR,
  "02_cenarios",
  CENARIO_ID,
  "02_processados",
  "rede_ferroviaria.rds"
)

if (!file.exists(arquivo_saida)) {
  stop("rede_ferroviaria.rds não foi criado.", call. = FALSE)
}

if (!is.list(resultado_ferro) ||
    is.null(resultado_ferro$links) ||
    !nrow(resultado_ferro$links)) {
  stop("Cache ferroviário criado, mas sem links.", call. = FALSE)
}

cat("Links ferroviários dirigidos: ", nrow(resultado_ferro$links), "\n", sep = "")
cat("Produtos disponíveis: ", length(resultado_ferro$produtos_disponiveis), "\n", sep = "")
cat("Arquivo: ", arquivo_saida, "\n", sep = "")
cat("FERROVIAS: OK\n")

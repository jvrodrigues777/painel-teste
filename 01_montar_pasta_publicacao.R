# ============================================================
# PNL 2050 - MONTAR PASTA LIMPA DE PUBLICAÇÃO
# ============================================================
options(stringsAsFactors = FALSE)

origem <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
destino <- "S:/CGIP/Atividades_modelo/11b_painel_PNL2050_publicacao"

cat("\n============================================================\n")
cat("PNL 2050 - MONTAGEM DA PASTA DE PUBLICAÇÃO\n")
cat("============================================================\n")
cat("Origem : ", origem, "\n", sep = "")
cat("Destino: ", destino, "\n", sep = "")

if (!dir.exists(origem)) stop("Pasta de origem não encontrada: ", origem, call. = FALSE)
if (!file.exists(file.path(origem, "app.R"))) stop("app.R não encontrado na origem.", call. = FALSE)

origem_norm  <- normalizePath(origem, winslash = "/", mustWork = TRUE)
destino_norm <- normalizePath(destino, winslash = "/", mustWork = FALSE)

if (tolower(origem_norm) == tolower(destino_norm)) stop("ERRO DE SEGURANÇA: origem e destino são iguais.", call. = FALSE)
if (!grepl("11b_painel_PNL2050_publicacao$", destino_norm, ignore.case = TRUE)) {
  stop("ERRO DE SEGURANÇA: destino inesperado. Nada foi apagado.", call. = FALSE)
}

copiar_arquivo <- function(relativo, obrigatorio = TRUE) {
  src <- file.path(origem, relativo); dst <- file.path(destino, relativo)
  if (!file.exists(src)) {
    if (obrigatorio) stop("Arquivo obrigatório não encontrado: ", src, call. = FALSE)
    message("[IGNORADO] Arquivo opcional ausente: ", relativo); return(FALSE)
  }
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(src, dst, overwrite = TRUE, copy.mode = TRUE)) stop("Não foi possível copiar: ", relativo, call. = FALSE)
  message("[OK] ", relativo); TRUE
}

copiar_pasta <- function(relativo, obrigatorio = TRUE) {
  src <- file.path(origem, relativo); dst <- file.path(destino, relativo)
  if (!dir.exists(src)) {
    if (obrigatorio) stop("Pasta obrigatória não encontrada: ", src, call. = FALSE)
    message("[IGNORADO] Pasta opcional ausente: ", relativo); return(FALSE)
  }
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  if (dir.exists(dst)) unlink(dst, recursive = TRUE, force = TRUE)
  if (!file.copy(src, dirname(dst), recursive = TRUE, overwrite = TRUE)) stop("Não foi possível copiar a pasta: ", relativo, call. = FALSE)
  message("[OK] ", relativo, "/"); TRUE
}

ler_cenarios_publicacao <- function() {
  arq <- file.path(origem, "01_cadastros", "cenarios.csv")
  if (!file.exists(arq)) stop("Cadastro de cenários não encontrado: ", arq, call. = FALSE)
  x <- tryCatch(read.csv2(arq, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(x) || ncol(x) <= 1) x <- read.csv(arq, check.names = FALSE, stringsAsFactors = FALSE)
  if (!"cenario_id" %in% names(x)) stop("cenarios.csv não possui a coluna cenario_id.", call. = FALSE)
  x$cenario_id <- trimws(as.character(x$cenario_id))
  candidatos_ativo <- intersect(names(x), c("ativo","ativa","publicar","publicacao","habilitado","habilitada"))
  if (length(candidatos_ativo)) {
    campo <- candidatos_ativo[1]; v <- tolower(trimws(as.character(x[[campo]])))
    x <- x[v %in% c("1","true","t","sim","s","yes","y"), , drop = FALSE]
  }
  x <- x[nzchar(x$cenario_id) & !is.na(x$cenario_id), , drop = FALSE]
  if (!nrow(x)) stop("Nenhum cenário válido encontrado em cenarios.csv.", call. = FALSE)
  unique(x$cenario_id)
}

cat("\nLimpando somente a pasta de publicação...\n")
if (dir.exists(destino)) unlink(destino, recursive = TRUE, force = TRUE)
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(destino)) stop("Não foi possível criar a pasta de publicação.", call. = FALSE)

copiar_arquivo("app.R")
copiar_arquivo(file.path("00_config", "configuracao.R"))
copiar_pasta("www", obrigatorio = FALSE)

arquivos_r <- c(
  "dados.R","antaq.R","complexos.R","produtos_portos.R","graficos.R","mapas_portos.R",
  "ferrovias_rede.R","ferrovias_saff.R","mapas_ferrovias.R","ferrovias_ui.R","ferrovias_server.R",
  "matrizes_dados.R","matrizes_regioes.R","matrizes_ui.R","matrizes_server.R",
  "carregamentos_dados.R","carregamentos_mapas.R","carregamentos_arquivos.R","carregamentos_ui.R","carregamentos_server.R",
  "emissoes_dados.R","emissoes_graficos.R","emissoes_ui.R","emissoes_server.R",
  "distancia_dados.R","distancia_sqlite.R","distancia_graficos.R","distancia_ui.R","distancia_server.R",
  "custos_dados.R","custos_graficos.R","custos_server.R","ui.R"
)
for (f in arquivos_r) copiar_arquivo(file.path("R", f))

copiar_pasta("01_cadastros")
cenarios <- ler_cenarios_publicacao()
cat("\nCenários para publicação:\n", paste0(" - ", cenarios, collapse = "\n"), "\n", sep = "")
for (id in cenarios) {
  relativo <- file.path("02_cenarios", id, "02_processados")
  if (!dir.exists(file.path(origem, relativo))) { warning("Sem 02_processados para o cenário: ", id); next }
  copiar_pasta(relativo)
}

copiar_pasta("06_observados", obrigatorio = FALSE)
copiar_pasta("03_comparacoes", obrigatorio = FALSE)

for (b in c("scripts","07_criacao_cenario","04_exportacoes")) {
  alvo <- file.path(destino, b)
  if (file.exists(alvo) || dir.exists(alvo)) unlink(alvo, recursive = TRUE, force = TRUE)
}

obrigatorios <- c("app.R", file.path("00_config","configuracao.R"), file.path("R","ui.R"), file.path("R","dados.R"), file.path("01_cadastros","cenarios.csv"))
faltantes <- obrigatorios[!file.exists(file.path(destino, obrigatorios))]
if (length(faltantes)) stop("Publicação incompleta. Faltam:\n", paste0(" - ", faltantes, collapse="\n"), call. = FALSE)

todos_arquivos <- list.files(destino, recursive = TRUE, full.names = TRUE, all.files = FALSE)
info <- file.info(todos_arquivos)
tamanho_total <- sum(info$size[is.finite(info$size)], na.rm = TRUE)
cenarios_copiados <- cenarios[dir.exists(file.path(destino, "02_cenarios", cenarios, "02_processados"))]

auditoria <- data.frame(
  item=c("origem","destino","data_criacao","arquivos","tamanho_mb","cenarios"),
  valor=c(origem_norm, normalizePath(destino, winslash="/", mustWork=TRUE), format(Sys.time(), "%Y-%m-%d %H:%M:%S"), as.character(length(todos_arquivos)), as.character(round(tamanho_total/1024^2,1)), paste(cenarios_copiados, collapse=", ")),
  stringsAsFactors=FALSE
)
write.csv(auditoria, file.path(destino,"AUDITORIA_PUBLICACAO.csv"), row.names=FALSE, fileEncoding="UTF-8")

cat("\n============================================================\n")
cat("PASTA DE PUBLICAÇÃO CRIADA COM SUCESSO\n")
cat("============================================================\n")
cat(destino, "\n")
cat("Arquivos: ", length(todos_arquivos), "\n", sep="")
cat("Tamanho aproximado: ", round(tamanho_total/1024^2,1), " MB\n", sep="")
cat("Cenários copiados: ", length(cenarios_copiados), "\n", sep="")
cat("\nAgora abra o app.R da 11b e teste o painel inteiro.\n")

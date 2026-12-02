# Conferência dos arquivos preparados. Não depende de .Rproj nem de Python.
pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
arquivo_fluxos <- file.path(pasta_painel, "06_observados", "saff", "02_processados", "fluxos_od_2023.csv")
arquivo_associacoes <- file.path(pasta_painel, "01_cadastros", "associacao_estacoes_saff.csv")

ler_saff <- function(caminho) {
  if (!file.exists(caminho)) stop("Arquivo não encontrado: ", caminho, call. = FALSE)
  read.table(caminho, header = TRUE, sep = ";", dec = ".", quote = "\"",
    comment.char = "", fileEncoding = "UTF-8-BOM", colClasses = "character",
    check.names = FALSE, stringsAsFactors = FALSE, na.strings = character())
}
fluxos <- ler_saff(arquivo_fluxos)
associacoes <- ler_saff(arquivo_associacoes)
tu <- as.numeric(fluxos$tu)
tku <- as.numeric(fluxos$tku)
if (any(!is.finite(tu)) || any(!is.finite(tku))) stop("TU/TKU inválidos nos arquivos preparados.", call. = FALSE)
if (anyDuplicated(fluxos$fluxo_id)) stop("Identificadores de fluxo duplicados.", call. = FALSE)
num_saff <- function(x, casas = 0L) format(round(x, casas), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
message("Fluxos OD: ", nrow(fluxos))
message("TU total: ", num_saff(sum(tu)), " t")
message("TKU total: ", num_saff(sum(tku)))
message("Distância média: ", num_saff(sum(tku) / sum(tu), 2), " km")
message("Vínculos de estação associados: ", sum(associacoes$status == "Associada"), " de ", nrow(associacoes))
pendentes <- associacoes[associacoes$status != "Associada", , drop = FALSE]
if (nrow(pendentes)) print(pendentes[c("ferrovia_planilha", "uf_planilha", "estacao_planilha", "metodo")], row.names = FALSE)
message("Caminhos candidatos: ", sum(fluxos$status_rota == "Caminho candidato"), "; não representam os percursos oficiais observados.")
message("Conferência visual: ", file.path(pasta_painel, "06_observados", "saff", "CONFERIR_SAFF.html"))

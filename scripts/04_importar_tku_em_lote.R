# Um caminho por linha; os caminhos de cada rodada ficam na tabela do lote.
pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
arquivo_lote <- file.path(pasta_painel, "01_cadastros", "lotes_importacao_tku.csv")
sobrescrever <- FALSE

source(file.path(pasta_painel, "R", "dados.R"), encoding = "UTF-8")
source(file.path(pasta_painel, "R", "importacao.R"), encoding = "UTF-8")
lote <- ler_csv(arquivo_lote, sep = ";")
importar_lote_tku(lote, file.path(pasta_painel, "02_cenarios"), sobrescrever)

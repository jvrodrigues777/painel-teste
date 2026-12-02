# Todos os caminhos ficam dentro da pasta compartilhada.
pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
pasta_dados_antigos <- file.path(pasta_painel, "05_importacao", "previa", "data")
# Se o TKU está junto aos demais dados, mantenha a linha abaixo.
# Se estiver em outra pasta, coloque o caminho completo nesta mesma linha.
pasta_resultados_tku <- pasta_dados_antigos
sobrescrever <- FALSE

source(file.path(pasta_painel, "R", "dados.R"), encoding = "UTF-8")
source(file.path(pasta_painel, "R", "importacao.R"), encoding = "UTF-8")

importar_previa(pasta_dados_antigos, file.path(pasta_painel, "02_cenarios"),
  ids = c(base_13a = "Base 13A", meta_v01 = "V1"), sobrescrever = sobrescrever,
  pasta_origem_tku = pasta_resultados_tku)

# Cria pastas sem inventar resultados e sem modificar o cadastro existente.
pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
ids_novos <- c("meta_v02", "meta_v03", "meta_v04", "meta_v05", "meta_v06")

source(file.path(pasta_painel, "R", "importacao.R"), encoding = "UTF-8")
for (id in ids_novos) criar_estrutura_cenario(id, file.path(pasta_painel, "02_cenarios"))
message("Pastas preparadas. Acrescente os IDs e descritivos em 01_cadastros/cenarios.csv.")

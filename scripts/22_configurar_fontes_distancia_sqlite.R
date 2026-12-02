# Configuração inicial das fontes para todas as versões ativas.
# Reconhece a estrutura dos bancos e abre uma janela somente quando uma
# versão possui mais de uma exportação de carregamento compatível.
# As escolhas ficam salvas em 01_cadastros/distancia_media_sqlite.csv.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11_painel_PNL2050")
  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel.", call. = FALSE)
  for (f in c("dados.R", "distancia_dados.R", "distancia_sqlite.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  resumo <- configurar_fontes_distancia_sqlite(pasta_painel, cadastro,
    escolher_arquivo = getOption("pnl2050.distancia.escolher_arquivo", NULL))
  print(resumo, row.names = FALSE)
  message("Execute scripts/21_preparar_distancia_sqlite_lote.R para preparar todas as versões.")
})

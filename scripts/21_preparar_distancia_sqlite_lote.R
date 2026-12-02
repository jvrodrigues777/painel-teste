# Prepara todas as versões ativas de cenarios.csv, sem menu.
# Coloque a exportação em 02_cenarios/<id>/01_brutos/03_carregamentos.
# A estrutura distingue o banco de carregamento dos demais SQLite da pasta.
# Havendo duas exportações compatíveis, salve a escolha pelo script 22.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11_painel_PNL2050")
  forcar_preparacao <- getOption("pnl2050.distancia.forcar", FALSE)
  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel.", call. = FALSE)
  for (f in c("dados.R", "distancia_dados.R", "distancia_sqlite.R", "distancia_instalacao.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  source(file.path(pasta_painel, "scripts", "19_preparar_distancia_sqlite.R"), local = TRUE, encoding = "UTF-8")
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  message("Preparando todas as versões cadastradas: ", paste(cadastro$nome, collapse = ", "), ".")
  resumo <- preparar_distancia_sqlite_lote(pasta_painel, cadastro, forcar = forcar_preparacao)
  integrar_distancia(pasta_painel)
  print(resumo, row.names = FALSE)
  if (any(!resumo$status %in% c("Preparado", "Reutilizado")))
    message("Há versões pendentes. Confira arquivo_sqlite e 03_comparacoes/preparacao_distancia_sqlite_lote.csv. As demais foram processadas.")
  else message("Resumos SQLite preparados. Abra o painel e selecione as versões no Início.")
})

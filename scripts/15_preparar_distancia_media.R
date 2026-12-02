# Atualiza a interface e reapresenta os pequenos resumos SQLite já associados.
# Para preparar todas as versões, execute o script 21.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11_painel_PNL2050")
  forcar_preparacao <- FALSE
  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel.", call. = FALSE)
  for (f in c("dados.R", "distancia_dados.R", "distancia_sqlite.R", "distancia_instalacao.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  integrar_distancia(pasta_painel)
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  resumo <- preparar_distancia(pasta_painel, cadastro, forcar = forcar_preparacao)
  print(resumo, row.names = FALSE)
  if (any(resumo$status == "Erro")) message("Confira 03_comparacoes/preparacao_distancia_media.csv. Prepare as versões pendentes pelo script 21.")
  else if (any(!resumo$cobertura %in% c("Completo", "Sem carregamento"))) message("Há carregamentos incompletos. Consulte a cobertura da aba.")
  else message("Distância média dos links preparada. Abra o painel e selecione as versões no Início.")
})

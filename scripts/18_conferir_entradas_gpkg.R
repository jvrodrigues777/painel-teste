# Conferência offline: atributos de todos os tipos de link, sem medir geometria.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11_painel_PNL2050")
  pacotes <- c("DBI", "RSQLite")
  faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltam)) stop("Instale os pacotes: ", paste(faltam, collapse = ", "), call. = FALSE)
  for (f in c("dados.R", "ferrovias_rede.R", "carregamentos_dados.R", "distancia_dados.R", "distancia_gpkg.R", "distancia_entradas.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  resumo <- distancia_conferir_entradas(pasta_painel, cadastro)
  print(resumo, row.names = FALSE)
  message("Conferência: 03_comparacoes/conferencia_entradas_gpkg.csv e tipos_links_entradas.csv.")
  message("Exemplos de links: 02_cenarios/<id>/02_processados/distancia_media/gpkg/entradas/amostras_links.csv.")
  message("O diagnóstico ajuda a identificar as entradas da carga. Não estima TU único nem a distância média das viagens.")
})

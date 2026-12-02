# Pare o painel antes de executar.
# Reutiliza o objeto resultado do script 19. Se não estiver na memória,
# pede o arquivo resumo_distancia_sqlite.rds já salvo (não o banco bruto).
# Escolha o cenário ao qual esse resultado realmente pertence.
# O ano abaixo é apenas um metadado da fonte; não cria filtro de ano na aba.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11_painel_PNL2050")
  ano_carregamento <- getOption("pnl2050.distancia.ano", 2050L)
  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel.", call. = FALSE)
  for (f in c("dados.R", "distancia_dados.R", "distancia_sqlite.R", "distancia_instalacao.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))

  cenario_id <- getOption("pnl2050.distancia.cenario", NULL)
  if (is.null(cenario_id)) {
    if (!interactive()) stop("Defina options(pnl2050.distancia.cenario = 'cenario_id') para execução sem interação.", call. = FALSE)
    escolha <- utils::menu(paste0(cadastro$nome, " [", cadastro$cenario_id, "]"),
      title = "Este resumo SQLite pertence a qual cenário?")
    if (!escolha) stop("Nenhum cenário escolhido; nenhum resultado foi alterado.", call. = FALSE)
    cenario_id <- cadastro$cenario_id[escolha]
  }
  arquivo_resumo <- getOption("pnl2050.distancia.resumo", NULL)
  resultado_atual <- if (!is.null(arquivo_resumo)) readRDS(arquivo_resumo) else
    get0("resultado", envir = .GlobalEnv, inherits = FALSE)
  if (!is.list(resultado_atual) || !is.data.frame(resultado_atual$resumo)) {
    if (!interactive()) stop("Disponibilize o objeto resultado ou a opção pnl2050.distancia.resumo.", call. = FALSE)
    message("Selecione o arquivo resumo_distancia_sqlite.rds gerado pelo script 19.")
    resultado_atual <- readRDS(file.choose())
  }
  registrar_distancia_sqlite(pasta_painel, cadastro, resultado_atual, cenario_id, ano_carregamento)
  integrar_distancia(pasta_painel)
  resumo <- preparar_distancia(pasta_painel, cadastro)
  print(resumo, row.names = FALSE)
  message("Integração concluída para ", cadastro$nome[match(cenario_id, cadastro$cenario_id)], ".")
  message("Abra o painel. Para comparar outra versão, prepare o SQLite dela pelo script 19 e repita o 20.")
})

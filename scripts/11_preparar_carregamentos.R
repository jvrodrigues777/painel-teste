# Execute com o painel parado. Usa as redes completas já utilizadas em Ferrovias.
local({
  pasta_painel <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11a_painel_PNL2050")
  tolerancia_desenho_m <- 500 # Só o desenho; 0 preserva todos os vértices.
  forcar_reprocessamento <- FALSE

  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel no início do script.", call. = FALSE)
  pacotes <- c("sf", "plotly", "htmlwidgets", "htmltools")
  faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes)) install.packages(faltantes, repos = "https://cloud.r-project.org")
  for (p in pacotes) if (!requireNamespace(p, quietly = TRUE)) stop("Pacote indisponível: ", p, call. = FALSE)
  for (f in c("dados.R", "ferrovias_rede.R", "carregamentos_dados.R", "carregamentos_instalacao.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")

  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))

  # Quando chamado pelo orquestrador de nova versão, processa SOMENTE esse cenário.
  cenario_alvo <- Sys.getenv("PNL_CENARIO_ID", unset = "")
  if (nzchar(cenario_alvo)) {
    if (!cenario_alvo %in% cadastro$cenario_id) {
      stop("Cenário não encontrado em 01_cadastros/cenarios.csv: ", cenario_alvo, call. = FALSE)
    }
    cadastro <- cadastro[cadastro$cenario_id == cenario_alvo, , drop = FALSE]
    message("Processamento restrito ao cenário: ", cenario_alvo)
  }

  registros <- lapply(cadastro$cenario_id, function(id) {
    r <- tryCatch(preparar_carregamento(pasta_painel, id, tolerancia_desenho_m, forcar_reprocessamento),
      error = function(e) e)
    if (inherits(r, "error")) return(data.frame(cenario_id = id, status = conditionMessage(r),
      links = NA_integer_, campos = NA_integer_, vertices_originais = NA_real_, vertices_mapa = NA_real_,
      geometria_mib = NA_real_))
    m <- r$manifesto
    data.frame(cenario_id = id, status = r$status, links = m$n_links, campos = nrow(m$campos),
      vertices_originais = m$vertices_antes, vertices_mapa = m$vertices_depois,
      geometria_mib = round(m$bytes_geometria/1024^2, 3))
  })
  resumo <- do.call(rbind, registros)
  dir.create(file.path(pasta_painel, "03_comparacoes"), recursive = TRUE, showWarnings = FALSE)
  arq_resumo <- file.path(pasta_painel, "03_comparacoes", "preparacao_carregamentos.csv")

  # Não apaga o histórico dos outros cenários quando a execução é individual.
  if (nzchar(cenario_alvo) && file.exists(arq_resumo)) {
    anterior <- tryCatch(
      read.csv2(arq_resumo, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM"),
      error = function(e) NULL
    )
    if (!is.null(anterior) && "cenario_id" %in% names(anterior)) {
      anterior <- anterior[anterior$cenario_id != cenario_alvo, , drop = FALSE]
      resumo_salvar <- rbind(anterior, resumo)
    } else {
      resumo_salvar <- resumo
    }
  } else {
    resumo_salvar <- resumo
  }

  write.csv2(resumo_salvar, arq_resumo,
    row.names = FALSE, fileEncoding = "UTF-8", na = "")
  print(resumo, row.names = FALSE)
  integrar_carregamentos(pasta_painel)
  if (!any(resumo$status %in% c("Preparado", "Já preparado"))) message("Confira os caminhos das redes no resumo acima.")
  else message("Preparação concluída. Abra o painel e selecione Rede e carregamento.")
})

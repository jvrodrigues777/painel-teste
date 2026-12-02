# ==============================================================================
# 14_preparar_emissoes.R
# Processa emissões SOMENTE do cenário definido em options(pnl2050.cenario_id)
# ==============================================================================

local({
  pasta_painel <- getOption(
    "pnl2050.pasta",
    "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  )

  cenario_alvo <- trimws(as.character(getOption("pnl2050.cenario_id", "")))
  if (!nzchar(cenario_alvo)) {
    stop("Defina options(pnl2050.cenario_id = 'meta_teste1').", call. = FALSE)
  }

  forcar_preparacao <- TRUE

  if (!file.exists(file.path(pasta_painel, "app.R"))) {
    stop("Confira pasta_painel.", call. = FALSE)
  }

  pacotes <- c("DBI", "RSQLite", "shiny", "ggplot2", "DT")
  faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes)) {
    stop("Pacotes ausentes: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }

  env <- new.env(parent = globalenv())
  for (f in c("dados.R", "emissoes_dados.R", "emissoes_instalacao.R")) {
    arq <- file.path(pasta_painel, "R", f)
    if (!file.exists(arq)) stop("Arquivo ausente: ", arq, call. = FALSE)
    sys.source(arq, envir = env)
  }

  env$integrar_emissoes(pasta_painel)

  cadastro <- env$ler_cenarios(
    file.path(pasta_painel, "01_cadastros", "cenarios.csv")
  )

  if (!cenario_alvo %in% cadastro$cenario_id) {
    stop("Cenário não encontrado/ativo: ", cenario_alvo, call. = FALSE)
  }

  cadastro <- cadastro[cadastro$cenario_id == cenario_alvo, , drop = FALSE]

  cat("Emissões restritas ao cenário: ", cenario_alvo, "\n", sep = "")

  resumo <- env$preparar_emissoes(
    pasta_painel,
    cadastro,
    forcar_preparacao
  )

  print(resumo, row.names = FALSE)

  if (any(resumo$status == "Erro")) {
    stop("Emissões retornaram erro. Confira a coluna observacao.", call. = FALSE)
  }

  invisible(resumo)
})

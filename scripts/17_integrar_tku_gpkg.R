# ==============================================================================
# 17_integrar_tku_gpkg.R
# Publica tku.csv para SOMENTE um cenário.
# Usa compatibilidade isolada do pipeline GPKG.
# ==============================================================================

local({

  pasta_painel <- getOption(
    "pnl2050.pasta",
    "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  )

  cenario_alvo <- trimws(
    as.character(
      getOption("pnl2050.cenario_id", "")
    )
  )

  if (!nzchar(cenario_alvo)) {
    stop(
      "Cenário não informado em options(pnl2050.cenario_id=...).",
      call. = FALSE
    )
  }

  env <- new.env(parent = globalenv())

  arquivos <- c(
    "dados.R",
    "distancia_gpkg_compat.R",
    "distancia_gpkg.R"
  )

  for (f in arquivos) {

    arq <- file.path(
      pasta_painel,
      "R",
      f
    )

    if (!file.exists(arq)) {
      stop(
        "Arquivo necessário não encontrado: ",
        arq,
        call. = FALSE
      )
    }

    sys.source(
      arq,
      envir = env,
      chdir = FALSE
    )
  }

  cadastro <- env$ler_cenarios(
    file.path(
      pasta_painel,
      "01_cadastros",
      "cenarios.csv"
    )
  )

  if (!cenario_alvo %in% cadastro$cenario_id) {
    stop(
      "Cenário não encontrado/ativo: ",
      cenario_alvo,
      call. = FALSE
    )
  }

  cadastro <- cadastro[
    cadastro$cenario_id == cenario_alvo,
    ,
    drop = FALSE
  ]

  cat(
    "Integração TKU restrita ao cenário: ",
    cenario_alvo,
    "\n",
    sep = ""
  )

  resumo <- env$adotar_tku_gpkg(
    pasta_painel,
    cadastro
  )

  print(
    resumo,
    row.names = FALSE
  )

  if (
    nrow(resumo) &&
    any(resumo$status == "Erro")
  ) {
    stop(
      "O TKU não foi integrado. Leia a coluna observacao acima.",
      call. = FALSE
    )
  }

  arquivo_tku <- file.path(
    pasta_painel,
    "02_cenarios",
    cenario_alvo,
    "02_processados",
    "tku.csv"
  )

  if (!file.exists(arquivo_tku)) {
    stop(
      "tku.csv não foi criado: ",
      arquivo_tku,
      call. = FALSE
    )
  }

  cat(
    "\ntku.csv criado com sucesso:\n",
    arquivo_tku,
    "\n",
    sep = ""
  )

  invisible(resumo)
})

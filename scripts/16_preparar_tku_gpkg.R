# Pare o painel e execute este arquivo na pasta compartilhada.
# Prepara TKU, carregamento acumulado e comprimento médio ponderado dos links.
#
# v5 - compatível com o módulo DistMed atual do painel.
# Não altera R/distancia_dados.R.

local({
  pasta_painel <- getOption(
    "pnl2050.pasta",
    "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  )

  tamanho_lote <- 100000L

  if (!file.exists(file.path(pasta_painel, "app.R"))) {
    stop("Confira pasta_painel.", call. = FALSE)
  }

  pacotes <- c("DBI", "RSQLite", "sf")
  faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]

  if (length(faltam)) {
    install.packages(faltam, repos = "https://cloud.r-project.org")
  }

  if (any(!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE))) {
    stop("Confira a instalação de DBI, RSQLite e sf.", call. = FALSE)
  }

  # ---------------------------------------------------------------------------
  # Carregamentos necessários para a etapa 3.
  # IMPORTANTE: não carrega R/distancia_dados.R, pois o arquivo atual é DistMed.
  # ---------------------------------------------------------------------------

  for (f in c("dados.R", "ferrovias_rede.R", "carregamentos_dados.R")) {
    source(
      file.path(pasta_painel, "R", f),
      local = TRUE,
      encoding = "UTF-8"
    )
  }

  compat <- file.path(
    pasta_painel,
    "scripts",
    "_distancia_gpkg_compat.R"
  )

  if (!file.exists(compat)) {
    stop("Arquivo de compatibilidade ausente: ", compat, call. = FALSE)
  }

  source(compat, local = TRUE, encoding = "UTF-8")

  source(
    file.path(pasta_painel, "R", "distancia_gpkg.R"),
    local = TRUE,
    encoding = "UTF-8"
  )

  # ---------------------------------------------------------------------------
  # Cadastro de cenários
  # ---------------------------------------------------------------------------

  cadastro <- ler_cenarios(
    file.path(pasta_painel, "01_cadastros", "cenarios.csv")
  )

  if (!nrow(cadastro)) {
    stop("Não há cenários ativos.", call. = FALSE)
  }

  # Respeita o cenário selecionado pelo runner antes de resolver as fontes.
  selecionado <- getOption("pnl2050.cenario_id", "")
  if (is.null(selecionado) || identical(selecionado, "")) {
    selecionado <- Sys.getenv("PNL_CENARIO_ID", unset = "")
  }
  if (length(selecionado) != 1L || is.na(selecionado)) {
    stop("Informe um único pnl2050.cenario_id.", call. = FALSE)
  }
  selecionado <- trimws(as.character(selecionado))
  if (nzchar(selecionado)) {
    cadastro <- cadastro[
      !is.na(cadastro$cenario_id) &
        trimws(as.character(cadastro$cenario_id)) == selecionado,
      , drop = FALSE
    ]
    if (!nrow(cadastro)) {
      stop("Cenário não encontrado no cadastro ativo: ", selecionado,
           call. = FALSE)
    }
    message("TKU GPKG restrito ao cenário: ", selecionado)
  }

  # ---------------------------------------------------------------------------
  # Cadastro das fontes GPKG
  # Regra fixa do projeto: comprimento em km.
  # ---------------------------------------------------------------------------

  destino <- file.path(
    pasta_painel,
    "01_cadastros",
    "distancia_media_gpkg.csv"
  )

  modelo <- file.path(
    pasta_painel,
    "01_cadastros",
    "distancia_media_gpkg.modelo.csv"
  )

  if (!file.exists(destino)) {
    if (!file.exists(modelo) || !file.copy(modelo, destino)) {
      stop(
        "Não foi possível criar distancia_media_gpkg.csv a partir do modelo.",
        call. = FALSE
      )
    }
  }

  fontes <- distancia_csv(destino)

  obrigatorias <- c(
    "cenario_id",
    "arquivo",
    "camada",
    "ano",
    "campo_comprimento",
    "unidade_comprimento"
  )

  distancia_colunas(fontes, obrigatorias, "Fontes GPKG")

  for (nm in names(fontes)) {
    fontes[[nm]] <- as.character(fontes[[nm]])
    fontes[[nm]][is.na(fontes[[nm]])] <- ""
  }

  antes <- fontes

  # Tudo é km neste projeto.
  u <- tolower(trimws(fontes$unidade_comprimento))
  fontes$unidade_comprimento[u %in% c("", "auto")] <- "km"

  # Inclui cenários ativos ainda ausentes do cadastro.
  ids <- unique(trimws(as.character(cadastro$cenario_id)))
  ids <- ids[!is.na(ids) & nzchar(ids)]

  novos <- setdiff(ids, trimws(fontes$cenario_id))

  if (length(novos)) {
    adicionar <- lapply(novos, function(id) {
      o <- origem_carregamento(pasta_painel, id)

      linha <- as.list(rep("", ncol(fontes)))
      names(linha) <- names(fontes)

      linha$cenario_id <- id
      linha$arquivo <- as.character(o$arquivo)
      linha$camada <- as.character(o$camada)
      linha$ano <- "2050"
      linha$campo_comprimento <- "LENGTH"
      linha$unidade_comprimento <- "km"

      as.data.frame(linha, stringsAsFactors = FALSE, check.names = FALSE)
    })

    fontes <- rbind(
      fontes,
      do.call(rbind, adicionar)[, names(fontes), drop = FALSE]
    )
  }

  u <- tolower(trimws(fontes$unidade_comprimento))
  fontes$unidade_comprimento[u %in% c("", "auto")] <- "km"

  if (!identical(antes, fontes)) {
    pasta_backup <- file.path(
      pasta_painel,
      "04_exportacoes",
      "backup_cadastros",
      "distancia_media_gpkg"
    )

    dir.create(pasta_backup, recursive = TRUE, showWarnings = FALSE)

    backup <- file.path(
      pasta_backup,
      paste0(
        "distancia_media_gpkg_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".csv"
      )
    )

    if (!file.copy(destino, backup, overwrite = FALSE)) {
      stop("Não foi possível criar backup do cadastro.", call. = FALSE)
    }

    write.table(
      fontes,
      destino,
      sep = ";",
      row.names = FALSE,
      quote = TRUE,
      fileEncoding = "UTF-8",
      na = ""
    )

    message("distancia_media_gpkg.csv atualizado. Unidade padrão = km.")
    if (length(novos)) {
      message("Cenários incluídos: ", paste(novos, collapse = ", "))
    }
    message("Backup: ", backup)
  } else {
    message("distancia_media_gpkg.csv já está padronizado em km.")
  }

  # ---------------------------------------------------------------------------
  # Processamento normal da etapa 3
  # ---------------------------------------------------------------------------

  resumo <- preparar_distancia_gpkg(
    pasta_painel,
    cadastro,
    tamanho_lote
  )

  print(resumo, row.names = FALSE)

  message("Conferência salva em 03_comparacoes/resumo_distancia_gpkg_para_enviar.txt")
  message("Os resumos ficam em 02_cenarios/<id>/02_processados/distancia_media/gpkg.")
})

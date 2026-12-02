# ==============================================================================
# 28_preparar_portos_todos_cenarios.R
# Gera SOMENTE Portos para todos os cenários ativos do painel.
#
# Usa, para cada cenário, a mesma rotina oficial:
#   scripts/27_preparar_portos_cenario.R
#
# Não executa TKU, mapas de carregamento, emissões, distância, ferrovias ou custos.
# ==============================================================================

local({

  RAIZ_PAINEL <- getOption(
    "pnl2050.pasta",
    "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  )

  PARAR_NO_ERRO <- FALSE

  arquivo_cenarios <- file.path(
    RAIZ_PAINEL,
    "01_cadastros",
    "cenarios.csv"
  )

  script_portos <- file.path(
    RAIZ_PAINEL,
    "scripts",
    "27_preparar_portos_cenario.R"
  )

  if (!file.exists(arquivo_cenarios)) {
    stop("Cadastro de cenários não encontrado: ", arquivo_cenarios, call. = FALSE)
  }

  if (!file.exists(script_portos)) {
    stop("Script de Portos não encontrado: ", script_portos, call. = FALSE)
  }

  cadastro <- read.csv2(
    arquivo_cenarios,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )

  if (!"cenario_id" %in% names(cadastro)) {
    stop("cenarios.csv sem a coluna cenario_id.", call. = FALSE)
  }

  # Se houver a coluna ativo, processa apenas cenários ativos.
  if ("ativo" %in% names(cadastro)) {
    ativo <- toupper(trimws(as.character(cadastro$ativo))) %in% c("SIM", "TRUE", "1")
    cadastro <- cadastro[ativo, , drop = FALSE]
  }

  ids <- trimws(as.character(cadastro$cenario_id))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  ids <- unique(ids)

  # Base 13A primeiro, porque os demais cenários podem reaproveitar seu cadastro
  # de IDs/UF quando o nome do porto coincide.
  ids <- c(
    intersect("base_13a", ids),
    setdiff(ids, "base_13a")
  )

  if (!length(ids)) {
    stop("Nenhum cenário ativo encontrado em cenarios.csv.", call. = FALSE)
  }

  cat("\n============================================================\n")
  cat("PORTOS - PROCESSAMENTO DE TODOS OS CENÁRIOS ATIVOS\n")
  cat("============================================================\n")
  cat("Cenários: ", paste(ids, collapse = ", "), "\n\n", sep = "")

  resultado <- data.frame(
    ordem = seq_along(ids),
    cenario_id = ids,
    status = NA_character_,
    segundos = NA_real_,
    mensagem = NA_character_,
    stringsAsFactors = FALSE
  )

  old_option_pasta <- getOption("pnl2050.pasta")
  old_option_cenario <- getOption("pnl2050.cenario_id")
  old_env_cenario <- Sys.getenv("PNL_CENARIO_ID", unset = NA_character_)

  on.exit({
    options(pnl2050.pasta = old_option_pasta)
    options(pnl2050.cenario_id = old_option_cenario)
    if (is.na(old_env_cenario)) {
      Sys.unsetenv("PNL_CENARIO_ID")
    } else {
      Sys.setenv(PNL_CENARIO_ID = old_env_cenario)
    }
  }, add = TRUE)

  options(pnl2050.pasta = RAIZ_PAINEL)

  for (i in seq_along(ids)) {

    id <- ids[i]

    cat("\n============================================================\n")
    cat(sprintf("[%02d/%02d] PORTOS - %s\n", i, length(ids), id))
    cat("============================================================\n")

    pasta_cenario <- file.path(RAIZ_PAINEL, "02_cenarios", id)

    if (!dir.exists(pasta_cenario)) {
      resultado$status[i] <- "AUSENTE"
      resultado$segundos[i] <- 0
      resultado$mensagem[i] <- paste("Pasta do cenário não encontrada:", pasta_cenario)
      cat(resultado$mensagem[i], "\n")
      if (PARAR_NO_ERRO) break
      next
    }

    options(pnl2050.cenario_id = id)
    Sys.setenv(PNL_CENARIO_ID = id)

    inicio <- proc.time()[[3]]

    erro <- tryCatch({
      # Ambiente novo para impedir que objetos de um cenário contaminem o seguinte.
      env_execucao <- new.env(parent = globalenv())
      sys.source(script_portos, envir = env_execucao)
      NULL
    }, error = function(e) e)

    resultado$segundos[i] <- round(proc.time()[[3]] - inicio, 2)

    if (inherits(erro, "error")) {
      resultado$status[i] <- "ERRO"
      resultado$mensagem[i] <- conditionMessage(erro)
      cat("\nERRO: ", resultado$mensagem[i], "\n", sep = "")
      if (PARAR_NO_ERRO) break
    } else {
      resultado$status[i] <- "OK"
      resultado$mensagem[i] <- ""
      cat("\nOK - Portos gerados para ", id, "\n", sep = "")
    }
  }

  pasta_saida <- file.path(RAIZ_PAINEL, "03_comparacoes")
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

  arquivo_saida <- file.path(
    pasta_saida,
    "preparacao_portos_todos_cenarios.csv"
  )

  write.csv2(
    resultado,
    arquivo_saida,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )

  cat("\n============================================================\n")
  cat("RESUMO FINAL - PORTOS\n")
  cat("============================================================\n")
  print(resultado, row.names = FALSE)
  cat("\nResumo salvo em:\n", arquivo_saida, "\n", sep = "")

  if (any(resultado$status == "ERRO", na.rm = TRUE)) {
    stop(
      "Um ou mais cenários apresentaram erro. Confira preparacao_portos_todos_cenarios.csv.",
      call. = FALSE
    )
  }

  invisible(resultado)
})

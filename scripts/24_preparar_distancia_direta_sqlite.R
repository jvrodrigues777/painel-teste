# ==============================================================================
# 24_preparar_distancia_direta_sqlite.R
# Painel PNL2050
#
# Lê arquivos *DistMed*.sqlite3 exportados do VISUM.
# A tabela NETWORK já contém as distâncias médias:
#   - por produto: DISTMED_101, ..., DISTMED_604
#   - por grupo:   DISTMED_CGC, ..., DISTMED_OGSM
#
# Não recalcula distância a partir de links/TKU.
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"

# ------------------------------------------------------------------------------
# 1. Cadastro de produtos de carga
# ------------------------------------------------------------------------------

produto_grupo <- tibble::tribble(
  ~produto_id, ~grupo,
  101, "CGC", 102, "CGC", 103, "CGC", 104, "CGC", 105, "CGC",
  106, "CGC", 107, "CGC", 108, "CGC", 109, "CGC", 110, "CGC",
  111, "CGC", 112, "CGC", 113, "CGC", 114, "CGC", 115, "CGC",
  116, "CGC", 117, "CGC", 118, "CGC", 119, "CGC", 120, "CGC",
  121, "CGC", 122, "CGC",

  201, "CGNC", 202, "CGNC", 203, "CGNC", 204, "CGNC", 205, "CGNC",

  301, "GL", 302, "GL", 303, "GL", 304, "GL",

  401, "GSA", 402, "GSA", 403, "GSA",
  404, "GSA", 405, "GSA", 406, "GSA",

  501, "GSM",

  601, "OGSM", 602, "OGSM", 603, "OGSM", 604, "OGSM"
)

grupos_carga <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")

# Estes códigos aparecem no arquivo VISUM, mas não pertencem aos 42 produtos
# de carga usados atualmente no painel. São preservados na auditoria e
# excluídos do resultado principal até haver regra explícita para eles.
codigos_extras <- c(701L, 801L, 901L)

# ------------------------------------------------------------------------------
# 2. Funções
# ------------------------------------------------------------------------------

achar_sqlite_distmed <- function(pasta_cenario) {
  candidatos <- list.files(
    pasta_cenario,
    pattern = "DistMed.*\\.sqlite3$|distmed.*\\.sqlite3$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  # Não usar saídas processadas, auditorias, backups ou validações.
  candidatos <- candidatos[
    !grepl(
      "[/\\\\](02_processados|03_comparacoes|04_auditoria|backup|backups|_legado|validacao)[/\\\\]",
      candidatos,
      ignore.case = TRUE,
      perl = TRUE
    )
  ]

  if (!length(candidatos)) return(NA_character_)

  # Prioridade da estrutura atual do projeto:
  #   1) 04_distancia
  #   2) 01_brutos
  #   3) qualquer outro local válido do cenário
  prioridade <- ifelse(
    grepl("[/\\]04_distancia[/\\]", candidatos, ignore.case = TRUE),
    1L,
    ifelse(
      grepl("[/\\]01_brutos[/\\]", candidatos, ignore.case = TRUE),
      2L,
      3L
    )
  )

  menor_prioridade <- min(prioridade)
  candidatos_prioritarios <- candidatos[prioridade == menor_prioridade]

  if (length(candidatos_prioritarios) > 1L) {
    stop(
      "Mais de um arquivo DistMed candidato encontrado na mesma prioridade em ",
      pasta_cenario, ":\n",
      paste(candidatos_prioritarios, collapse = "\n"),
      call. = FALSE
    )
  }

  normalizePath(
    candidatos_prioritarios[1],
    winslash = "/",
    mustWork = TRUE
  )
}

ler_distmed_sqlite <- function(arquivo, cenario_id) {

  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = arquivo,
    flags = RSQLite::SQLITE_RO
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tabelas <- DBI::dbListTables(con)

  if (!all(c("NETWORK", "VERSION") %in% tabelas)) {
    stop("SQLite precisa conter as tabelas NETWORK e VERSION: ", arquivo, call. = FALSE)
  }

  versao <- DBI::dbReadTable(con, "VERSION")

  if (!"UNIT" %in% names(versao)) {
    stop("VERSION sem coluna UNIT: ", arquivo, call. = FALSE)
  }

  unidades <- unique(toupper(trimws(as.character(versao$UNIT))))
  unidades <- unidades[!is.na(unidades) & nzchar(unidades)]

  if (!identical(unidades, "KM")) {
    stop(
      "Unidade diferente de KM em ", arquivo,
      ". Encontrado: ", paste(unidades, collapse = ", "),
      call. = FALSE
    )
  }

  rede <- DBI::dbReadTable(con, "NETWORK")

  if (nrow(rede) != 1L) {
    stop(
      "Esperada exatamente 1 linha na tabela NETWORK; encontrado: ",
      nrow(rede), " em ", arquivo,
      call. = FALSE
    )
  }

  campos_dist <- grep("^DISTMED_", names(rede), value = TRUE)

  if (!length(campos_dist)) {
    stop("Nenhum campo DISTMED_ encontrado: ", arquivo, call. = FALSE)
  }

  bruto <- rede |>
    dplyr::select(dplyr::all_of(campos_dist)) |>
    tidyr::pivot_longer(
      cols = dplyr::everything(),
      names_to = "campo",
      values_to = "distancia_km"
    ) |>
    dplyr::mutate(
      chave = sub("^DISTMED_", "", campo),
      distancia_km = suppressWarnings(as.numeric(distancia_km))
    )

  if (any(!is.na(bruto$distancia_km) & bruto$distancia_km < 0)) {
    stop("Há distância média negativa no arquivo: ", arquivo, call. = FALSE)
  }

  # --------------------------------------------------------------------------
  # Grupos
  # --------------------------------------------------------------------------
  grupos <- bruto |>
    dplyr::filter(chave %in% grupos_carga) |>
    dplyr::transmute(
      cenario_id = cenario_id,
      nivel = "grupo",
      grupo = chave,
      produto_id = NA_integer_,
      distancia_km = distancia_km,
      campo = campo
    )

  faltam_grupos <- setdiff(grupos_carga, grupos$grupo)

  if (length(faltam_grupos)) {
    stop(
      "Faltam campos de grupo no SQLite: ",
      paste(faltam_grupos, collapse = ", "),
      call. = FALSE
    )
  }

  # --------------------------------------------------------------------------
  # Produtos de carga
  # --------------------------------------------------------------------------
  produtos_brutos <- bruto |>
    dplyr::filter(grepl("^[0-9]+$", chave)) |>
    dplyr::mutate(produto_id = as.integer(chave))

  produtos <- produtos_brutos |>
    dplyr::inner_join(produto_grupo, by = "produto_id") |>
    dplyr::transmute(
      cenario_id = cenario_id,
      nivel = "produto",
      grupo = grupo,
      produto_id = produto_id,
      distancia_km = distancia_km,
      campo = campo
    )

  faltam_produtos <- setdiff(produto_grupo$produto_id, produtos$produto_id)

  if (length(faltam_produtos)) {
    stop(
      "Faltam produtos de carga no SQLite: ",
      paste(faltam_produtos, collapse = ", "),
      call. = FALSE
    )
  }

  # --------------------------------------------------------------------------
  # Extras: 701 / 801 / 901
  # --------------------------------------------------------------------------
  extras <- produtos_brutos |>
    dplyr::filter(produto_id %in% codigos_extras) |>
    dplyr::transmute(
      cenario_id = cenario_id,
      produto_id = produto_id,
      distancia_km = distancia_km,
      campo = campo,
      observacao = "Código fora dos 42 produtos de carga; não incluído no painel"
    )

  # Qualquer outro DISTMED_ não reconhecido
  reconhecidos <- c(
    paste0("DISTMED_", grupos_carga),
    paste0("DISTMED_", produto_grupo$produto_id),
    paste0("DISTMED_", codigos_extras)
  )

  outros <- bruto |>
    dplyr::filter(!campo %in% reconhecidos)

  dados <- dplyr::bind_rows(grupos, produtos) |>
    dplyr::arrange(
      factor(nivel, levels = c("grupo", "produto")),
      grupo,
      produto_id
    )

  list(
    dados = dados,
    extras = extras,
    outros = outros,
    version = versao,
    arquivo = arquivo
  )
}

processar_cenario_distancia <- function(cenario_id) {

  pasta_cenario <- file.path(RAIZ, "02_cenarios", cenario_id)
  arquivo <- achar_sqlite_distmed(pasta_cenario)

  if (is.na(arquivo)) {
    return(data.frame(
      cenario_id = cenario_id,
      status = "Sem arquivo DistMed",
      grupos = NA_integer_,
      produtos = NA_integer_,
      observacao = "",
      stringsAsFactors = FALSE
    ))
  }

  message("Distância: ", cenario_id)
  message("  ", arquivo)

  r <- ler_distmed_sqlite(arquivo, cenario_id)

  pasta_saida <- file.path(
    RAIZ,
    "02_cenarios",
    cenario_id,
    "02_processados",
    "distancia_media"
  )
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)

  # Resultado longo, simples e portátil.
  readr::write_csv(
    r$dados,
    file.path(pasta_saida, "distancia_media.csv"),
    na = ""
  )

  saveRDS(
    list(
      criterio = "distmed_visum_direto_v1",
      cenario_id = cenario_id,
      dados = r$dados,
      fonte = normalizePath(r$arquivo, winslash = "/", mustWork = FALSE),
      unidade = "km",
      preparado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    ),
    file.path(pasta_saida, "resultado_distmed.rds"),
    version = 2
  )

  readr::write_csv(
    r$extras,
    file.path(pasta_saida, "auditoria_codigos_extras.csv"),
    na = ""
  )

  if (nrow(r$outros)) {
    readr::write_csv(
      r$outros,
      file.path(pasta_saida, "auditoria_campos_nao_reconhecidos.csv"),
      na = ""
    )
  }

  data.frame(
    cenario_id = cenario_id,
    status = "Preparado",
    grupos = sum(r$dados$nivel == "grupo"),
    produtos = sum(r$dados$nivel == "produto"),
    observacao = if (nrow(r$extras))
      paste("Extras preservados:", paste(r$extras$produto_id, collapse = ", "))
    else "",
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# 3. Processar todos os cenários cadastrados
# ------------------------------------------------------------------------------

arquivo_cenarios <- file.path(RAIZ, "01_cadastros", "cenarios.csv")

if (!file.exists(arquivo_cenarios)) {
  stop("Cadastro de cenários não encontrado: ", arquivo_cenarios, call. = FALSE)
}

cadastro <- read.csv2(
  arquivo_cenarios,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM"
)

if (!"cenario_id" %in% names(cadastro)) {
  stop("cenarios.csv sem a coluna cenario_id.", call. = FALSE)
}

ids <- unique(cadastro$cenario_id)
ids <- ids[!is.na(ids) & nzchar(ids)]

cenario_alvo <- Sys.getenv("PNL_CENARIO_ID", unset = "")
if (nzchar(cenario_alvo)) {
  if (!cenario_alvo %in% ids) {
    stop("Cenário não encontrado em 01_cadastros/cenarios.csv: ", cenario_alvo, call. = FALSE)
  }
  ids <- cenario_alvo
  message("Distância restrita ao cenário: ", cenario_alvo)
}

resultado <- dplyr::bind_rows(lapply(ids, function(id) {
  tryCatch(
    processar_cenario_distancia(id),
    error = function(e) data.frame(
      cenario_id = id,
      status = "Erro",
      grupos = NA_integer_,
      produtos = NA_integer_,
      observacao = conditionMessage(e),
      stringsAsFactors = FALSE
    )
  )
}))

dir.create(file.path(RAIZ, "03_comparacoes"), recursive = TRUE, showWarnings = FALSE)

readr::write_csv(
  resultado,
  file.path(RAIZ, "03_comparacoes", "preparacao_distancia_distmed.csv"),
  na = ""
)

cat("\n============================================================\n")
cat("DISTÂNCIA MÉDIA - RESULTADO DA PREPARAÇÃO\n")
cat("============================================================\n")
print(resultado, row.names = FALSE)

invisible(resultado)

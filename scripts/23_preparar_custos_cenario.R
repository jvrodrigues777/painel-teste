# ============================================================
# 01_processar_tku_custos.R
# Painel PNL 2050
#
# Objetivo:
# - Descobrir automaticamente os cenários cadastrados/ativos;
# - Ler, para cada cenário:
#     02_cenarios/<cenario_id>/01_brutos/03_carregamentos/links_export.sqlite3
# - Calcular TKU e custos usando a mesma lógica já validada;
# - NÃO alterar emissões;
# - NÃO alterar o Shiny durante a validação;
# - Gravar os novos resultados em uma área de validação por cenário.
#
# Quando os resultados forem conferidos, basta mudar:
#   PUBLICAR_NO_SHINY <- TRUE
#
# O script preserva os arquivos anteriores antes de publicar.
# ============================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
  library(readr)
})

# ============================================================
# 0) CONFIGURAÇÃO
# ============================================================

RAIZ <- getOption("pnl2050.pasta", "S:/CGIP/Atividades_modelo/11a_painel_PNL2050")
CENARIO_ALVO <- trimws(as.character(getOption("pnl2050.cenario_id", "")))
if (!nzchar(CENARIO_ALVO)) stop("Defina options(pnl2050.cenario_id = 'meta_teste1').", call. = FALSE)

# FALSE = modo seguro: gera em 02_processados/validacao_novo_pipeline/
# TRUE  = publica TKU no formato já esperado pelo Shiny e custos no padrão novo.
PUBLICAR_NO_SHINY <- TRUE

CHUNK_SIZE <- 50000L
TOL_AUDITORIA <- 1e-6

ARQ_CENARIOS <- file.path(RAIZ, "01_cadastros", "cenarios.csv")

if (!file.exists(ARQ_CENARIOS)) {
  stop("Cadastro de cenários não encontrado: ", ARQ_CENARIOS, call. = FALSE)
}

ler_csv2_char <- function(arq) {
  read.table(
    arq, header = TRUE, sep = ";", quote = "\"", comment.char = "",
    check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character",
    fileEncoding = "UTF-8-BOM", na.strings = c("NA", "NaN")
  )
}

cadastro <- ler_csv2_char(ARQ_CENARIOS)

necessarias <- c("cenario_id", "nome", "ativo")
faltam <- setdiff(necessarias, names(cadastro))
if (length(faltam)) {
  stop("cenarios.csv sem colunas: ", paste(faltam, collapse = ", "), call. = FALSE)
}

cadastro$ativo <- toupper(trimws(cadastro$ativo)) %in% c("SIM", "TRUE", "1")
cadastro <- cadastro[cadastro$ativo, , drop = FALSE]

if (!CENARIO_ALVO %in% cadastro$cenario_id) {
  stop("Cenário não encontrado/ativo: ", CENARIO_ALVO, call. = FALSE)
}
cadastro <- cadastro[cadastro$cenario_id == CENARIO_ALVO, , drop = FALSE]

if (!nrow(cadastro)) stop("Nenhum cenário ativo em cenarios.csv.", call. = FALSE)

cat("\nCustos restritos ao cenário: ", CENARIO_ALVO, "\n", sep = "")

ARQ_PRODUTOS <- file.path(RAIZ, "01_cadastros", "produtos_portuarios.csv")
if (!file.exists(ARQ_PRODUTOS)) stop("Cadastro de produtos não encontrado: ", ARQ_PRODUTOS, call. = FALSE)
produtos_cadastro <- ler_csv2_char(ARQ_PRODUTOS)
faltam_prod <- setdiff(c("produto_id", "produto", "perfil"), names(produtos_cadastro))
if (length(faltam_prod)) stop("produtos_portuarios.csv sem colunas: ", paste(faltam_prod, collapse = ", "), call. = FALSE)
produtos_cadastro$produto_id <- trimws(as.character(produtos_cadastro$produto_id))
produtos_cadastro$produto <- trimws(as.character(produtos_cadastro$produto))
produtos_cadastro$perfil <- trimws(as.character(produtos_cadastro$perfil))
if (anyDuplicated(produtos_cadastro$produto_id)) stop("produto_id duplicado em produtos_portuarios.csv.", call. = FALSE)

# ============================================================
# 1) PRODUTOS E GRUPOS
# ============================================================

produto_grupo <- tibble::tribble(
  ~produto, ~grupo,
  101, "CGC", 102, "CGC", 103, "CGC", 104, "CGC", 105, "CGC",
  106, "CGC", 107, "CGC", 108, "CGC", 109, "CGC", 110, "CGC",
  111, "CGC", 112, "CGC", 113, "CGC", 114, "CGC", 115, "CGC",
  116, "CGC", 117, "CGC", 118, "CGC", 119, "CGC", 120, "CGC",
  121, "CGC", 122, "CGC",
  201, "CGNC", 202, "CGNC", 203, "CGNC", 204, "CGNC", 205, "CGNC",
  301, "GL", 302, "GL", 303, "GL", 304, "GL",
  401, "GSA", 402, "GSA", 403, "GSA", 404, "GSA", 405, "GSA", 406, "GSA",
  501, "GSM",
  601, "OGSM", 602, "OGSM", 603, "OGSM", 604, "OGSM"
)

grupos <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")

produto_grupo$produto_id <- as.character(produto_grupo$produto)
j_prod <- match(produto_grupo$produto_id, produtos_cadastro$produto_id)
if (anyNA(j_prod)) stop("Produtos sem correspondência em produtos_portuarios.csv: ", paste(produto_grupo$produto_id[is.na(j_prod)], collapse = ", "), call. = FALSE)
produto_grupo$produto_nome <- produtos_cadastro$produto[j_prod]
produto_grupo$perfil_cadastro <- produtos_cadastro$perfil[j_prod]
if (any(produto_grupo$grupo != produto_grupo$perfil_cadastro)) {
  x <- produto_grupo[produto_grupo$grupo != produto_grupo$perfil_cadastro, c("produto_id", "produto_nome", "grupo", "perfil_cadastro")]
  stop("Há produto com grupo diferente entre o processador e produtos_portuarios.csv.\n", paste(capture.output(print(x, row.names = FALSE)), collapse = "\n"), call. = FALSE)
}

# Nomes de grupo mantidos no mesmo formato esperado pelo Shiny.
nomes_grupo <- c(
  CGC  = "Carga geral conteinerizável",
  CGNC = "Carga geral não conteinerizável",
  GL   = "Granéis líquidos",
  GSA  = "Granéis sólidos agrícolas",
  GSM  = "Granéis sólidos minerais",
  OGSM = "Outros granéis sólidos minerais"
)

# ============================================================
# 2) DIVISÃO MODAL
# ============================================================

# Mantém exatamente a regra já usada no script de custos validado.
classificar_modo <- function(gtype) {
  dplyr::case_when(
    gtype == 1 ~ "rodoviario",
    gtype %in% c(2, 13) ~ "ferroviario",
    gtype %in% c(4, 17) ~ "cabotagem",
    gtype %in% c(11, 15, 16, 18) ~ "navegacao_interior",
    TRUE ~ NA_character_
  )
}

rotulo_modo <- c(
  rodoviario = "Rodoviário",
  ferroviario = "Ferroviário",
  cabotagem = "Cabotagem",
  navegacao_interior = "Navegação interior"
)

# ============================================================
# 3) AUXILIARES
# ============================================================

qident <- function(con, x) as.character(DBI::dbQuoteIdentifier(con, x))

somar_resultados <- function(lista, chaves, valores) {
  if (!length(lista)) return(tibble::tibble())
  bind_rows(lista) |>
    group_by(across(all_of(chaves))) |>
    summarise(across(all_of(valores), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
}

assinatura_arquivo <- function(arq) {
  i <- file.info(arq)
  list(
    arquivo = normalizePath(arq, winslash = "/", mustWork = FALSE),
    tamanho = as.numeric(i$size),
    modificado = as.numeric(i$mtime),
    md5 = unname(tools::md5sum(arq))
  )
}

gravar_csv_seguro <- function(d, destino) {
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("pnl_", tmpdir = dirname(destino), fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  readr::write_csv(d, tmp, na = "")
  if (file.exists(destino)) {
    backup_dir <- file.path(dirname(destino), "_backup")
    dir.create(backup_dir, recursive = TRUE, showWarnings = FALSE)
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    file.copy(destino, file.path(backup_dir, paste0(stamp, "_", basename(destino))),
              overwrite = FALSE)
  }
  if (!file.copy(tmp, destino, overwrite = TRUE)) {
    stop("Não foi possível gravar: ", destino, call. = FALSE)
  }
}

gravar_rds_seguro <- function(obj, destino) {
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("pnl_", tmpdir = dirname(destino), fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(obj, tmp, compress = TRUE)
  readRDS(tmp)
  if (file.exists(destino)) {
    backup_dir <- file.path(dirname(destino), "_backup")
    dir.create(backup_dir, recursive = TRUE, showWarnings = FALSE)
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    file.copy(destino, file.path(backup_dir, paste0(stamp, "_", basename(destino))),
              overwrite = FALSE)
  }
  if (!file.copy(tmp, destino, overwrite = TRUE)) {
    stop("Não foi possível gravar: ", destino, call. = FALSE)
  }
}

# ============================================================
# 4) PROCESSAR UM CENÁRIO
# ============================================================

processar_cenario <- function(cenario_id, cenario_nome) {

  arquivo <- file.path(
    RAIZ, "02_cenarios", cenario_id,
    "01_brutos", "03_carregamentos", "links_export.sqlite3"
  )

  cat("\n============================================================\n")
  cat("CENÁRIO:", cenario_nome, "[", cenario_id, "]\n")
  cat("FONTE:", arquivo, "\n")
  cat("============================================================\n")

  if (!file.exists(arquivo)) {
    return(list(
      status = data.frame(
        cenario_id = cenario_id, cenario = cenario_nome,
        status = "Sem links_export.sqlite3",
        observacao = arquivo, stringsAsFactors = FALSE
      )
    ))
  }

  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = arquivo,
    flags = RSQLite::SQLITE_RO,
    bigint = "character"
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tabelas <- DBI::dbListTables(con)
  if (!"LINK" %in% toupper(tabelas)) stop(cenario_id, ": tabela LINK ausente.", call. = FALSE)
  tabela <- tabelas[match("LINK", toupper(tabelas))]

  campos <- DBI::dbListFields(con, tabela)

  campos_basicos <- c("NO", "FROMNODENO", "TONODENO", "GTYPE", "LENGTH")
  campos_grupo <- unlist(lapply(grupos, function(g)
    c(paste0("ALFA_", g), paste0("BETA_", g), paste0("T_", g))))
  campos_produto <- paste0("VOLPERS_TSYS(", produto_grupo$produto, ",AP)")

  obrigatorios <- c(campos_basicos, campos_grupo, campos_produto)
  faltantes <- setdiff(obrigatorios, campos)

  if (length(faltantes)) {
    stop(
      cenario_id, ": campos obrigatórios ausentes no links_export.sqlite3:\n- ",
      paste(faltantes, collapse = "\n- "), call. = FALSE
    )
  }

  # Confirma KM quando VERSION estiver disponível.
  if ("VERSION" %in% toupper(tabelas)) {
    tv <- tabelas[match("VERSION", toupper(tabelas))]
    cv <- DBI::dbListFields(con, tv)
    if ("UNIT" %in% toupper(cv)) {
      unit_col <- cv[match("UNIT", toupper(cv))]
      unidade <- unique(toupper(trimws(as.character(
        DBI::dbGetQuery(
          con,
          paste0("SELECT DISTINCT ", qident(con, unit_col), " FROM ", qident(con, tv))
        )[[1]]
      ))))
      unidade <- unidade[nzchar(unidade)]
      if (length(unidade) != 1L || unidade != "KM") {
        stop(cenario_id, ": VERSION.UNIT precisa indicar KM.", call. = FALSE)
      }
    }
  }

  sql <- paste0(
    "SELECT ",
    paste(vapply(obrigatorios, qident, character(1), con = con), collapse = ", "),
    " FROM ", qident(con, tabela)
  )

  rs <- DBI::dbSendQuery(con, sql)
  on.exit(if (DBI::dbIsValid(rs)) DBI::dbClearResult(rs), add = TRUE)

  lista_modo_grupo <- list()
  lista_produto <- list()
  lista_auditoria <- list()
  lista_parametros <- list()

  n_lidos <- 0L
  bloco <- 0L

  repeat {
    dados <- DBI::dbFetch(rs, n = CHUNK_SIZE)
    if (!nrow(dados)) break

    bloco <- bloco + 1L
    n_lidos <- n_lidos + nrow(dados)

    cat(
      "\r", cenario_id, " | bloco ", bloco,
      " | registros: ",
      format(n_lidos, big.mark = ".", decimal.mark = ",", scientific = FALSE),
      sep = ""
    )

    dados$GTYPE <- suppressWarnings(as.integer(dados$GTYPE))
    dados$LENGTH <- suppressWarnings(as.numeric(dados$LENGTH))

    if (any(!is.finite(dados$LENGTH) | dados$LENGTH < 0, na.rm = TRUE)) {
      stop(cenario_id, ": LENGTH inválido.", call. = FALSE)
    }

    dados$div_modal <- classificar_modo(dados$GTYPE)
    dados <- dados[!is.na(dados$div_modal), , drop = FALSE]
    if (!nrow(dados)) next

    # -----------------------------
    # Grupo
    # -----------------------------
    for (g in grupos) {
      ton <- suppressWarnings(as.numeric(dados[[paste0("T_", g)]]))
      alfa <- suppressWarnings(as.numeric(dados[[paste0("ALFA_", g)]]))
      beta <- suppressWarnings(as.numeric(dados[[paste0("BETA_", g)]]))

      ton[is.na(ton)] <- 0
      alfa[is.na(alfa)] <- 0
      beta[is.na(beta)] <- 0

      if (any(ton < 0 | alfa < 0 | beta < 0, na.rm = TRUE)) {
        stop(cenario_id, ": valor negativo em ", g, ".", call. = FALSE)
      }

      tmp <- tibble::tibble(
        div_modal = dados$div_modal,
        grupo = g,
        ton_link = ton,
        tku = ton * dados$LENGTH,
        custo = (alfa + beta * dados$LENGTH) * ton
      ) |>
        group_by(div_modal, grupo) |>
        summarise(
          ton_link = sum(ton_link, na.rm = TRUE),
          tku = sum(tku, na.rm = TRUE),
          custo = sum(custo, na.rm = TRUE),
          .groups = "drop"
        )

      lista_modo_grupo[[length(lista_modo_grupo) + 1L]] <- tmp
    }

    # -----------------------------
    # Produto
    # -----------------------------
    for (i in seq_len(nrow(produto_grupo))) {
      code <- produto_grupo$produto[i]
      g <- produto_grupo$grupo[i]
      nome_produto <- produto_grupo$produto_nome[i]
      col_prod <- paste0("VOLPERS_TSYS(", code, ",AP)")

      ton <- suppressWarnings(as.numeric(dados[[col_prod]]))
      alfa <- suppressWarnings(as.numeric(dados[[paste0("ALFA_", g)]]))
      beta <- suppressWarnings(as.numeric(dados[[paste0("BETA_", g)]]))

      ton[is.na(ton)] <- 0
      alfa[is.na(alfa)] <- 0
      beta[is.na(beta)] <- 0

      tmp <- tibble::tibble(
        div_modal = dados$div_modal,
        produto_id = as.character(code),
        produto = nome_produto,
        grupo = g,
        ton_link = ton,
        tku = ton * dados$LENGTH,
        custo = (alfa + beta * dados$LENGTH) * ton
      ) |>
        group_by(div_modal, produto_id, produto, grupo) |>
        summarise(
          ton_link = sum(ton_link, na.rm = TRUE),
          tku = sum(tku, na.rm = TRUE),
          custo = sum(custo, na.rm = TRUE),
          .groups = "drop"
        )

      lista_produto[[length(lista_produto) + 1L]] <- tmp
    }

    # -----------------------------
    # Auditoria grupo x produtos
    # -----------------------------
    for (g in grupos) {
      prods <- produto_grupo$produto[produto_grupo$grupo == g]
      cols_prod <- paste0("VOLPERS_TSYS(", prods, ",AP)")
      mat <- as.data.frame(dados[, cols_prod, drop = FALSE])
      mat[] <- lapply(mat, function(x) {
        x <- suppressWarnings(as.numeric(x))
        x[is.na(x)] <- 0
        x
      })

      soma_prod <- rowSums(mat, na.rm = TRUE)
      t_grupo <- suppressWarnings(as.numeric(dados[[paste0("T_", g)]]))
      t_grupo[is.na(t_grupo)] <- 0
      dif <- t_grupo - soma_prod

      lista_auditoria[[length(lista_auditoria) + 1L]] <- tibble::tibble(
        grupo = g,
        soma_T_grupo = sum(t_grupo, na.rm = TRUE),
        soma_produtos = sum(soma_prod, na.rm = TRUE),
        soma_diferenca = sum(dif, na.rm = TRUE),
        soma_abs_diferenca = sum(abs(dif), na.rm = TRUE),
        max_abs_diferenca = max(abs(dif), na.rm = TRUE),
        n_divergentes = sum(abs(dif) > TOL_AUDITORIA, na.rm = TRUE),
        n_linhas = length(dif)
      )
    }

    # -----------------------------
    # Auditoria ALFA/BETA
    # -----------------------------
    for (g in grupos) {
      alfa <- suppressWarnings(as.numeric(dados[[paste0("ALFA_", g)]]))
      beta <- suppressWarnings(as.numeric(dados[[paste0("BETA_", g)]]))

      param <- tibble::tibble(
        GTYPE = dados$GTYPE,
        div_modal = dados$div_modal,
        grupo = g,
        alfa = alfa,
        beta = beta
      ) |>
        group_by(GTYPE, div_modal, grupo) |>
        summarise(
          alfa_min = if (all(is.na(alfa))) NA_real_ else min(alfa, na.rm = TRUE),
          alfa_max = if (all(is.na(alfa))) NA_real_ else max(alfa, na.rm = TRUE),
          alfa_soma = sum(alfa, na.rm = TRUE),
          beta_min = if (all(is.na(beta))) NA_real_ else min(beta, na.rm = TRUE),
          beta_max = if (all(is.na(beta))) NA_real_ else max(beta, na.rm = TRUE),
          beta_soma = sum(beta, na.rm = TRUE),
          n_alfa = sum(is.finite(alfa)),
          n_beta = sum(is.finite(beta)),
          .groups = "drop"
        )

      lista_parametros[[length(lista_parametros) + 1L]] <- param
    }
  }

  cat("\n")
  DBI::dbClearResult(rs)

  if (!n_lidos) stop(cenario_id, ": tabela LINK vazia.", call. = FALSE)

  modo_grupo <- somar_resultados(
    lista_modo_grupo,
    c("div_modal", "grupo"),
    c("ton_link", "tku", "custo")
  ) |>
    mutate(
      cenario = cenario_nome,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_)
    ) |>
    select(cenario, cenario_id, everything())

  produto <- somar_resultados(
    lista_produto,
    c("div_modal", "produto_id", "produto", "grupo"),
    c("ton_link", "tku", "custo")
  ) |>
    mutate(
      cenario = cenario_nome,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_)
    ) |>
    select(cenario, cenario_id, everything())

  modo <- modo_grupo |>
    group_by(cenario, cenario_id, div_modal) |>
    summarise(
      ton_link = sum(ton_link, na.rm = TRUE),
      tku = sum(tku, na.rm = TRUE),
      custo = sum(custo, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_))

  grupo <- modo_grupo |>
    group_by(cenario, cenario_id, grupo) |>
    summarise(
      ton_link = sum(ton_link, na.rm = TRUE),
      tku = sum(tku, na.rm = TRUE),
      custo = sum(custo, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_))

  geral <- modo_grupo |>
    summarise(
      ton_link = sum(ton_link, na.rm = TRUE),
      tku = sum(tku, na.rm = TRUE),
      custo = sum(custo, na.rm = TRUE)
    ) |>
    mutate(
      cenario = cenario_nome,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_)
    ) |>
    select(cenario, cenario_id, everything())

  auditoria <- bind_rows(lista_auditoria) |>
    group_by(grupo) |>
    summarise(
      soma_T_grupo = sum(soma_T_grupo, na.rm = TRUE),
      soma_produtos = sum(soma_produtos, na.rm = TRUE),
      soma_diferenca = sum(soma_diferenca, na.rm = TRUE),
      soma_abs_diferenca = sum(soma_abs_diferenca, na.rm = TRUE),
      max_abs_diferenca = max(max_abs_diferenca, na.rm = TRUE),
      n_divergentes = sum(n_divergentes, na.rm = TRUE),
      n_linhas = sum(n_linhas, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      cenario = cenario_nome,
      cenario_id = cenario_id,
      diferenca_pct = ifelse(soma_T_grupo == 0, NA_real_, 100 * soma_diferenca / soma_T_grupo),
      perc_linhas_divergentes = ifelse(n_linhas == 0, NA_real_, 100 * n_divergentes / n_linhas)
    ) |>
    select(cenario, cenario_id, everything())

  parametros <- bind_rows(lista_parametros) |>
    group_by(GTYPE, div_modal, grupo) |>
    summarise(
      alfa_min = if (all(is.na(alfa_min))) NA_real_ else min(alfa_min, na.rm = TRUE),
      alfa_max = if (all(is.na(alfa_max))) NA_real_ else max(alfa_max, na.rm = TRUE),
      alfa_soma = sum(alfa_soma, na.rm = TRUE),
      beta_min = if (all(is.na(beta_min))) NA_real_ else min(beta_min, na.rm = TRUE),
      beta_max = if (all(is.na(beta_max))) NA_real_ else max(beta_max, na.rm = TRUE),
      beta_soma = sum(beta_soma, na.rm = TRUE),
      n_alfa = sum(n_alfa),
      n_beta = sum(n_beta),
      .groups = "drop"
    ) |>
    mutate(
      alfa_media = ifelse(n_alfa > 0, alfa_soma / n_alfa, NA_real_),
      beta_media = ifelse(n_beta > 0, beta_soma / n_beta, NA_real_),
      cenario = cenario_nome,
      cenario_id = cenario_id
    ) |>
    select(
      cenario, cenario_id, GTYPE, div_modal, grupo,
      alfa_min, alfa_max, alfa_media,
      beta_min, beta_max, beta_media,
      n_alfa, n_beta
    )

  # ==========================================================
  # 4.1) FORMATO TKU QUE O SHINY JÁ ESPERA
  # ==========================================================

  tku_geral <- tibble::tibble(
    nivel = "geral",
    modo = "",
    grupo_carga = "",
    nome_grupo = "",
    produto = "",
    tku = geral$tku
  )

  tku_modo <- modo |>
    transmute(
      nivel = "modo",
      modo = unname(rotulo_modo[div_modal]),
      grupo_carga = "",
      nome_grupo = "",
      produto = "",
      tku = tku
    )

  tku_grupo <- grupo |>
    transmute(
      nivel = "grupo",
      modo = "",
      grupo_carga = grupo,
      nome_grupo = unname(nomes_grupo[grupo]),
      produto = "",
      tku = tku
    )

  tku_produto <- produto |>
    group_by(produto_id, produto, grupo) |>
    summarise(tku = sum(tku, na.rm = TRUE), .groups = "drop") |>
    transmute(
      nivel = "produto",
      modo = "",
      grupo_carga = grupo,
      nome_grupo = unname(nomes_grupo[grupo]),
      produto = as.character(produto),
      tku = tku
    )

  tku_modo_grupo <- modo_grupo |>
    transmute(
      nivel = "modo_grupo",
      modo = unname(rotulo_modo[div_modal]),
      grupo_carga = grupo,
      nome_grupo = unname(nomes_grupo[grupo]),
      produto = "",
      tku = tku
    )

  tku_shiny <- bind_rows(
    tku_geral, tku_modo, tku_grupo, tku_produto, tku_modo_grupo
  )

  if (anyDuplicated(tku_shiny[c("nivel", "modo", "grupo_carga", "produto")])) {
    stop(cenario_id, ": TKU gerou categorias duplicadas.", call. = FALSE)
  }

  aud_tku <- tibble::tibble(
    n_links_arquivo = n_lidos,
    n_links_considerados = NA_real_,
    n_links_descartados = NA_real_,
    tku_total = geral$tku,
    soma_tku_produtos = sum(tku_produto$tku, na.rm = TRUE),
    soma_tku_grupos = sum(tku_grupo$tku, na.rm = TRUE)
  )

  fonte <- assinatura_arquivo(arquivo)

  list(
    status = data.frame(
      cenario_id = cenario_id,
      cenario = cenario_nome,
      status = "Processado",
      observacao = "",
      stringsAsFactors = FALSE
    ),
    fonte = fonte,
    tku_shiny = tku_shiny,
    auditoria_tku = aud_tku,
    custos = list(
      geral = geral,
      modo = modo,
      grupo = grupo,
      produto = produto,
      modo_grupo = modo_grupo,
      auditoria = auditoria,
      parametros = parametros
    )
  )
}

# ============================================================
# 5) PROCESSAR TODOS OS CENÁRIOS ATIVOS
# ============================================================

resultados <- list()
status <- list()

for (i in seq_len(nrow(cadastro))) {
  id <- cadastro$cenario_id[i]
  nome <- cadastro$nome[i]

  r <- tryCatch(
    processar_cenario(id, nome),
    error = function(e) list(
      status = data.frame(
        cenario_id = id, cenario = nome,
        status = "Erro", observacao = conditionMessage(e),
        stringsAsFactors = FALSE
      )
    )
  )

  status[[id]] <- r$status
  if (identical(r$status$status[1], "Processado")) resultados[[id]] <- r
}

status_df <- bind_rows(status)

# ============================================================
# 6) GRAVAR
# ============================================================

for (id in names(resultados)) {
  r <- resultados[[id]]

  if (PUBLICAR_NO_SHINY) {
    # TKU no caminho que o Shiny atual já espera.
    # Preservar explicitamente o legado antes da primeira publicação.
    destino_tku <- file.path(
      RAIZ, "02_cenarios", id, "02_processados", "tku.csv"
    )

    if (file.exists(destino_tku)) {
      pasta_legado <- file.path(RAIZ, "02_cenarios", id, "02_processados", "_legado_antes_links_export")
      dir.create(pasta_legado, recursive = TRUE, showWarnings = FALSE)
      destino_legado <- file.path(pasta_legado, "tku.csv")
      if (!file.exists(destino_legado)) file.copy(destino_tku, destino_legado, overwrite = FALSE)
    }

    pasta_custos <- file.path(
      RAIZ, "02_cenarios", id, "02_processados", "custos"
    )

    pasta_aud_tku <- file.path(
      RAIZ, "02_cenarios", id, "04_auditoria", "tku"
    )

    pasta_aud_custos <- file.path(
      RAIZ, "02_cenarios", id, "04_auditoria", "custos"
    )
  } else {
    # Área isolada: não interfere no painel atual.
    raiz_validacao <- file.path(
      RAIZ, "02_cenarios", id,
      "02_processados", "validacao_novo_pipeline"
    )

    destino_tku <- file.path(raiz_validacao, "tku", "tku.csv")
    pasta_custos <- file.path(raiz_validacao, "custos")
    pasta_aud_tku <- file.path(raiz_validacao, "auditoria_tku")
    pasta_aud_custos <- file.path(raiz_validacao, "auditoria_custos")
  }

  # TKU já foi calculado/publicado pelo pipeline GPKG (scripts 16/17).
  # Aqui preservamos esse arquivo e publicamos APENAS custos.
  if (!file.exists(destino_tku)) {
    stop("tku.csv do cenário não existe. Execute scripts 16/17 antes dos custos.", call. = FALSE)
  }

  gravar_rds_seguro(
    list(
      criterio = "pnl2050_custos_links_export_v1",
      cenario_id = id,
      fonte = r$fonte,
      preparado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      geral = r$custos$geral,
      modo = r$custos$modo,
      grupo = r$custos$grupo,
      produto = r$custos$produto,
      modo_grupo = r$custos$modo_grupo
    ),
    file.path(pasta_custos, "resultado.rds")
  )

  gravar_csv_seguro(r$custos$geral, file.path(pasta_custos, "01_custo_geral.csv"))
  gravar_csv_seguro(r$custos$modo, file.path(pasta_custos, "02_custo_modo.csv"))
  gravar_csv_seguro(r$custos$grupo, file.path(pasta_custos, "03_custo_grupo.csv"))
  gravar_csv_seguro(r$custos$produto, file.path(pasta_custos, "04_custo_produto.csv"))
  gravar_csv_seguro(r$custos$modo_grupo, file.path(pasta_custos, "05_custo_modo_grupo.csv"))

  gravar_csv_seguro(
    r$custos$auditoria,
    file.path(pasta_aud_custos, "auditoria_grupo_produtos.csv")
  )

  gravar_csv_seguro(
    r$custos$parametros,
    file.path(pasta_aud_custos, "parametros_alfa_beta.csv")
  )
}

# Resumo geral da execução
pasta_relatorio <- file.path(RAIZ, "03_comparacoes")
dir.create(pasta_relatorio, recursive = TRUE, showWarnings = FALSE)

readr::write_csv(
  status_df,
  file.path(pasta_relatorio, "preparacao_tku_custos_links_export.csv"),
  na = ""
)

cat("\n============================================================\n")
cat("PROCESSAMENTO DE CUSTOS CONCLUÍDO\n")
cat("============================================================\n")
print(status_df, row.names = FALSE)

cat("\nModo de execução:\n")
cat("PUBLICAÇÃO DE CUSTOS DO CENÁRIO SELECIONADO\n")

if (!PUBLICAR_NO_SHINY) {
  cat("\nOs novos arquivos ficaram em:\n")
  cat("02_cenarios/<cenario_id>/02_processados/validacao_novo_pipeline/\n")
  cat("\nDepois da conferência, mude PUBLICAR_NO_SHINY <- TRUE.\n")
}

cat("\nTKU preservado; este script publicou apenas os custos.\n")

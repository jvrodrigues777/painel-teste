# ============================================================
# 03_custos.R
# Painel PNL 2050
#
# Objetivo:
# - Ler custo.sqlite3 de cada cenário;
# - Calcular custo por grupo de carga e produto:
#       CUSTO = (ALFA + BETA * LENGTH) * TON
# - Calcular TKU = TON * LENGTH;
# - Consolidar por modo, grupo e produto;
# - Comparar Base 13A x Meta V01;
# - Auditar T_grupo x soma dos produtos do grupo;
# - Auditar parâmetros ALFA/BETA.
#
# Observação:
# O SQLite já possui uma linha por sentido do link.
# Portanto NÃO somamos T_ + R_T_ e NÃO usamos R_LENGTH.
# ============================================================

library(DBI)
library(RSQLite)
library(dplyr)
library(tidyr)
library(readr)
library(writexl)

# ============================================================
# 0) CAMINHOS
# ============================================================

raiz <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"

cenarios <- tibble::tribble(
  ~cenario,    ~cenario_id, ~arquivo,
  "Base 13A",  "base_13a",  file.path(
    raiz,
    "02_cenarios/base_13a/01_brutos/03_carregamentos/custo.sqlite3"
  ),
  "Meta V01",  "meta_v01",  file.path(
    raiz,
    "02_cenarios/meta_v01/01_brutos/03_carregamentos/custo.sqlite3"
  )
)

# Se a pasta da Meta tiver outro nome, altere SOMENTE a linha acima.

pasta_saida <- file.path(
  raiz,
  "03_processados",
  "03_custos"
)

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

# Tamanho do bloco lido do SQLite.
# Se faltar memória, reduza para 25000.
chunk_size <- 50000

# Tolerância usada na auditoria T_grupo x soma dos produtos.
tol_auditoria <- 1e-6


# ============================================================
# 1) PRODUTO -> GRUPO DE CARGA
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

  401, "GSA", 402, "GSA", 403, "GSA",
  404, "GSA", 405, "GSA", 406, "GSA",

  501, "GSM",

  601, "OGSM", 602, "OGSM", 603, "OGSM", 604, "OGSM"
)

grupos <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")


# ============================================================
# 2) DIVISÃO MODAL
# ============================================================

classificar_modo <- function(gtype) {
  dplyr::case_when(
    gtype == 1 ~ "rodoviario",
    gtype %in% c(2, 13) ~ "ferroviario",
    gtype %in% c(4, 17) ~ "cabotagem",
    gtype %in% c(11, 15, 16, 18) ~ "navegacao_interior",
    TRUE ~ NA_character_
  )
}


# ============================================================
# 3) FUNÇÕES AUXILIARES
# ============================================================

somar_resultados <- function(lista, chaves, valores) {

  if (length(lista) == 0) {
    return(tibble())
  }

  bind_rows(lista) |>
    group_by(across(all_of(chaves))) |>
    summarise(
      across(all_of(valores), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    )
}


comparar_cenarios <- function(df, chaves) {

  if (nrow(df) == 0) return(df)

  metricas <- intersect(
    c("ton_link", "tku", "custo"),
    names(df)
  )

  out <- df |>
    select(
      all_of(chaves),
      cenario_id,
      all_of(metricas)
    ) |>
    pivot_wider(
      names_from = cenario_id,
      values_from = all_of(metricas),
      values_fill = 0,
      names_glue = "{.value}_{cenario_id}"
    )

  # Garantir colunas, mesmo se algum cenário não tiver registro.
  for (m in metricas) {

    b <- paste0(m, "_base_13a")
    v <- paste0(m, "_meta_v01")

    if (!(b %in% names(out))) out[[b]] <- 0
    if (!(v %in% names(out))) out[[v]] <- 0

    out[[paste0(m, "_dif_abs")]] <- out[[v]] - out[[b]]

    out[[paste0(m, "_dif_pct")]] <- ifelse(
      out[[b]] == 0,
      NA_real_,
      (out[[v]] / out[[b]] - 1) * 100
    )
  }

  # Custo médio por TKU.
  out <- out |>
    mutate(
      custo_por_tku_base_13a = ifelse(
        tku_base_13a == 0, NA_real_,
        custo_base_13a / tku_base_13a
      ),
      custo_por_tku_meta_v01 = ifelse(
        tku_meta_v01 == 0, NA_real_,
        custo_meta_v01 / tku_meta_v01
      ),
      custo_por_tku_dif_abs =
        custo_por_tku_meta_v01 - custo_por_tku_base_13a,
      custo_por_tku_dif_pct = ifelse(
        is.na(custo_por_tku_base_13a) |
          custo_por_tku_base_13a == 0,
        NA_real_,
        (
          custo_por_tku_meta_v01 /
            custo_por_tku_base_13a - 1
        ) * 100
      )
    )

  out
}


# ============================================================
# 4) PROCESSAR UM CENÁRIO
# ============================================================

processar_cenario <- function(
    arquivo,
    cenario,
    cenario_id,
    chunk_size = 50000
) {

  cat("\n")
  cat("============================================================\n")
  cat("CENÁRIO:", cenario, "\n")
  cat("ARQUIVO:", arquivo, "\n")
  cat("============================================================\n")

  if (!file.exists(arquivo)) {
    stop(
      "Arquivo não encontrado para o cenário ",
      cenario,
      ":\n",
      arquivo
    )
  }

  con <- dbConnect(
    SQLite(),
    dbname = arquivo
  )

  if (!("LINK" %in% dbListTables(con))) {
    stop(
      "Tabela LINK não encontrada em: ",
      arquivo
    )
  }

  campos <- dbListFields(con, "LINK")

  # ----------------------------------------------------------
  # Campos obrigatórios
  # ----------------------------------------------------------

  campos_basicos <- c(
    "NO",
    "FROMNODENO",
    "TONODENO",
    "GTYPE",
    "LENGTH"
  )

  campos_grupo <- unlist(
    lapply(
      grupos,
      function(g) {
        c(
          paste0("ALFA_", g),
          paste0("BETA_", g),
          paste0("T_", g)
        )
      }
    )
  )

  campos_produto <- paste0(
    "VOLPERS_TSYS(",
    produto_grupo$produto,
    ",AP)"
  )

  obrigatorios <- c(
    campos_basicos,
    campos_grupo,
    campos_produto
  )

  faltantes <- setdiff(
    obrigatorios,
    campos
  )

  if (length(faltantes) > 0) {
    stop(
      "Campos obrigatórios ausentes em ",
      cenario,
      ":\n- ",
      paste(faltantes, collapse = "\n- ")
    )
  }

  # ----------------------------------------------------------
  # SQL: ler somente o que será utilizado
  # ----------------------------------------------------------

  quote_field <- function(x) {
    paste0(
      '"',
      gsub('"', '""', x),
      '"'
    )
  }

  campos_sql <- paste(
    vapply(
      obrigatorios,
      quote_field,
      character(1)
    ),
    collapse = ", "
  )

  sql <- paste0(
    "SELECT ",
    campos_sql,
    " FROM LINK"
  )

  rs <- dbSendQuery(
    con,
    sql
  )



  # ----------------------------------------------------------
  # Acumuladores
  # ----------------------------------------------------------

  lista_modo_grupo <- list()
  lista_produto <- list()
  lista_auditoria <- list()
  lista_parametros <- list()

  n_lidos <- 0L
  bloco <- 0L

  # ----------------------------------------------------------
  # Ler SQLite por blocos
  # ----------------------------------------------------------

  repeat {

    dados <- dbFetch(
      rs,
      n = chunk_size
    )

    if (nrow(dados) == 0) break

    bloco <- bloco + 1L
    n_lidos <- n_lidos + nrow(dados)

    cat(
      "\r",
      cenario,
      " | bloco ",
      bloco,
      " | registros processados: ",
      format(
        n_lidos,
        big.mark = ".",
        decimal.mark = ",",
        scientific = FALSE
      ),
      sep = ""
    )

    dados <- dados |>
      mutate(
        GTYPE = as.integer(GTYPE),
        LENGTH = as.numeric(LENGTH),
        div_modal = classificar_modo(GTYPE)
      ) |>
      filter(!is.na(div_modal))

    # --------------------------------------------------------
    # 4.1) CUSTO POR GRUPO
    # --------------------------------------------------------

    for (g in grupos) {

      ton <- as.numeric(
        dados[[paste0("T_", g)]]
      )

      alfa <- as.numeric(
        dados[[paste0("ALFA_", g)]]
      )

      beta <- as.numeric(
        dados[[paste0("BETA_", g)]]
      )

      ton[is.na(ton)] <- 0
      alfa[is.na(alfa)] <- 0
      beta[is.na(beta)] <- 0

      tmp <- tibble(
        div_modal = dados$div_modal,
        grupo = g,
        ton_link = ton,
        tku = ton * dados$LENGTH,
        custo = (
          alfa +
            beta * dados$LENGTH
        ) * ton
      ) |>
        group_by(
          div_modal,
          grupo
        ) |>
        summarise(
          ton_link = sum(
            ton_link,
            na.rm = TRUE
          ),
          tku = sum(
            tku,
            na.rm = TRUE
          ),
          custo = sum(
            custo,
            na.rm = TRUE
          ),
          .groups = "drop"
        )

      lista_modo_grupo[[
        length(lista_modo_grupo) + 1L
      ]] <- tmp
    }

    # --------------------------------------------------------
    # 4.2) CUSTO POR PRODUTO
    # --------------------------------------------------------

    for (i in seq_len(nrow(produto_grupo))) {

      code <- produto_grupo$produto[i]
      g <- produto_grupo$grupo[i]

      col_prod <- paste0(
        "VOLPERS_TSYS(",
        code,
        ",AP)"
      )

      ton <- as.numeric(
        dados[[col_prod]]
      )

      alfa <- as.numeric(
        dados[[paste0("ALFA_", g)]]
      )

      beta <- as.numeric(
        dados[[paste0("BETA_", g)]]
      )

      ton[is.na(ton)] <- 0
      alfa[is.na(alfa)] <- 0
      beta[is.na(beta)] <- 0

      tmp <- tibble(
        div_modal = dados$div_modal,
        produto = code,
        grupo = g,
        ton_link = ton,
        tku = ton * dados$LENGTH,
        custo = (
          alfa +
            beta * dados$LENGTH
        ) * ton
      ) |>
        group_by(
          div_modal,
          produto,
          grupo
        ) |>
        summarise(
          ton_link = sum(
            ton_link,
            na.rm = TRUE
          ),
          tku = sum(
            tku,
            na.rm = TRUE
          ),
          custo = sum(
            custo,
            na.rm = TRUE
          ),
          .groups = "drop"
        )

      lista_produto[[
        length(lista_produto) + 1L
      ]] <- tmp
    }

    # --------------------------------------------------------
    # 4.3) AUDITORIA:
    #      T_GRUPO x SOMA DOS PRODUTOS
    # --------------------------------------------------------

    for (g in grupos) {

      prods <- produto_grupo$produto[
        produto_grupo$grupo == g
      ]

      cols_prod <- paste0(
        "VOLPERS_TSYS(",
        prods,
        ",AP)"
      )

      mat <- as.data.frame(
        dados[, cols_prod, drop = FALSE]
      )

      mat[] <- lapply(
        mat,
        function(x) {
          x <- as.numeric(x)
          x[is.na(x)] <- 0
          x
        }
      )

      soma_prod <- rowSums(
        mat,
        na.rm = TRUE
      )

      t_grupo <- as.numeric(
        dados[[paste0("T_", g)]]
      )

      t_grupo[is.na(t_grupo)] <- 0

      dif <- t_grupo - soma_prod

      lista_auditoria[[
        length(lista_auditoria) + 1L
      ]] <- tibble(
        grupo = g,
        soma_T_grupo = sum(
          t_grupo,
          na.rm = TRUE
        ),
        soma_produtos = sum(
          soma_prod,
          na.rm = TRUE
        ),
        soma_diferenca = sum(
          dif,
          na.rm = TRUE
        ),
        soma_abs_diferenca = sum(
          abs(dif),
          na.rm = TRUE
        ),
        max_abs_diferenca = max(
          abs(dif),
          na.rm = TRUE
        ),
        n_divergentes = sum(
          abs(dif) > tol_auditoria,
          na.rm = TRUE
        ),
        n_linhas = length(dif)
      )
    }

    # --------------------------------------------------------
    # 4.4) AUDITORIA DOS PARÂMETROS ALFA/BETA
    # --------------------------------------------------------

    for (g in grupos) {

      alfa <- as.numeric(
        dados[[paste0("ALFA_", g)]]
      )

      beta <- as.numeric(
        dados[[paste0("BETA_", g)]]
      )

      param <- tibble(
        GTYPE = dados$GTYPE,
        div_modal = dados$div_modal,
        grupo = g,
        alfa = alfa,
        beta = beta
      ) |>
        group_by(
          GTYPE,
          div_modal,
          grupo
        ) |>
        summarise(
          alfa_min = min(
            alfa,
            na.rm = TRUE
          ),
          alfa_max = max(
            alfa,
            na.rm = TRUE
          ),
          alfa_soma = sum(
            alfa,
            na.rm = TRUE
          ),
          beta_min = min(
            beta,
            na.rm = TRUE
          ),
          beta_max = max(
            beta,
            na.rm = TRUE
          ),
          beta_soma = sum(
            beta,
            na.rm = TRUE
          ),
          n = n(),
          .groups = "drop"
        )

      lista_parametros[[
        length(lista_parametros) + 1L
      ]] <- param
    }
  }

  cat("\n")

  # Fechar explicitamente o resultado da consulta antes da conexão
  if (dbIsValid(rs)) {
    dbClearResult(rs)
  }

  # ==========================================================
  # 5) CONSOLIDAR CENÁRIO
  # ==========================================================

  modo_grupo <- somar_resultados(
    lista_modo_grupo,
    chaves = c(
      "div_modal",
      "grupo"
    ),
    valores = c(
      "ton_link",
      "tku",
      "custo"
    )
  ) |>
    mutate(
      cenario = cenario,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(
        tku == 0,
        NA_real_,
        custo / tku
      )
    ) |>
    select(
      cenario,
      cenario_id,
      everything()
    )

  produto <- somar_resultados(
    lista_produto,
    chaves = c(
      "div_modal",
      "produto",
      "grupo"
    ),
    valores = c(
      "ton_link",
      "tku",
      "custo"
    )
  ) |>
    mutate(
      cenario = cenario,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(
        tku == 0,
        NA_real_,
        custo / tku
      )
    ) |>
    select(
      cenario,
      cenario_id,
      everything()
    )

  # ----------------------------------------------------------
  # Por modo
  # ----------------------------------------------------------

  modo <- modo_grupo |>
    group_by(
      cenario,
      cenario_id,
      div_modal
    ) |>
    summarise(
      ton_link = sum(
        ton_link,
        na.rm = TRUE
      ),
      tku = sum(
        tku,
        na.rm = TRUE
      ),
      custo = sum(
        custo,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    mutate(
      custo_por_tku = ifelse(
        tku == 0,
        NA_real_,
        custo / tku
      )
    )

  # ----------------------------------------------------------
  # Por grupo
  # ----------------------------------------------------------

  grupo <- modo_grupo |>
    group_by(
      cenario,
      cenario_id,
      grupo
    ) |>
    summarise(
      ton_link = sum(
        ton_link,
        na.rm = TRUE
      ),
      tku = sum(
        tku,
        na.rm = TRUE
      ),
      custo = sum(
        custo,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    mutate(
      custo_por_tku = ifelse(
        tku == 0,
        NA_real_,
        custo / tku
      )
    )

  # ----------------------------------------------------------
  # Geral
  # ----------------------------------------------------------

  geral <- modo_grupo |>
    summarise(
      ton_link = sum(
        ton_link,
        na.rm = TRUE
      ),
      tku = sum(
        tku,
        na.rm = TRUE
      ),
      custo = sum(
        custo,
        na.rm = TRUE
      )
    ) |>
    mutate(
      cenario = cenario,
      cenario_id = cenario_id,
      custo_por_tku = ifelse(
        tku == 0,
        NA_real_,
        custo / tku
      )
    ) |>
    select(
      cenario,
      cenario_id,
      everything()
    )

  # ----------------------------------------------------------
  # Auditoria dos grupos
  # ----------------------------------------------------------

  auditoria <- bind_rows(
    lista_auditoria
  ) |>
    group_by(
      grupo
    ) |>
    summarise(
      soma_T_grupo = sum(
        soma_T_grupo,
        na.rm = TRUE
      ),
      soma_produtos = sum(
        soma_produtos,
        na.rm = TRUE
      ),
      soma_diferenca = sum(
        soma_diferenca,
        na.rm = TRUE
      ),
      soma_abs_diferenca = sum(
        soma_abs_diferenca,
        na.rm = TRUE
      ),
      max_abs_diferenca = max(
        max_abs_diferenca,
        na.rm = TRUE
      ),
      n_divergentes = sum(
        n_divergentes,
        na.rm = TRUE
      ),
      n_linhas = sum(
        n_linhas,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    mutate(
      cenario = cenario,
      cenario_id = cenario_id,
      diferenca_pct = ifelse(
        soma_T_grupo == 0,
        NA_real_,
        soma_diferenca /
          soma_T_grupo * 100
      ),
      perc_linhas_divergentes =
        n_divergentes /
          n_linhas * 100
    ) |>
    select(
      cenario,
      cenario_id,
      everything()
    )

  # ----------------------------------------------------------
  # Parâmetros
  # ----------------------------------------------------------

  parametros <- bind_rows(
    lista_parametros
  ) |>
    group_by(
      GTYPE,
      div_modal,
      grupo
    ) |>
    summarise(
      alfa_min = min(
        alfa_min,
        na.rm = TRUE
      ),
      alfa_max = max(
        alfa_max,
        na.rm = TRUE
      ),
      alfa_soma = sum(
        alfa_soma,
        na.rm = TRUE
      ),
      beta_min = min(
        beta_min,
        na.rm = TRUE
      ),
      beta_max = max(
        beta_max,
        na.rm = TRUE
      ),
      beta_soma = sum(
        beta_soma,
        na.rm = TRUE
      ),
      n = sum(
        n,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    mutate(
      alfa_media = alfa_soma / n,
      beta_media = beta_soma / n,
      cenario = cenario,
      cenario_id = cenario_id
    ) |>
    select(
      cenario,
      cenario_id,
      GTYPE,
      div_modal,
      grupo,
      alfa_min,
      alfa_max,
      alfa_media,
      beta_min,
      beta_max,
      beta_media,
      n
    )

  # Fechar conexão SQLite
  if (dbIsValid(con)) {
    dbDisconnect(con)
  }

  list(
    geral = geral,
    modo = modo,
    grupo = grupo,
    modo_grupo = modo_grupo,
    produto = produto,
    auditoria = auditoria,
    parametros = parametros
  )
}


# ============================================================
# 5) PROCESSAR TODOS OS CENÁRIOS
# ============================================================

resultados <- vector(
  "list",
  nrow(cenarios)
)

for (i in seq_len(nrow(cenarios))) {

  resultados[[i]] <- processar_cenario(
    arquivo = cenarios$arquivo[i],
    cenario = cenarios$cenario[i],
    cenario_id = cenarios$cenario_id[i],
    chunk_size = chunk_size
  )
}


# ============================================================
# 6) UNIR BASE + META
# ============================================================

geral <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "geral"
  )
)

modo <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "modo"
  )
)

grupo <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "grupo"
  )
)

modo_grupo <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "modo_grupo"
  )
)

produto <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "produto"
  )
)

auditoria <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "auditoria"
  )
)

parametros <- bind_rows(
  lapply(
    resultados,
    `[[`,
    "parametros"
  )
)


# ============================================================
# 7) COMPARAÇÕES BASE 13A x META V01
# ============================================================

comparacao_geral <- comparar_cenarios(
  geral,
  chaves = character(0)
)

comparacao_modo <- comparar_cenarios(
  modo,
  chaves = "div_modal"
)

comparacao_grupo <- comparar_cenarios(
  grupo,
  chaves = "grupo"
)

comparacao_produto <- comparar_cenarios(
  produto |>
    group_by(
      cenario_id,
      produto,
      grupo
    ) |>
    summarise(
      ton_link = sum(
        ton_link,
        na.rm = TRUE
      ),
      tku = sum(
        tku,
        na.rm = TRUE
      ),
      custo = sum(
        custo,
        na.rm = TRUE
      ),
      .groups = "drop"
    ),
  chaves = c(
    "produto",
    "grupo"
  )
)

comparacao_modo_grupo <- comparar_cenarios(
  modo_grupo,
  chaves = c(
    "div_modal",
    "grupo"
  )
)


# ============================================================
# 8) AUDITORIA ALFA/BETA BASE x META
# ============================================================

comparacao_parametros <- parametros |>
  select(
    cenario_id,
    GTYPE,
    div_modal,
    grupo,
    alfa_min,
    alfa_max,
    alfa_media,
    beta_min,
    beta_max,
    beta_media
  ) |>
  pivot_wider(
    names_from = cenario_id,
    values_from = c(
      alfa_min,
      alfa_max,
      alfa_media,
      beta_min,
      beta_max,
      beta_media
    ),
    names_glue = "{.value}_{cenario_id}"
  ) |>
  mutate(
    alfa_media_dif =
      alfa_media_meta_v01 -
      alfa_media_base_13a,
    beta_media_dif =
      beta_media_meta_v01 -
      beta_media_base_13a
  )


# ============================================================
# 9) SALVAR CSV
# ============================================================

write_csv(
  comparacao_geral,
  file.path(
    pasta_saida,
    "01_comparacao_custo_geral.csv"
  )
)

write_csv(
  comparacao_modo,
  file.path(
    pasta_saida,
    "02_comparacao_custo_modo.csv"
  )
)

write_csv(
  comparacao_grupo,
  file.path(
    pasta_saida,
    "03_comparacao_custo_grupo.csv"
  )
)

write_csv(
  comparacao_produto,
  file.path(
    pasta_saida,
    "04_comparacao_custo_produto.csv"
  )
)

write_csv(
  comparacao_modo_grupo,
  file.path(
    pasta_saida,
    "05_comparacao_custo_modo_grupo.csv"
  )
)

write_csv(
  auditoria,
  file.path(
    pasta_saida,
    "06_auditoria_custos.csv"
  )
)

write_csv(
  comparacao_parametros,
  file.path(
    pasta_saida,
    "07_parametros_alfa_beta.csv"
  )
)


# ============================================================
# 10) SALVAR EXCEL CONSOLIDADO
# ============================================================

write_xlsx(
  list(
    "Geral" = comparacao_geral,
    "Modo" = comparacao_modo,
    "Grupo" = comparacao_grupo,
    "Produto" = comparacao_produto,
    "Modo_Grupo" = comparacao_modo_grupo,
    "Auditoria" = auditoria,
    "ALFA_BETA" = comparacao_parametros
  ),
  file.path(
    pasta_saida,
    "comparacao_custos_BASE13A_META_V01.xlsx"
  )
)


# ============================================================
# 11) RESUMO NO CONSOLE
# ============================================================

cat("\n")
cat("============================================================\n")
cat("PROCESSAMENTO DE CUSTOS CONCLUÍDO\n")
cat("============================================================\n")

print(
  geral |>
    select(
      cenario,
      custo,
      tku,
      custo_por_tku
    )
)

cat("\nArquivos salvos em:\n")
cat(pasta_saida, "\n")

cat("\nAuditoria T_grupo x produtos:\n")

print(
  auditoria |>
    select(
      cenario,
      grupo,
      soma_diferenca,
      max_abs_diferenca,
      n_divergentes,
      perc_linhas_divergentes
    )
)

cat("\n")
cat("Observação:\n")
cat(
  "- ton_link representa tonelagem acumulada nos links da rede.\n"
)
cat(
  "- Não interpretar ton_link como tonelagem OD transportada.\n"
)
cat(
  "- Para comparação de eficiência logística no painel, prefira custo total e custo/TKU.\n"
)

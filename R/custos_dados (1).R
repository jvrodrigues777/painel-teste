# ============================================================
# custos_dados.R
# Painel PNL 2050
# Leitura dos resultados de custos por cenário.
# Não recalcula SQLite dentro do Shiny.
# ============================================================

custos_modos <- c(
  rodoviario = "Rodoviário",
  ferroviario = "Ferroviário",
  cabotagem = "Cabotagem",
  navegacao_interior = "Navegação Interior"
)

custos_grupos <- c(
  CGC = "Carga geral conteinerizável",
  CGNC = "Carga geral não conteinerizável",
  GL = "Granéis líquidos",
  GSA = "Granéis sólidos agrícolas",
  GSM = "Granéis sólidos minerais",
  OGSM = "Outros granéis sólidos minerais"
)

custos_numero <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  y
}

custos_caminho <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "02_processados", "custos", "resultado.rds")
}

custos_caminho_auditoria <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "04_auditoria", "custos", "auditoria_grupo_produtos.csv")
}

custos_caminho_parametros <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "04_auditoria", "custos", "parametros_alfa_beta.csv")
}

custos_ler_cenario <- function(pasta, id, cadastro) {
  arq <- custos_caminho(pasta, id)
  if (!file.exists(arq)) stop("Resultado de custos ainda não disponível: ", id, call. = FALSE)

  r <- readRDS(arq)
  obrig <- c("geral", "modo", "grupo", "produto", "modo_grupo")
  faltam <- setdiff(obrig, names(r))
  if (length(faltam)) stop(id, ": resultado.rds sem ", paste(faltam, collapse = ", "), call. = FALSE)

  nome <- cadastro$nome[match(id, cadastro$cenario_id)]
  if (!length(nome) || is.na(nome)) nome <- id

  preparar <- function(d) {
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    if (!"cenario_id" %in% names(d)) d$cenario_id <- id
    if (!"cenario" %in% names(d)) d$cenario <- nome
    d$cenario_id <- id
    d$cenario <- nome
    for (x in intersect(c("ton_link", "tku", "custo", "custo_por_tku"), names(d)))
      d[[x]] <- custos_numero(d[[x]])
    if (!"custo_por_tku" %in% names(d) && all(c("custo", "tku") %in% names(d)))
      d$custo_por_tku <- ifelse(d$tku > 0, d$custo / d$tku, NA_real_)
    d
  }

  out <- lapply(r[obrig], preparar)

  aud <- custos_caminho_auditoria(pasta, id)
  par <- custos_caminho_parametros(pasta, id)

  out$auditoria <- if (file.exists(aud)) {
    z <- read.csv(aud, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    z$cenario_id <- id; z$cenario <- nome; z
  } else data.frame()

  out$parametros <- if (file.exists(par)) {
    z <- read.csv(par, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    z$cenario_id <- id; z$cenario <- nome; z
  } else data.frame()

  out
}

custos_carregar <- function(pasta, ids, cadastro) {
  dados <- list()
  problemas <- character()

  for (id in ids) {
    r <- tryCatch(custos_ler_cenario(pasta, id, cadastro), error = function(e) e)
    if (inherits(r, "error")) problemas[id] <- conditionMessage(r) else dados[[id]] <- r
  }

  juntar <- function(nome) {
    x <- lapply(dados, `[[`, nome)
    x <- x[vapply(x, nrow, integer(1)) > 0]
    if (length(x)) do.call(rbind, x) else data.frame()
  }

  list(
    geral = juntar("geral"),
    modo = juntar("modo"),
    grupo = juntar("grupo"),
    produto = juntar("produto"),
    modo_grupo = juntar("modo_grupo"),
    auditoria = juntar("auditoria"),
    parametros = juntar("parametros"),
    problemas = problemas
  )
}

custos_comparar <- function(d, referencia, categoria = NULL) {
  if (!nrow(d)) return(d)

  if (is.null(categoria)) {
    d$categoria <- "Total"
  } else {
    d$categoria <- as.character(d[[categoria]])
  }

  ref <- d[d$cenario_id == referencia, c("categoria", "custo", "tku", "custo_por_tku"), drop = FALSE]
  if (anyDuplicated(ref$categoria)) {
    stop("A referência possui categoria duplicada na comparação de custos.", call. = FALSE)
  }

  j <- match(d$categoria, ref$categoria)
  d$custo_referencia <- ref$custo[j]
  d$tku_referencia <- ref$tku[j]
  d$custo_por_tku_referencia <- ref$custo_por_tku[j]

  d$diferenca_custo <- d$custo - d$custo_referencia
  d$variacao_custo_pct <- ifelse(
    is.finite(d$custo_referencia) & d$custo_referencia > 0,
    100 * d$diferenca_custo / d$custo_referencia,
    NA_real_
  )
  d$diferenca_custo_por_tku <- d$custo_por_tku - d$custo_por_tku_referencia
  d$variacao_custo_por_tku_pct <- ifelse(
    is.finite(d$custo_por_tku_referencia) & d$custo_por_tku_referencia > 0,
    100 * d$diferenca_custo_por_tku / d$custo_por_tku_referencia,
    NA_real_
  )
  d
}

custos_agrupar_produtos <- function(d) {
  if (!nrow(d)) return(d)
  chaves <- intersect(c("cenario", "cenario_id", "produto_id", "produto", "grupo"), names(d))
  aggregate(
    d[c("ton_link", "tku", "custo")],
    d[chaves],
    sum, na.rm = TRUE
  ) |>
    transform(custo_por_tku = ifelse(tku > 0, custo / tku, NA_real_))
}

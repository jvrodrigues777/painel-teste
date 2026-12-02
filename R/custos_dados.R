# ============================================================
# custos_dados.R
# Painel PNL 2050
# Lê resultados já processados por cenário.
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

caminho_custos_cenario <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "02_processados", "custos", "resultado.rds")
}

caminho_custos_auditoria <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "04_auditoria", "custos",
            "auditoria_grupo_produtos.csv")
}

caminho_custos_parametros <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "04_auditoria", "custos",
            "parametros_alfa_beta.csv")
}

ler_csv_custos <- function(caminho) {
  if (requireNamespace("data.table", quietly = TRUE)) {
    res <- tryCatch({
      d <- data.table::fread(
        file = caminho,
        sep = ",",
        encoding = "UTF-8",
        data.table = FALSE,
        showProgress = FALSE
      )
      if (ncol(d)) names(d)[1] <- sub("^\ufeff", "", names(d)[1])
      d
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
  }
  read.csv(caminho, check.names = FALSE, stringsAsFactors = FALSE,
           fileEncoding = "UTF-8-BOM")
}

ler_custos_cenario <- function(pasta, id, cadastro, detalhes = TRUE) {
  arq <- caminho_custos_cenario(pasta, id)
  if (!file.exists(arq)) {
    stop("Ainda sem resultado de custos", call. = FALSE)
  }

  r <- readRDS(arq)
  obrig <- c("geral", "modo", "grupo", "produto", "modo_grupo")
  faltam <- setdiff(obrig, names(r))
  if (length(faltam)) {
    stop("resultado.rds incompleto: ", paste(faltam, collapse = ", "),
         call. = FALSE)
  }

  nome <- cadastro$nome[match(id, cadastro$cenario_id)]
  if (!length(nome) || is.na(nome)) nome <- id

  preparar <- function(d) {
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    d$cenario_id <- id
    d$cenario <- nome

    for (campo in intersect(c("ton_link", "tku", "custo", "custo_por_tku"), names(d))) {
      d[[campo]] <- suppressWarnings(as.numeric(d[[campo]]))
    }

    if (!"custo_por_tku" %in% names(d) &&
        all(c("custo", "tku") %in% names(d))) {
      d$custo_por_tku <- ifelse(
        is.finite(d$tku) & d$tku > 0,
        d$custo / d$tku,
        NA_real_
      )
    }

    d
  }

  out <- lapply(r[obrig], preparar)

  aud <- caminho_custos_auditoria(pasta, id)
  par <- caminho_custos_parametros(pasta, id)

  out$auditoria <- if (isTRUE(detalhes) && file.exists(aud)) {
    z <- ler_csv_custos(aud)
    z$cenario_id <- id
    z$cenario <- nome
    z
  } else data.frame()

  out$parametros <- if (isTRUE(detalhes) && file.exists(par)) {
    z <- ler_csv_custos(par)
    z$cenario_id <- id
    z$cenario <- nome
    z
  } else data.frame()

  out
}

carregar_custos <- function(pasta, ids, cadastro, detalhes = TRUE) {
  resultados <- list()
  problemas <- character()

  for (id in ids) {
    x <- tryCatch(
      ler_custos_cenario(pasta, id, cadastro, detalhes = detalhes),
      error = function(e) e
    )

    if (inherits(x, "error")) {
      problemas[id] <- conditionMessage(x)
    } else {
      resultados[[id]] <- x
    }
  }

  juntar <- function(nome) {
    partes <- lapply(resultados, function(x) x[[nome]])
    partes <- partes[vapply(partes, nrow, integer(1)) > 0]
    if (!length(partes)) return(data.frame())
    out <- do.call(rbind, partes)
    rownames(out) <- NULL
    out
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

comparar_custos <- function(d, referencia, categoria = NULL) {
  if (!nrow(d)) return(d)

  if (is.null(categoria)) {
    d$categoria <- "Total"
  } else if (!identical(categoria, "categoria")) {
    d$categoria <- as.character(d[[categoria]])
  }

  ref <- d[d$cenario_id == referencia,
           c("categoria", "custo", "tku", "custo_por_tku"),
           drop = FALSE]

  if (!nrow(ref)) {
    d$custo_referencia <- NA_real_
    d$tku_referencia <- NA_real_
    d$custo_por_tku_referencia <- NA_real_
  } else {
    if (anyDuplicated(ref$categoria)) {
      if (requireNamespace("shiny", quietly = TRUE) && !is.null(shiny::getDefaultReactiveDomain())) {
        shiny::validate(shiny::need(FALSE, "Categoria duplicada na referência de custos."))
      }
      stop("Categoria duplicada na referência de custos.", call. = FALSE)
    }
    j <- match(d$categoria, ref$categoria)
    d$custo_referencia <- ref$custo[j]
    d$tku_referencia <- ref$tku[j]
    d$custo_por_tku_referencia <- ref$custo_por_tku[j]
  }

  d$diferenca_custo <- d$custo - d$custo_referencia
  d$variacao_custo_pct <- ifelse(
    is.finite(d$custo_referencia) & d$custo_referencia > 0,
    100 * d$diferenca_custo / d$custo_referencia,
    NA_real_
  )

  d$diferenca_custo_por_tku <-
    d$custo_por_tku - d$custo_por_tku_referencia

  d$variacao_custo_por_tku_pct <- ifelse(
    is.finite(d$custo_por_tku_referencia) &
      d$custo_por_tku_referencia > 0,
    100 * d$diferenca_custo_por_tku /
      d$custo_por_tku_referencia,
    NA_real_
  )

  d
}

agrupar_produtos_custos <- function(d) {
  if (!nrow(d)) return(d)

  chaves <- intersect(
    c("cenario", "cenario_id", "produto_id", "produto", "grupo"),
    names(d)
  )

  z <- aggregate(
    d[c("ton_link", "tku", "custo")],
    d[chaves],
    sum,
    na.rm = TRUE
  )

  z$custo_por_tku <- ifelse(
    is.finite(z$tku) & z$tku > 0,
    z$custo / z$tku,
    NA_real_
  )

  z
}

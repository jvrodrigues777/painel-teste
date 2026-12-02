# ==============================================================================
# distancia_gpkg_compat.R
# Compatibilidade APENAS para o pipeline legado de TKU por GPKG.
#
# IMPORTANTE:
# Este arquivo NÃO substitui R/distancia_dados.R atual, usado pela aba DistMed.
# Ele contém somente as funções auxiliares de que R/distancia_gpkg.R precisa.
# ==============================================================================

distancia_grupos <- c(
  CGC  = "Carga geral conteinerizável",
  CGNC = "Carga geral não conteinerizável",
  GL   = "Granéis líquidos",
  GSA  = "Granéis sólidos agrícolas",
  GSM  = "Granéis sólidos minerais",
  OGSM = "Outros granéis sólidos minerais"
)

distancia_csv <- function(arquivo) {
  read.table(
    arquivo,
    header = TRUE,
    sep = ";",
    quote = "\"",
    comment.char = "",
    colClasses = "character",
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM",
    stringsAsFactors = FALSE,
    na.strings = c("NA", "NaN")
  )
}

distancia_colunas <- function(d, campos, contexto) {
  faltam <- setdiff(campos, names(d))
  if (!is.data.frame(d) || length(faltam)) {
    stop(
      contexto, ": faltam ",
      paste(faltam, collapse = ", "),
      call. = FALSE
    )
  }
}

distancia_caminho_absoluto <- function(pasta, arquivo) {
  if (!grepl("^([A-Za-z]:[/\\\\]|/|\\\\\\\\)", arquivo)) {
    arquivo <- file.path(pasta, arquivo)
  }
  normalizePath(
    arquivo,
    winslash = "/",
    mustWork = FALSE
  )
}

distancia_info <- function(arq, hash = FALSE) {
  i <- file.info(arq)

  list(
    arquivo = normalizePath(
      arq,
      winslash = "/",
      mustWork = FALSE
    ),
    existe = file.exists(arq) && !isTRUE(i$isdir),
    bytes = as.numeric(i$size),
    modificado = as.numeric(i$mtime),
    md5 = if (hash && file.exists(arq)) {
      unname(tools::md5sum(arq))
    } else {
      NULL
    }
  )
}

distancia_calcular_linha <- function(
    tku,
    carregamento,
    pendentes_tku = 0,
    volumes_invalidos = 0,
    status_tku = "Completo"
) {

  ok_tku <-
    length(tku) == 1L &&
    is.finite(tku) &&
    tku >= 0 &&
    length(pendentes_tku) == 1L &&
    is.finite(pendentes_tku) &&
    pendentes_tku == 0 &&
    identical(status_tku, "Completo")

  ok_carga <-
    length(carregamento) == 1L &&
    is.finite(carregamento) &&
    carregamento >= 0 &&
    length(volumes_invalidos) == 1L &&
    is.finite(volumes_invalidos) &&
    volumes_invalidos == 0

  estado <- if (!ok_tku) {
    "TKU incompleto"
  } else if (!ok_carga) {
    "Carregamento incompleto"
  } else if (carregamento == 0 && tku > 0) {
    "TKU positivo com carregamento zero"
  } else if (carregamento == 0) {
    "Sem carregamento"
  } else {
    "Completo"
  }

  media <- if (estado == "Completo") {
    tku / carregamento
  } else {
    NA_real_
  }

  if (estado == "Completo" && !is.finite(media)) {
    media <- NA_real_
    estado <- "Quociente inválido"
  }

  data.frame(
    tku = if (ok_tku) tku else NA_real_,
    carregamento_links_t = if (ok_carga) carregamento else NA_real_,
    carregamento_conhecido_t = if (
      length(carregamento) == 1L &&
      is.finite(carregamento) &&
      carregamento >= 0
    ) {
      carregamento
    } else {
      NA_real_
    },
    distancia_km = media,
    pendentes_tku = pendentes_tku,
    volumes_invalidos = volumes_invalidos,
    status = estado
  )
}

distancia_gravar <- function(objeto, arquivo) {

  dir.create(
    dirname(arquivo),
    recursive = TRUE,
    showWarnings = FALSE
  )

  tmp <- tempfile(
    "distancia_",
    tmpdir = dirname(arquivo)
  )

  backup <- tempfile(
    "distancia_anterior_",
    tmpdir = dirname(arquivo)
  )

  on.exit(
    unlink(c(tmp, backup)),
    add = TRUE
  )

  saveRDS(
    objeto,
    tmp,
    version = 2
  )

  # Confere se o arquivo temporário é legível.
  readRDS(tmp)

  existe <- file.exists(arquivo)

  if (existe && !file.rename(arquivo, backup)) {
    stop(
      "Não foi possível substituir o resumo; feche o painel.",
      call. = FALSE
    )
  }

  if (!file.rename(tmp, arquivo)) {

    if (existe) {
      file.rename(backup, arquivo)
    }

    stop(
      "Falha ao publicar; resumo anterior preservado.",
      call. = FALSE
    )
  }

  invisible(arquivo)
}

distancia_ler_tku <- function(arquivo) {

  if (!file.exists(arquivo)) {
    stop(
      "TKU não encontrado: ",
      arquivo,
      call. = FALSE
    )
  }

  d <- read.table(
    arquivo,
    header = TRUE,
    sep = ",",
    quote = "\"",
    comment.char = "",
    colClasses = "character",
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM",
    na.strings = c("NA", "NaN", "")
  )

  distancia_colunas(
    d,
    c(
      "nivel",
      "modo",
      "grupo_carga",
      "produto",
      "tku"
    ),
    "Resultados TKU"
  )

  for (campo in c("modo", "grupo_carga", "produto")) {
    d[[campo]][is.na(d[[campo]])] <- ""
  }

  if (
    anyNA(d$nivel) ||
    any(!d$nivel %in% c(
      "geral",
      "grupo",
      "produto",
      "modo",
      "modo_grupo"
    )) ||
    anyDuplicated(
      d[c(
        "nivel",
        "modo",
        "grupo_carga",
        "produto"
      )]
    ) ||
    sum(d$nivel == "geral") != 1L
  ) {
    stop(
      "Categorias inválidas em tku.csv.",
      call. = FALSE
    )
  }

  d$tku <- suppressWarnings(
    as.numeric(d$tku)
  )

  d$tku[
    !is.finite(d$tku) |
      d$tku < 0
  ] <- NA_real_

  d
}

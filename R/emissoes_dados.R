# ==============================================================================
# EMISSÕES DE GEE - PNL2050
# Metodologia: TKU processado x fator fixo (gCO2e/TKU)
# Não depende do gee.sqlite3.
# ==============================================================================

emissoes_grupos <- c(
  CGC  = "Carga geral conteinerizável",
  CGNC = "Carga geral não conteinerizável",
  GL   = "Granéis líquidos",
  GSA  = "Granéis sólidos agrícolas",
  GSM  = "Granéis sólidos minerais",
  OGSM = "Outros granéis sólidos minerais"
)

# Cores da apresentação.
emissoes_cores <- c(
  "Rodoviário" = "#D37D0B",
  "Ferroviário" = "#008000",
  "Cabotagem" = "#4F81BD",
  "Hidrovias" = "#4F81BD"
)

# Fatores da metodologia aprovada na reunião.
# Unidade: gCO2e/TKU.
# "Carga geral" foi aplicada a CGC e CGNC;
# "Granéis sólidos minerais" foi aplicada a GSM e OGSM.
emissoes_fatores <- data.frame(
  modo = rep(c("Rodoviário", "Ferroviário", "Cabotagem", "Hidrovias"), each = 6L),
  grupo = rep(names(emissoes_grupos), times = 4L),
  fator_gco2e_tku = c(
    # Rodoviário
    52.0, 52.0, 54.6, 35.6, 56.6, 56.6,
    # Ferroviário
    21.5, 21.5, 7.9, 14.5, 10.4, 10.4,
    # Cabotagem
    9.1, 9.1, 4.8, 4.4, 4.4, 4.4,
    # Hidrovias
    7.6, 7.6, 4.7, 2.6, 2.7, 2.7
  ),
  stringsAsFactors = FALSE
)

emissoes_criterio <- "pnl2050_gee_v2_tku_fator_fixo_reuniao_20261013"

emissoes_caminho_tku <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "02_processados", "tku.csv")
}

emissoes_caminho_resultado <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "02_processados", "emissoes", "resultado.rds")
}

emissoes_assinatura <- function(arquivo, hash = FALSE) {
  i <- file.info(arquivo)
  existe <- file.exists(arquivo) & !is.na(i$isdir) & !i$isdir
  list(
    arquivo = normalizePath(arquivo, winslash = "/", mustWork = FALSE),
    existe = existe,
    tamanho = as.numeric(i$size),
    modificado = as.numeric(i$mtime),
    md5 = if (hash && existe) unname(tools::md5sum(arquivo)) else NULL
  )
}

emissoes_mesma_assinatura <- function(a, b, hash = FALSE) {
  campos <- c("arquivo", "existe", "tamanho", "modificado", if (hash) "md5")
  identical(a[campos], b[campos])
}

emissoes_soma <- function(x) {
  if (!length(x)) return(0)
  if (any(!is.finite(x))) return(NA_real_)
  s <- sum(x)
  if (is.finite(s)) s else NA_real_
}

emissoes_normalizar_modo <- function(x) {
  original <- trimws(as.character(x))
  z <- tolower(iconv(original, from = "", to = "ASCII//TRANSLIT"))
  out <- rep(NA_character_, length(z))

  out[z %in% c("rodoviario", "rodovia")] <- "Rodoviário"
  out[z %in% c("ferroviario", "ferrovia")] <- "Ferroviário"
  out[z %in% c("cabotagem")] <- "Cabotagem"
  out[z %in% c("navegacao interior", "hidrovias", "hidrovia", "hidroviario")] <- "Hidrovias"

  # Não é metodologicamente seguro converter categorias aquaviárias agregadas
  # porque Cabotagem e Hidrovias possuem fatores diferentes.
  agregado <- z %in% c("aquaviario", "hidroviario/maritimo", "hidroviario / maritimo")
  if (any(agregado, na.rm = TRUE)) {
    stop(
      "O tku.csv contém uma categoria aquaviária agregada ('",
      paste(unique(original[agregado]), collapse = "', '"),
      "'). Para a nova metodologia é necessário separar Cabotagem de Hidrovias.",
      call. = FALSE
    )
  }

  out
}

emissoes_ler_tku <- function(arquivo) {
  if (!file.exists(arquivo)) stop("TKU não encontrado: ", arquivo, call. = FALSE)

  d <- read.table(
    arquivo,
    header = TRUE,
    sep = ",",
    quote = "\"",
    comment.char = "",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = c("NA", "NaN", "")
  )

  exigidos <- c("nivel", "modo", "grupo_carga", "tku")
  faltam <- setdiff(exigidos, names(d))
  if (length(faltam)) {
    stop("tku.csv sem as colunas: ", paste(faltam, collapse = ", "), call. = FALSE)
  }

  # A nova metodologia precisa do TKU cruzado por modo e grupo.
  d <- d[d$nivel == "modo_grupo", exigidos, drop = FALSE]
  if (!nrow(d)) {
    stop("tku.csv não contém registros de nível 'modo_grupo'.", call. = FALSE)
  }

  d$tku <- suppressWarnings(as.numeric(d$tku))
  if (any(!is.finite(d$tku) | d$tku < 0)) {
    stop("Há TKU ausente, não numérico ou negativo no nível modo_grupo.", call. = FALSE)
  }

  d$modo_original <- d$modo
  d$modo <- emissoes_normalizar_modo(d$modo)

  if (any(is.na(d$modo))) {
    ruins <- unique(d$modo_original[is.na(d$modo)])
    stop(
      "Modos do tku.csv sem classificação para emissões: ",
      paste(ruins, collapse = ", "),
      ". Revise a preparação do TKU.",
      call. = FALSE
    )
  }

  d$grupo <- trimws(as.character(d$grupo_carga))
  ruins <- setdiff(unique(d$grupo), names(emissoes_grupos))
  if (length(ruins)) {
    stop("Grupos de carga não reconhecidos no tku.csv: ", paste(ruins, collapse = ", "), call. = FALSE)
  }

  # Soma defensiva caso o arquivo tenha mais de uma linha para o mesmo cruzamento.
  d <- aggregate(tku ~ modo + grupo, data = d, FUN = sum, na.rm = TRUE)

  # Grade completa: modo ausente no cenário representa TKU zero confirmado.
  grade <- expand.grid(
    modo = names(emissoes_cores),
    grupo = names(emissoes_grupos),
    stringsAsFactors = FALSE
  )
  d <- merge(grade, d, by = c("modo", "grupo"), all.x = TRUE, sort = FALSE)
  d$tku[is.na(d$tku)] <- 0

  d
}

emissoes_calcular_tku <- function(arquivo) {
  d <- emissoes_ler_tku(arquivo)
  d <- merge(
    d,
    emissoes_fatores,
    by = c("modo", "grupo"),
    all.x = TRUE,
    sort = FALSE
  )

  if (any(!is.finite(d$fator_gco2e_tku))) {
    stop("Há combinação modo/grupo sem fator de emissão cadastrado.", call. = FALSE)
  }

  # gCO2e/TKU x TKU = gCO2e; divide por 1e6 para obter tCO2e.
  d$emissao_tco2e <- d$tku * d$fator_gco2e_tku / 1e6

  # Mantemos os campos usados pela interface anterior para evitar quebrar
  # gráficos, tabelas e métricas já existentes.
  dados <- data.frame(
    modo = d$modo,
    grupo = d$grupo,
    n_links = NA_real_,
    tku_conhecido = d$tku,
    emissao_conhecida = d$emissao_tco2e,
    tku_coberto = d$tku,
    linhas_tku_pendente = 0,
    linhas_emissao_pendente = 0,
    carga_invalida = 0,
    comprimento_invalido = 0,
    fator_invalido = 0,
    fator_ausente = 0,
    fator_anomalo = 0,
    fator_gco2e_tku = d$fator_gco2e_tku,
    estouro_soma = FALSE,
    tku = d$tku,
    emissao_tco2e = d$emissao_tco2e,
    stringsAsFactors = FALSE
  )

  auditoria <- transform(
    dados,
    gtype = "agregado_tku",
    incluido = TRUE
  )

  # Colunas mais úteis primeiro.
  auditoria <- auditoria[, c(
    "gtype", "modo", "grupo", "fator_gco2e_tku", "tku",
    "emissao_tco2e", "incluido", "n_links",
    "linhas_tku_pendente", "linhas_emissao_pendente",
    "carga_invalida", "comprimento_invalido",
    "fator_invalido", "fator_ausente", "fator_anomalo"
  )]

  list(
    dados = dados,
    auditoria = auditoria,
    n_links = NA_real_,
    n_links_desconsiderados = NA_real_,
    n_total_divergente = 0,
    unidade_distancia = "km",
    unidade_fator = "gCO2e/TKU",
    unidade_emissao = "tCO2e",
    criterio = emissoes_criterio,
    metodologia = "Emissão = TKU x fator (gCO2e/TKU) / 1.000.000",
    fatores = emissoes_fatores
  )
}

emissoes_gravar_rds <- function(objeto, caminho) {
  dir.create(dirname(caminho), recursive = TRUE, showWarnings = FALSE)
  temporario <- tempfile("emissoes_", tmpdir = dirname(caminho), fileext = ".rds")
  anterior <- tempfile("emissoes_anterior_", tmpdir = dirname(caminho), fileext = ".rds")
  on.exit(unlink(c(temporario, anterior)), add = TRUE)

  saveRDS(objeto, temporario, version = 2)
  readRDS(temporario)

  existe <- file.exists(caminho)
  if (existe && !file.rename(caminho, anterior)) {
    stop("Não foi possível substituir resultado.rds; feche o painel e tente novamente.", call. = FALSE)
  }
  if (!file.rename(temporario, caminho)) {
    if (existe) file.rename(anterior, caminho)
    stop("Falha ao publicar as emissões; resultado anterior preservado.", call. = FALSE)
  }
  invisible(caminho)
}

preparar_emissoes <- function(pasta, cadastro, forcar = FALSE, ids = NULL) {
  if (is.null(ids)) ids <- cadastro$cenario_id
  ids <- intersect(ids, cadastro$cenario_id)

  relatorio <- lapply(ids, function(id) {
    message("Emissões: ", id)

    tryCatch({
      fonte <- emissoes_caminho_tku(pasta, id)
      if (!file.exists(fonte)) stop("Arquivo não encontrado: ", fonte, call. = FALSE)

      assinatura <- emissoes_assinatura(fonte, hash = TRUE)
      caminho <- emissoes_caminho_resultado(pasta, id)
      anterior <- if (file.exists(caminho)) tryCatch(readRDS(caminho), error = function(e) NULL) else NULL

      reutilizar <- !forcar &&
        is.list(anterior) &&
        identical(anterior$criterio, emissoes_criterio) &&
        identical(anterior$cenario_id, id) &&
        emissoes_mesma_assinatura(anterior$assinatura, assinatura, hash = TRUE)

      if (reutilizar) {
        r <- anterior
        estado <- "Reutilizado"
      } else {
        r <- emissoes_calcular_tku(fonte)
        r$assinatura <- assinatura
        r$cenario_id <- id
        r$fonte <- normalizePath(fonte, winslash = "/", mustWork = FALSE)
        r$preparado_em <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
        emissoes_gravar_rds(r, caminho)
        estado <- "Preparado"
      }

      pasta_auditoria <- dirname(caminho)
      write.csv2(
        r$auditoria,
        file.path(pasta_auditoria, "auditoria_modo_grupo.csv"),
        row.names = FALSE,
        fileEncoding = "UTF-8",
        na = ""
      )
      write.csv2(
        r$fatores,
        file.path(pasta_auditoria, "fatores_emissao_utilizados.csv"),
        row.names = FALSE,
        fileEncoding = "UTF-8",
        na = ""
      )

      data.frame(
        cenario_id = id,
        status = estado,
        cobertura = "Completa",
        emissao_tco2e = sum(r$dados$emissao_tco2e, na.rm = TRUE),
        tku = sum(r$dados$tku, na.rm = TRUE),
        observacao = "",
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      data.frame(
        cenario_id = id,
        status = "Erro",
        cobertura = "Indisponível",
        emissao_tco2e = NA_real_,
        tku = NA_real_,
        observacao = conditionMessage(e),
        stringsAsFactors = FALSE
      )
    })
  })

  d <- if (length(relatorio)) do.call(rbind, relatorio) else data.frame()
  dir.create(file.path(pasta, "03_comparacoes"), recursive = TRUE, showWarnings = FALSE)
  write.csv2(
    d,
    file.path(pasta, "03_comparacoes", "preparacao_emissoes.csv"),
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )
  d
}

emissoes_ler_resultados <- function(pasta, cadastro, ids) {
  dados <- list()
  auditoria <- list()
  estados <- list()

  validar_fontes <- isTRUE(getOption("pnl2050.validar_fontes_brutas", FALSE))

  for (id in cadastro$cenario_id[cadastro$cenario_id %in% ids]) {
    nome <- cadastro$nome[match(id, cadastro$cenario_id)]

    e <- tryCatch({
      caminho <- emissoes_caminho_resultado(pasta, id)
      if (!file.exists(caminho)) {
        stop("Emissões ainda não preparadas. Execute o script 14.", call. = FALSE)
      }

      r <- readRDS(caminho)

      if (!identical(r$criterio, emissoes_criterio) || !identical(r$cenario_id, id)) {
        stop("Metodologia de emissões mudou. Execute o script 14.", call. = FALSE)
      }

      # Na publicação/Docker confiamos no resultado preparado.
      # A conferência da fonte pode ser ativada no ambiente de preparação.
      if (validar_fontes) {
        fonte <- emissoes_caminho_tku(pasta, id)
        if (!file.exists(fonte)) stop("tku.csv usado na preparação não está disponível.", call. = FALSE)
        if (!emissoes_mesma_assinatura(r$assinatura, emissoes_assinatura(fonte))) {
          stop("tku.csv mudou desde a preparação. Execute o script 14.", call. = FALSE)
        }
      }

      campos <- c(
        "modo", "grupo", "emissao_tco2e", "tku",
        "emissao_conhecida", "tku_conhecido", "tku_coberto",
        "linhas_emissao_pendente", "linhas_tku_pendente"
      )
      if (!is.data.frame(r$dados) || !all(campos %in% names(r$dados)) ||
          !nrow(r$dados) || anyDuplicated(r$dados[c("modo", "grupo")])) {
        stop("Resultado de emissões inválido. Execute o script 14.", call. = FALSE)
      }

      if (nrow(r$dados) != length(emissoes_grupos) * length(emissoes_cores) ||
          !setequal(unique(r$dados$grupo), names(emissoes_grupos)) ||
          !setequal(unique(r$dados$modo), names(emissoes_cores))) {
        stop("Resultado sem todos os modos e grupos. Execute o script 14.", call. = FALSE)
      }

      r$dados$cenario_id <- id
      r$dados$cenario <- nome
      r$auditoria$cenario_id <- id
      r$auditoria$cenario <- nome

      dados[[id]] <- r$dados
      auditoria[[id]] <- r$auditoria

      data.frame(
        cenario_id = id,
        cenario = nome,
        status = "Disponível",
        preparado_em = r$preparado_em,
        links = NA_real_,
        links_desconsiderados = NA_real_,
        total_divergente = 0,
        observacao = "",
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      data.frame(
        cenario_id = id,
        cenario = nome,
        status = "Indisponível",
        preparado_em = "",
        links = NA_real_,
        links_desconsiderados = NA_real_,
        total_divergente = NA_real_,
        observacao = conditionMessage(e),
        stringsAsFactors = FALSE
      )
    })

    estados[[id]] <- e
  }

  juntar <- function(x) if (length(x)) do.call(rbind, x) else data.frame()
  list(
    dados = juntar(dados),
    auditoria = juntar(auditoria),
    estados = juntar(estados)
  )
}

emissoes_resumir <- function(dados, ids, cadastro, grupo = "Todos", modo = "Todos", por_modo = FALSE) {
  categorias <- if (por_modo) {
    if (modo == "Todos") names(emissoes_cores) else modo
  } else {
    "Total"
  }

  grupos <- if (grupo == "Todos") names(emissoes_grupos) else grupo
  if (!length(ids)) return(data.frame())

  do.call(rbind, lapply(ids, function(id) {
    do.call(rbind, lapply(categorias, function(cat) {
      z <- if (!nrow(dados)) {
        data.frame()
      } else {
        dados[
          dados$cenario_id == id &
            dados$grupo %in% grupos &
            (modo == "Todos" | dados$modo == modo) &
            (!por_modo | dados$modo == cat),
          ,
          drop = FALSE
        ]
      }

      presente <- nrow(z) > 0 && all(grupos %in% z$grupo)
      total <- if (presente) emissoes_soma(z$emissao_tco2e) else NA_real_
      k <- if (presente) emissoes_soma(z$tku) else NA_real_

      data.frame(
        cenario_id = id,
        cenario = cadastro$nome[match(id, cadastro$cenario_id)],
        categoria = cat,
        emissao_tco2e = total,
        emissao_conhecida = total,
        tku_conhecido = k,
        tku_coberto = k,
        cobertura_tku_pct = if (presente) 100 else NA_real_,
        linhas_tku_pendente = if (presente) 0 else NA_real_,
        linhas_emissao_pendente = if (presente) 0 else NA_real_,
        status = if (presente) "Completo" else "Indisponível",
        stringsAsFactors = FALSE
      )
    }))
  }))
}

emissoes_comparar <- function(d, referencia) {
  if (!nrow(d)) return(d)

  r <- d[d$cenario_id == referencia, c("categoria", "emissao_tco2e"), drop = FALSE]
  d$referencia_tco2e <- r$emissao_tco2e[match(d$categoria, r$categoria)]
  d$diferenca_tco2e <- d$emissao_tco2e - d$referencia_tco2e
  d$variacao_pct <- ifelse(
    is.finite(d$referencia_tco2e) & d$referencia_tco2e > 0,
    100 * d$diferenca_tco2e / d$referencia_tco2e,
    NA_real_
  )
  d$leitura <- ifelse(
    !is.finite(d$emissao_tco2e) | !is.finite(d$referencia_tco2e),
    "Sem comparação completa",
    ifelse(
      d$referencia_tco2e == 0 & d$emissao_tco2e > 0,
      "Emissão frente a referência zero",
      ifelse(
        d$diferenca_tco2e == 0,
        "Sem alteração",
        ifelse(d$diferenca_tco2e < 0, "Redução", "Aumento")
      )
    )
  )
  d
}

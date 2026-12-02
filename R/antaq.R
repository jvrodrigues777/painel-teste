# Referência observada independente das rodadas do modelo.
campos_antaq <- c("ano", "complexo_id", "complexo_nome", "municipio_id", "municipio", "uf", "perfil", "sentido", "tu")
campos_pontos_antaq <- c("complexo_id", "municipio_id", "perfil", "sentido", "no", "fromno", "tono", "porto_nome_previa", "fonte_associacao")

chave_antaq <- function(d, campos) {
  do.call(paste, c(unname(d[campos]), sep = "\r"))
}

carregar_antaq <- function(arquivo, arquivo_pontos, arquivo_auditoria, ano = 2023L) {
  vazio <- function(campos) as.data.frame(setNames(rep(list(character()), length(campos)), campos), stringsAsFactors = FALSE)
  r <- list(dados = vazio(campos_antaq), pontos = vazio(campos_pontos_antaq),
            auditoria = vazio(c("motivo", "linhas", "tu")), problemas = character())
  d <- tryCatch({
    if (!file.exists(arquivo)) stop("Arquivo observado ANTAQ ainda não disponível.", call. = FALSE)
    z <- ler_csv(arquivo)
    checar_colunas(z, campos_antaq, "ANTAQ")
    z <- z[campos_antaq]
    z$tu <- numero_seguro(z$tu, "ANTAQ")
    if (any(z$ano != as.character(ano))) stop("O ano do arquivo ANTAQ difere do ano configurado.", call. = FALSE)
    for (campo in c("complexo_id", "complexo_nome", "municipio_id", "municipio", "uf", "perfil", "sentido")) {
      if (any(!nzchar(trimws(texto(z[[campo]], ""))))) stop("ANTAQ: campo ", campo, " ausente.", call. = FALSE)
    }
    if (any(!z$perfil %in% c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM"))) stop("ANTAQ: perfil não comparável ou TOTAL no arquivo processado.", call. = FALSE)
    if (any(!z$sentido %in% c("Embarcando", "Desembarcando"))) stop("ANTAQ: sentido não comparável no arquivo processado.", call. = FALSE)
    if (anyDuplicated(z[c("complexo_id", "municipio_id", "perfil", "sentido")])) stop("ANTAQ: complexo/município/perfil/sentido duplicado.", call. = FALSE)
    z
  }, error = function(e) e)
  if (inherits(d, "error")) r$problemas <- c(r$problemas, conditionMessage(d)) else r$dados <- d

  pontos <- tryCatch({
    if (!file.exists(arquivo_pontos)) stop("Cadastro dos pontos de comparação ANTAQ ainda não disponível.", call. = FALSE)
    z <- ler_csv(arquivo_pontos, ";")
    checar_colunas(z, campos_pontos_antaq, "Pontos ANTAQ")
    z <- z[campos_pontos_antaq]
    for (campo in c("complexo_id", "municipio_id", "perfil", "sentido", "no", "fromno", "tono")) {
      if (any(!nzchar(trimws(texto(z[[campo]], ""))))) stop("Pontos ANTAQ: campo ", campo, " ausente.", call. = FALSE)
    }
    if (anyDuplicated(z[c("complexo_id", "municipio_id", "perfil", "sentido")])) stop("Pontos ANTAQ: associação de complexo duplicada.", call. = FALSE)
    if (anyDuplicated(z[c("no", "fromno", "tono", "perfil", "sentido")])) stop("Pontos ANTAQ: mesmo ponto associado a mais de um município.", call. = FALSE)
    z
  }, error = function(e) e)
  if (inherits(pontos, "error")) r$problemas <- c(r$problemas, conditionMessage(pontos)) else r$pontos <- pontos

  if (file.exists(arquivo_auditoria)) {
    a <- tryCatch({
      z <- ler_csv(arquivo_auditoria)
      checar_colunas(z, c("motivo", "linhas", "tu"), "Cobertura ANTAQ")
      z$tu <- numero_seguro(z$tu, "Cobertura ANTAQ")
      z$linhas <- numero_seguro(z$linhas, "Cobertura ANTAQ")
      z
    }, error = function(e) e)
    if (inherits(a, "error")) r$problemas <- c(r$problemas, conditionMessage(a)) else r$auditoria <- a
  }
  r
}

# -----------------------------------------------------------------------------
# CORREÇÃO 2026-10-21
# A comparação ANTAQ x modelo passa a ser feita no nível do COMPLEXO PORTUÁRIO,
# e não por um NO fixo. Isso evita perder volume quando o NO representativo muda
# entre cenários (ex.: São Luís/Itaqui GSM produto 501).
# -----------------------------------------------------------------------------
comparar_portos_antaq <- function(observados, pontos, modelo, ids, cadastro) {
  vazio <- observados[0, , drop = FALSE]
  if (!nrow(observados) || !length(ids)) return(vazio)

  obrig_modelo <- c("complexo_id", "complexo_nome", "perfil", "sentido", "cenario_id", "tu")
  faltam <- setdiff(obrig_modelo, names(modelo))
  if (length(faltam)) {
    stop(
      "Comparação ANTAQ: o modelo precisa estar associado aos complexos. Faltam: ",
      paste(faltam, collapse = ", "),
      call. = FALSE
    )
  }

  # Observado agregado no nível exibido pelo painel: complexo + perfil + sentido.
  obs_grupo <- aggregate(
    as.numeric(observados$tu),
    by = list(
      complexo_id = as.character(observados$complexo_id),
      complexo_nome = as.character(observados$complexo_nome),
      uf = as.character(observados$uf),
      perfil = as.character(observados$perfil),
      sentido = as.character(observados$sentido)
    ),
    FUN = sum, na.rm = TRUE
  )
  names(obs_grupo)[names(obs_grupo) == "x"] <- "observado"

  # Mantém ano e identificação legível para tabelas/hover.
  obs_grupo$ano <- if ("ano" %in% names(observados)) as.character(observados$ano[1]) else "2023"
  obs_grupo$municipio_id <- "AGREGADO_COMPLEXO"
  obs_grupo$municipio <- "Agregado do complexo"
  obs_grupo$tu <- obs_grupo$observado

  # Se houver produto filtrado, mantém o rótulo para detalhamento.
  if ("produto_id" %in% names(observados)) {
    ids_prod <- unique(as.character(observados$produto_id))
    ids_prod <- ids_prod[nzchar(ids_prod)]
    obs_grupo$produto_id <- if (length(ids_prod) == 1L) ids_prod else paste(ids_prod, collapse = ", ")
  }
  if ("produto" %in% names(observados)) {
    prods <- unique(as.character(observados$produto))
    prods <- prods[nzchar(prods)]
    obs_grupo$produto <- if (length(prods) == 1L) prods else "Produtos filtrados"
  }

  # Modelo já associado aos complexos: soma todos os NOs válidos do complexo.
  mod <- modelo[
    as.character(modelo$cenario_id) %in% ids &
      nzchar(trimws(as.character(modelo$complexo_id))),
    , drop = FALSE
  ]

  if (nrow(mod)) {
    mod_grupo <- aggregate(
      as.numeric(mod$tu),
      by = list(
        complexo_id = as.character(mod$complexo_id),
        perfil = as.character(mod$perfil),
        sentido = as.character(mod$sentido),
        cenario_id = as.character(mod$cenario_id)
      ),
      FUN = sum, na.rm = TRUE
    )
    names(mod_grupo)[names(mod_grupo) == "x"] <- "simulado"
  } else {
    mod_grupo <- data.frame(
      complexo_id = character(), perfil = character(), sentido = character(),
      cenario_id = character(), simulado = numeric(), stringsAsFactors = FALSE
    )
  }

  # Expande cada combinação observada para cada cenário escolhido.
  z <- obs_grupo[rep(seq_len(nrow(obs_grupo)), times = length(ids)), , drop = FALSE]
  z$cenario_id <- rep(ids, each = nrow(obs_grupo))

  chave_obs <- paste(z$complexo_id, z$perfil, z$sentido, z$cenario_id, sep = "\r")
  chave_mod <- if (nrow(mod_grupo)) paste(mod_grupo$complexo_id, mod_grupo$perfil, mod_grupo$sentido, mod_grupo$cenario_id, sep = "\r") else character()
  k <- match(chave_obs, chave_mod)

  z$simulado <- as.numeric(mod_grupo$simulado[k])
  z$diferenca <- z$simulado - z$observado
  z$variacao_pct <- NA_real_
  i <- is.finite(z$simulado) & z$observado > 0
  z$variacao_pct[i] <- 100 * z$diferenca[i] / z$observado[i]

  z$leitura <- ifelse(is.finite(z$simulado), "Comparável por complexo", "Complexo/perfil/sentido ausente na rodada")
  z$cenario <- cadastro$nome[match(z$cenario_id, cadastro$cenario_id)]
  z$ano_modelo <- if ("ano_matriz" %in% names(cadastro)) {
    texto(cadastro$ano_matriz[match(z$cenario_id, cadastro$cenario_id)], "Não informado")
  } else {
    rep("Não informado", nrow(z))
  }

  # Compatibilidade com tabelas antigas: deixa explícito que não há NO único.
  z$no <- "AGREGADO"
  z$fromno <- "AGREGADO"
  z$tono <- "AGREGADO"
  z$porto_nome_previa <- "Complexo agregado"

  # A cobertura comum agora é definida pela combinação do próprio complexo,
  # e não por um ponto fixo da rede.
  z$chave_observada <- paste(z$complexo_id, z$perfil, z$sentido, sep = "\r")
  z
}

resumir_portos_antaq <- function(d, ids, cadastro) {
  comuns <- if (nrow(d)) names(which(tapply(is.finite(d$simulado), d$chave_observada, all))) else character()
  z <- d[d$chave_observada %in% comuns, , drop = FALSE]
  observado <- z[!duplicated(z$chave_observada), , drop = FALSE]
  z$categoria <- z$complexo_nome
  observado$categoria <- observado$complexo_nome
  observado$cenario_id <- rep("antaq_observado", nrow(observado))
  valores <- rbind(somar_categorias(observado, "categoria", "observado"), somar_categorias(z, "categoria", "simulado"))
  paleta <- rbind(data.frame(cenario_id = "antaq_observado", nome = "ANTAQ 2023", cor = "#C58B2D"),
                 cadastro[c("cenario_id", "nome", "cor")])
  paleta$ano_matriz <- c("2023", texto(cadastro$ano_matriz, "Não informado"))
  grafico <- comparar_resultados(valores, c("antaq_observado", ids), "antaq_observado", paleta)
  tabela <- tabela_totais_complexos_antaq(d, z, ids, cadastro)
  list(grafico = grafico, cadastro = paleta, comum = z, observado = observado, tabela = tabela,
       n_comuns = length(comuns), n_total = length(unique(d$chave_observada)))
}

tabela_totais_complexos_antaq <- function(d, comum, ids, cadastro) {
  if (!nrow(d) || !length(ids)) {
    nomes <- c("Complexo", "UF", "Cenário", "Ano da matriz", "Ano ANTAQ", "ANTAQ total filtrado (t)", "ANTAQ comparável (t)",
      "Modelo comparável (t)", "Diferença (t)", "Diferença (%)", "Cobertura do observado (%)", "Pares comparáveis", "Pares observados", "Cobertura")
    return(as.data.frame(setNames(rep(list(character()), length(nomes)), nomes), stringsAsFactors = FALSE, check.names = FALSE))
  }

  idx_d_ref <- split(which(d$cenario_id == ids[1]), d$complexo_id[d$cenario_id == ids[1]])
  idx_c_ref <- split(which(comum$cenario_id == ids[1]), comum$complexo_id[comum$cenario_id == ids[1]])
  idx_c_all <- split(seq_len(nrow(comum)), paste(comum$complexo_id, comum$cenario_id, sep = "\r"))

  cids <- unique(d$complexo_id)
  n_out <- length(cids) * length(ids)
  col_complexo <- character(n_out); col_uf <- character(n_out); col_cen <- character(n_out)
  col_ano_mat <- character(n_out); col_obs_tot <- numeric(n_out); col_obs_com <- numeric(n_out)
  col_mod <- numeric(n_out); col_dif <- numeric(n_out); col_pct <- numeric(n_out)
  col_cob_pct <- numeric(n_out); col_pares_com <- integer(n_out); col_pares_obs <- integer(n_out)
  col_cob <- character(n_out)

  nomes_cen <- cadastro$nome[match(ids, cadastro$cenario_id)]
  anos_cen <- texto(cadastro$ano_matriz[match(ids, cadastro$cenario_id)], "Não informado")

  pos <- 0L
  for (cid in cids) {
    icomp <- idx_d_ref[[cid]]
    ipar <- idx_c_ref[[cid]]
    obs_tot <- sum(d$observado[icomp])
    obs_com <- if (length(ipar)) sum(comum$observado[ipar]) else NA_real_
    uf_str <- paste(sort(unique(d$uf[icomp])), collapse = ", ")
    comp_nome <- d$complexo_nome[icomp[1]]
    cob_pct <- if (obs_tot > 0) round(100 * sum(comum$observado[ipar]) / obs_tot, 2) else NA_real_
    cob_txt <- if (!length(ipar)) "Sem cobertura comum" else if (length(ipar) < length(icomp)) "Parcial" else "Todos os pares observados"

    for (j in seq_along(ids)) {
      pos <- pos + 1L
      imod <- idx_c_all[[paste(cid, ids[j], sep = "\r")]]
      valor <- if (length(imod)) sum(comum$simulado[imod]) else NA_real_
      dif <- valor - obs_com
      pct <- if (is.finite(obs_com) && obs_com > 0) 100 * dif / obs_com else NA_real_

      col_complexo[pos] <- comp_nome
      col_uf[pos] <- uf_str
      col_cen[pos] <- nomes_cen[j]
      col_ano_mat[pos] <- anos_cen[j]
      col_obs_tot[pos] <- round(obs_tot, 2)
      col_obs_com[pos] <- round(obs_com, 2)
      col_mod[pos] <- round(valor, 2)
      col_dif[pos] <- round(dif, 2)
      col_pct[pos] <- round(pct, 2)
      col_cob_pct[pos] <- cob_pct
      col_pares_com[pos] <- length(ipar)
      col_pares_obs[pos] <- length(icomp)
      col_cob[pos] <- cob_txt
    }
  }

  data.frame(
    Complexo = col_complexo, UF = col_uf, Cenário = col_cen,
    `Ano da matriz` = col_ano_mat, `Ano ANTAQ` = rep("2023", n_out),
    `ANTAQ total filtrado (t)` = col_obs_tot, `ANTAQ comparável (t)` = col_obs_com,
    `Modelo comparável (t)` = col_mod, `Diferença (t)` = col_dif, `Diferença (%)` = col_pct,
    `Cobertura do observado (%)` = col_cob_pct, `Pares comparáveis` = col_pares_com,
    `Pares observados` = col_pares_obs, Cobertura = col_cob,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

tabela_portos_antaq <- function(d) {
  data.frame(Complexo = d$complexo_nome, Município = d$municipio, UF = d$uf,
    Perfil = d$perfil, Produto = if ("produto" %in% names(d)) d$produto else rep("Todos (total por grupo)", nrow(d)),
    Sentido = d$sentido, Cenário = d$cenario, `Ano da matriz` = d$ano_modelo,
    `Ano ANTAQ` = d$ano, `ANTAQ (t)` = round(d$observado, 2), `Modelo (t)` = round(d$simulado, 2),
    `Modelo menos ANTAQ (t)` = round(d$diferenca, 2), `Diferença (%)` = round(d$variacao_pct, 2),
    Correspondência = d$leitura, `Porto na prévia` = d$porto_nome_previa,
    NO = d$no, FROMNODENO = d$fromno, TONODENO = d$tono, check.names = FALSE)
}

pastas_cenario <- c("01_brutos/01_matrizes", "01_brutos/02_rede",
  "01_brutos/03_carregamentos", "01_brutos/04_empreendimentos",
  "02_processados/matrizes", "02_processados/rede", "02_processados/emissoes",
  "02_processados/distancia_media", "02_processados/custos",
  "03_mapas/producao", "03_mapas/atracao", "03_mapas/carregamento",
  "03_mapas/diferencas", "04_auditoria")

criar_estrutura_cenario <- function(id, pasta) {
  if (length(id) != 1L || !grepl("^[a-z0-9][a-z0-9_]*$", id)) stop("ID de cenário inválido.", call. = FALSE)
  for (subpasta in pastas_cenario) dir.create(file.path(pasta, id, subpasta), recursive = TRUE, showWarnings = FALSE)
  invisible(file.path(pasta, id))
}

escrever_csv <- function(d, arquivo, sobrescrever = FALSE) {
  if (file.exists(arquivo) && !sobrescrever) stop("Já existe: ", arquivo, ". Use sobrescrever = TRUE apenas para atualizar a mesma rodada.", call. = FALSE)
  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = "pnl_", tmpdir = dirname(arquivo), fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  write.table(d, tmp, sep = ",", row.names = FALSE, quote = TRUE, na = "NA", fileEncoding = "UTF-8")
  if (!file.copy(tmp, arquivo, overwrite = sobrescrever)) stop("Não foi possível gravar ", arquivo, call. = FALSE)
  invisible(arquivo)
}

# Migração dos arquivos do painel fornecido. Não recalcula a alocação.
# O vínculo V1 -> meta_v01 é explícito e pode ser alterado nesta chamada.
importar_previa <- function(pasta_origem, pasta_destino,
                           ids = c(base_13a = "Base 13A", meta_v01 = "V1"),
                           sobrescrever = FALSE, pasta_origem_tku = pasta_origem) {
  if (is.null(names(ids)) || length(ids) != 2L || anyDuplicated(names(ids))) stop("Informe dois IDs distintos e suas colunas de origem.", call. = FALSE)
  alternativas <- list(geral = c("tku_geral.csv", "04_comparacao_tku_geral.csv"),
    modo = c("tku_modo.csv", "03_comparacao_tku_modo.csv"),
    grupo = c("tku_grupo.csv", "02_comparacao_tku_grupo.csv"),
    produto = c("tku_produto.csv", "01_comparacao_tku_produto.csv"),
    modo_grupo = c("tku_modo_grupo.csv", "05_comparacao_tku_modo_grupo.csv"))
  origem_tku <- lapply(alternativas, function(opcoes) {
    encontrados <- file.path(pasta_origem_tku, opcoes)
    encontrados <- encontrados[file.exists(encontrados)]
    if (!length(encontrados)) stop("Não encontrado: ", paste(opcoes, collapse = " ou "), call. = FALSE)
    ler_csv(encontrados[1])
  })
  portos <- if (file.exists(file.path(pasta_origem, "portos.csv"))) ler_csv(file.path(pasta_origem, "portos.csv")) else NULL
  cadastro <- if (file.exists(file.path(pasta_origem, "cadastro_portos_uf.csv"))) ler_csv(file.path(pasta_origem, "cadastro_portos_uf.csv")) else NULL
  ferro <- if (file.exists(file.path(pasta_origem, "ferrovias.csv"))) ler_csv(file.path(pasta_origem, "ferrovias.csv")) else NULL
  pend <- if (file.exists(file.path(pasta_origem, "ferrovias_pendencias.csv"))) ler_csv(file.path(pasta_origem, "ferrovias_pendencias.csv")) else NULL
  arq_aud <- c(file.path(pasta_origem_tku, "tku_auditoria.csv"), file.path(pasta_origem_tku, "06_auditoria_tku.csv"))
  arq_aud <- arq_aud[file.exists(arq_aud)]
  aud <- if (length(arq_aud)) ler_csv(arq_aud[1]) else NULL
  col <- function(d, campo, padrao = "") if (campo %in% names(d)) texto(d[[campo]], padrao) else rep(padrao, nrow(d))
  saidas <- list()
  for (id in names(ids)) {
    campo_volume <- unname(ids[id])
    campo_tku <- if (campo_volume == "Base 13A") "TKU_BASE_13A" else "TKU_V1"
    partes <- lapply(names(origem_tku), function(nivel) {
      d <- origem_tku[[nivel]]
      checar_colunas(d, campo_tku, nivel)
      data.frame(nivel = rep(nivel, nrow(d)), modo = col(d, "MODO"),
        grupo_carga = col(d, "GRUPO_CARGA"), nome_grupo = col(d, "NOME_GRUPO"),
        produto = col(d, "PRODUTO"), tku = numero_seguro(d[[campo_tku]], nivel), stringsAsFactors = FALSE)
    })
    saidas[[paste(id, "tku", sep = "/")]] <- do.call(rbind, partes)
    if (!is.null(portos)) {
      checar_colunas(portos, c("Id Porto", "Porto Municipio", "Perfil", campo_volume), "portos")
      uf <- col(portos, "UF", "Não informada")
      origem_uf <- col(portos, "Origem UF")
      if (!is.null(cadastro)) {
        checar_colunas(cadastro, c("Porto Municipio", "UF", "Origem UF"), "cadastro_portos_uf")
        if (anyDuplicated(cadastro[["Porto Municipio"]])) stop("Cadastro de UF contém portos duplicados.", call. = FALSE)
        ix <- match(portos[["Porto Municipio"]], cadastro[["Porto Municipio"]])
        uf <- texto(cadastro$UF[ix], "Não informada")
        origem_uf <- texto(cadastro[["Origem UF"]][ix], "")
      }
      z <- data.frame(porto_id = col(portos, "Id Porto"), porto_nome = col(portos, "Porto Municipio"),
        uf = uf, origem_uf = origem_uf, perfil = col(portos, "Perfil"),
        sentido = col(portos, "Sentido Portuario", "Não identificado"),
        no = col(portos, "NO"), fromno = col(portos, "FROMNODENO"), tono = col(portos, "TONODENO"),
        tu = numero_seguro(portos[[campo_volume]], "portos"), stringsAsFactors = FALSE)
      # TOTAL é removido para não somar novamente os seis perfis.
      saidas[[paste(id, "portos", sep = "/")]] <- z[toupper(z$perfil) != "TOTAL", , drop = FALSE]
    }
    if (!is.null(ferro)) {
      checar_colunas(ferro, c("Estacao", "Perfil", campo_volume), "ferrovias")
      saidas[[paste(id, "ferrovias", sep = "/")]] <- data.frame(
        estacao = col(ferro, "Estacao"), uf = col(ferro, "UF", "Não informada"), origem_uf = col(ferro, "Origem UF"),
        ferrovia = col(ferro, "Grupo Ferrovia", "Não informada"), descricao_ferrovia = col(ferro, "Ferrovia"),
        perfil = col(ferro, "Perfil"), sentido = col(ferro, "Sentido Ferroviario", "Não identificado"),
        no = col(ferro, "NO"), fromno = col(ferro, "FROMNODENO"), tono = col(ferro, "TONODENO"),
        apoio_saff = col(ferro, "Apoio SAFF"), tu = numero_seguro(ferro[[campo_volume]], "ferrovias"), stringsAsFactors = FALSE)
    }
    if (!is.null(pend)) {
      checar_colunas(pend, c("Estacao", "Perfil", campo_volume), "pendências")
      # Mantém zeros e a cobertura recebida; o painel conta os registros com fluxo.
      saidas[[paste(id, "ferrovias_pendencias", sep = "/")]] <- data.frame(
        estacao = col(pend, "Estacao"), perfil = col(pend, "Perfil"), no = col(pend, "NO"),
        fromno = col(pend, "FROMNODENO"), tono = col(pend, "TONODENO"), motivo = col(pend, "Motivo"),
        tu = numero_seguro(pend[[campo_volume]], "pendências"), stringsAsFactors = FALSE)
    }
    if (!is.null(aud)) {
      checar_colunas(aud, "CENARIO", "auditoria")
      sel <- aud$CENARIO == campo_volume
      if (sum(sel) != 1L) stop("Não foi encontrada uma única linha de auditoria para ", campo_volume, call. = FALSE)
      a <- aud[sel, , drop = FALSE]
      campos <- c("N_LINKS_ARQUIVO", "N_LINKS_CONSIDERADOS", "N_LINKS_DESCARTADOS", "TKU_TOTAL_T_TOTAL", "SOMA_TKU_PRODUTOS", "SOMA_TKU_GRUPOS")
      checar_colunas(a, campos, "auditoria")
      names(a)[match(campos, names(a))] <- esquemas$auditoria_tku
      saidas[[paste(id, "auditoria_tku", sep = "/")]] <- a[esquemas$auditoria_tku]
    }
  }
  # Valida tudo antes de começar a gravação.
  for (chave in names(saidas)) {
    p <- strsplit(chave, "/", fixed = TRUE)[[1]]
    saidas[[chave]] <- validar_resultado(saidas[[chave]], p[2], chave)
    destino <- arquivo_resultado(p[1], p[2], pasta_destino)
    if (file.exists(destino) && !sobrescrever) stop("Já existe: ", destino, ". Nenhum arquivo foi alterado.", call. = FALSE)
  }
  for (id in names(ids)) criar_estrutura_cenario(id, pasta_destino)
  gravados <- character()
  for (chave in names(saidas)) {
    p <- strsplit(chave, "/", fixed = TRUE)[[1]]
    destino <- arquivo_resultado(p[1], p[2], pasta_destino)
    escrever_csv(saidas[[chave]], destino, sobrescrever)
    gravados <- c(gravados, destino)
  }
  message("Importação concluída: ", length(gravados), " arquivos. Os dados de origem foram preservados.")
  invisible(gravados)
}

# Importa TKU de várias rodadas a partir de uma tabela de caminhos.
# Cada pasta de origem contém o comparativo gerado pelo script TKU existente.
# Seleciona somente a coluna da rodada indicada, sem reimportar a referência
# repetidamente e sem depender de um número máximo de versões.
importar_lote_tku <- function(lote, pasta_destino, sobrescrever = FALSE) {
  checar_colunas(lote, c("cenario_id", "pasta_resultados_tku", "coluna_tku"), "Lote TKU")
  if (!nrow(lote)) stop("Preencha as linhas do lote de importação.", call. = FALSE)
  if (anyDuplicated(lote$cenario_id) || any(!grepl("^[a-z0-9][a-z0-9_]*$", lote$cenario_id))) stop("IDs inválidos ou repetidos no lote.", call. = FALSE)
  opcoes <- list(geral = c("tku_geral.csv", "04_comparacao_tku_geral.csv"),
    modo = c("tku_modo.csv", "03_comparacao_tku_modo.csv"),
    grupo = c("tku_grupo.csv", "02_comparacao_tku_grupo.csv"),
    produto = c("tku_produto.csv", "01_comparacao_tku_produto.csv"),
    modo_grupo = c("tku_modo_grupo.csv", "05_comparacao_tku_modo_grupo.csv"))
  preparados <- list()
  for (i in seq_len(nrow(lote))) {
    id <- lote$cenario_id[i]
    coluna <- lote$coluna_tku[i]
    if (!nzchar(trimws(texto(coluna, "")))) stop("Informe a coluna de TKU de ", id, call. = FALSE)
    partes <- lapply(names(opcoes), function(nivel) {
      candidatos <- file.path(lote$pasta_resultados_tku[i], opcoes[[nivel]])
      encontrados <- candidatos[file.exists(candidatos)]
      if (!length(encontrados)) stop(id, ": não encontrado resultado ", nivel, call. = FALSE)
      d <- ler_csv(encontrados[1])
      checar_colunas(d, coluna, paste(id, nivel))
      campo <- function(nome) if (nome %in% names(d)) texto(d[[nome]], "") else rep("", nrow(d))
      data.frame(nivel = rep(nivel, nrow(d)), modo = campo("MODO"), grupo_carga = campo("GRUPO_CARGA"),
        nome_grupo = campo("NOME_GRUPO"), produto = campo("PRODUTO"),
        tku = numero_seguro(d[[coluna]], paste(id, nivel)), stringsAsFactors = FALSE)
    })
    preparados[[id]] <- validar_resultado(do.call(rbind, partes), "tku", id)
    destino <- arquivo_resultado(id, "tku", pasta_destino)
    if (file.exists(destino) && !sobrescrever) stop("Já existe: ", destino, ". Nenhum arquivo foi alterado.", call. = FALSE)
  }
  for (id in names(preparados)) {
    criar_estrutura_cenario(id, pasta_destino)
    escrever_csv(preparados[[id]], arquivo_resultado(id, "tku", pasta_destino), sobrescrever)
  }
  message("Lote concluído: ", length(preparados), " cenários de TKU. Nenhum valor da referência foi inferido.")
  invisible(names(preparados))
}

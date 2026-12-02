# SAFF/ANTT 2023 integrado ao Painel PNL2050.
#
# Fonte observada:
#   - Produção Origem-Destino 2023 da ANTT;
#   - LinhaEstação2026.shp / Estação2026.shp (snapshot mar/2026).
#
# A preparação espacial é feita fora do Shiny. O painel lê:
#   1) OD original, para TU/TKU observados e filtros;
#   2) associação Mercadoria ANTT -> Produto/Grupo PNL;
#   3) GPKG com a geometria SAFF disponível;
#   4) tabela longa trecho x ferrovia x grupo x produto, para reconstruir
#      o carregamento filtrado sem recalcular caminhos.
#
# A malha SAFF permanece independente da rede GTYPE=2 dos cenários do modelo.

sigla_ferro_saff <- function(x) ifelse(as.character(x) == "FNSTN", "FNS", as.character(x))

corresponde_ferrovia <- function(x, escolha = character()) {
  e <- selecoes_ferro(escolha)
  if (!length(e)) return(rep(TRUE, length(x)))
  e <- sigla_ferro_saff(e)
  vapply(strsplit(texto(x, "Sem identificação"), " / ", fixed = TRUE), function(z) {
    zz <- sigla_ferro_saff(z)
    any(e %in% zz) || any(e == sigla_ferro_saff(paste(z, collapse = " / ")))
  }, logical(1))
}

ler_csv_saff <- function(arquivo) {
  if (!file.exists(arquivo)) stop("Arquivo SAFF não encontrado: ", arquivo, call. = FALSE)
  if (requireNamespace("data.table", quietly = TRUE)) {
    return(as.data.frame(data.table::fread(
      arquivo, sep = ";", encoding = "UTF-8", colClasses = "character", nThread = 1,
      na.strings = c("NA", "NaN"), data.table = FALSE, showProgress = FALSE
    )))
  }
  ler_csv(arquivo, ";")
}

numero_saff <- function(x, campo) {
  z <- suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", texto(x, "")), fixed = FALSE)))
  # Os arquivos preparados usam ponto decimal. Se a conversão acima produzir
  # valores claramente incompatíveis, tenta leitura direta.
  direto <- suppressWarnings(as.numeric(texto(x, "")))
  usar_direto <- is.finite(direto) & (!is.finite(z) | abs(direto) < abs(z) / 100)
  z[usar_direto] <- direto[usar_direto]
  ausente <- is.na(x) | !nzchar(trimws(as.character(x)))
  z[ausente] <- NA_real_
  if (any(!ausente & !is.finite(z))) stop("Valor inválido em ", campo, ".", call. = FALSE)
  z
}

arquivos_saff_novo <- function(pasta) {
  list(
    od = file.path(pasta, "06_observados", "saff", "01_brutos", "producao_origem_destino_2023.csv"),
    associacao = file.path(pasta, "01_cadastros", "associacao_mercadorias_antt_pnl.csv"),
    gpkg = file.path(pasta, "06_observados", "saff", "02_processados", "carregamento_ferroviario_ANTT_2023_SAFF2026.gpkg"),
    alocacao = file.path(pasta, "06_observados", "saff", "02_processados", "carregamento_saff_2023_trecho_filtro.csv"),
    auditoria = file.path(pasta, "06_observados", "saff", "02_processados", "auditoria_rotas_2023.csv")
  )
}

lista_ferrovias_saff <- function(pasta) {
  arq <- arquivos_saff_novo(pasta)$od
  if (!file.exists(arq)) return(character())
  tryCatch({
    d <- ler_csv_saff(arq)
    if (!"Ferrovia" %in% names(d)) return(character())
    sort(unique(sigla_ferro_saff(d$Ferrovia)))
  }, error = function(e) character())
}

ler_associacao_antt_pnl <- function(arquivo, produtos) {
  a <- ler_csv_saff(arquivo)
  checar_colunas(a, c("Mercadoria_ANTT", "Codigo_PNL", "Produto_PNL", "Grupo_PNL"), "Associação ANTT/PNL")
  if (anyDuplicated(a$Mercadoria_ANTT)) stop("Mercadoria ANTT duplicada no cadastro de associação.", call. = FALSE)
  a$Codigo_PNL <- sub("\\.0+$", "", trimws(texto(a$Codigo_PNL, "")))
  a$Grupo_PNL <- trimws(texto(a$Grupo_PNL, ""))
  conhecidos <- a$Codigo_PNL[nzchar(a$Codigo_PNL)]
  if (length(conhecidos) && any(!conhecidos %in% produtos$produto_id))
    stop("Há códigos ANTT/PNL ausentes em produtos_portuarios.csv: ", paste(setdiff(conhecidos, produtos$produto_id), collapse = ", "), call. = FALSE)
  a
}

preparar_fluxos_saff_novo <- function(arquivo_od, arquivo_associacao, arquivo_auditoria, produtos) {
  d <- ler_csv_saff(arquivo_od)
  checar_colunas(d, c("Mes_Ano", "Ferrovia", "Mercadoria_ANTT", "Estacao_Origem", "UF_Origem",
    "Estacao_Destino", "UF_Destino", "TU", "TKU"), "Produção Origem-Destino ANTT 2023")

  a <- ler_associacao_antt_pnl(arquivo_associacao, produtos)
  j <- match(d$Mercadoria_ANTT, a$Mercadoria_ANTT)
  if (any(is.na(j))) stop("Há mercadorias ANTT sem registro no cadastro de associação: ",
    paste(unique(d$Mercadoria_ANTT[is.na(j)]), collapse = ", "), call. = FALSE)

  br_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", texto(x, "")), fixed = FALSE)))
  d$tu <- br_num(d$TU)
  d$tku <- br_num(d$TKU)
  if (any(!is.finite(d$tu) | !is.finite(d$tku))) stop("TU/TKU inválidos na Produção OD 2023.", call. = FALSE)

  d$fluxo_id <- sprintf("ANTT2023_%05d", seq_len(nrow(d)))
  d$ano <- "2023"
  d$ferrovia <- texto(d$Ferrovia)
  d$ferrovia_filtro <- sigla_ferro_saff(d$ferrovia)
  d$produto <- texto(d$Mercadoria_ANTT)
  d$produto_id <- a$Codigo_PNL[j]
  d$produto_id[!nzchar(d$produto_id)] <- NA_character_
  d$grupo_carga <- a$Grupo_PNL[j]
  d$grupo_carga[!nzchar(d$grupo_carga)] <- NA_character_
  d$associacao_produto <- ifelse(is.na(d$produto_id), "Sem correspondência com o PNL", "Associação ANTT → PNL validada")
  d$estacao_origem <- texto(d$Estacao_Origem)
  d$uf_origem <- texto(d$UF_Origem)
  d$estacao_destino <- texto(d$Estacao_Destino)
  d$uf_destino <- texto(d$UF_Destino)
  d$distancia_saff_km <- ifelse(d$tu > 0, d$tku / d$tu, NA_real_)

  au <- ler_csv_saff(arquivo_auditoria)
  checar_colunas(au, c("Ferrovia", "Estacao_Origem", "UF_Origem", "Estacao_Destino", "UF_Destino",
    "distancia_rota_km", "n_trechos", "n_trechos_com_geometria", "cobertura_geometria_pct", "caminho_completo"), "Auditoria de rotas SAFF")
  chave <- function(x) paste(x$Ferrovia, x$Estacao_Origem, x$UF_Origem, x$Estacao_Destino, x$UF_Destino, sep = "|")
  ja <- match(chave(d), chave(au))
  if (any(is.na(ja))) stop("Há relações OD sem auditoria de rota SAFF.", call. = FALSE)

  d$status_rota <- "Roteado na malha SAFF 2026"
  d$distancia_rota_km <- suppressWarnings(as.numeric(au$distancia_rota_km[ja]))
  d$cobertura_geometria_pct <- suppressWarnings(as.numeric(au$cobertura_geometria_pct[ja]))
  d$caminho_completo <- toupper(texto(au$caminho_completo[ja], "FALSE")) %in% c("TRUE", "T", "1", "SIM")
  d$tem_caminho <- TRUE
  d$revisar_distancia <- FALSE
  d$revisar_conexao <- FALSE
  d$alerta_caminho <- FALSE
  d
}

carregar_saff_independente <- function(pasta, produtos, forcar = FALSE) {
  arq <- arquivos_saff_novo(pasta)
  faltam <- unlist(arq)[!file.exists(unlist(arq))]
  if (length(faltam)) stop("Base SAFF/ANTT nova incompleta. Arquivos ausentes: ", paste(basename(faltam), collapse = ", "), call. = FALSE)
  if (!requireNamespace("sf", quietly = TRUE)) stop("Instale o pacote sf para ler o GPKG SAFF.", call. = FALSE)

  assinatura <- paste("saff-antt-integrado-4", assinatura_ferro(unlist(arq)))
  cache <- file.path(pasta, "06_observados", "saff", "02_processados", "malha_saff_independente.rds")
  if (!forcar && file.exists(cache)) {
    anterior <- tryCatch(readRDS(cache), error = function(e) NULL)
    if (!is.null(anterior) && identical(anterior$assinatura, assinatura)) return(anterior)
  }

  d <- preparar_fluxos_saff_novo(arq$od, arq$associacao, arq$auditoria, produtos)

  z <- sf::st_read(arq$gpkg, layer = "carregamento_antt_2023", quiet = TRUE, int64_as_string = TRUE)
  checar_colunas(z, c("SAFF_ID", "CodigoLinh", "CodigoLi_1", "CodigoFerr", "CodigoOrigem", "CodigoEsta",
    "EstacaoOrigem", "EstacaoDestino", "NumeroExte", "TU_TOTAL"), "GPKG SAFF/ANTT")
  if (is.na(sf::st_crs(z))) sf::st_crs(z) <- 4326
  z <- sf::st_transform(z, 4326)
  if (any(sf::st_is_empty(z))) stop("Há geometrias vazias no GPKG SAFF novo.", call. = FALSE)
  if (anyDuplicated(z$SAFF_ID)) stop("SAFF_ID duplicado no GPKG SAFF novo.", call. = FALSE)

  geometrias <- lapply(sf::st_geometry(z), coordenadas_link_ferro)
  km <- suppressWarnings(as.numeric(z$NumeroExte))
  km[!is.finite(km) | km <= 0] <- as.numeric(sf::st_length(z[!is.finite(km) | km <= 0, ])) / 1000

  al <- ler_csv_saff(arq$alocacao)
  checar_colunas(al, c("SAFF_ID", "Ferrovia", "Grupo_PNL", "Codigo_PNL", "TU", "N_OD"), "Alocação SAFF por trecho")
  al$SAFF_ID <- as.character(al$SAFF_ID)
  al$Ferrovia <- texto(al$Ferrovia)
  al$ferrovia_filtro <- sigla_ferro_saff(al$Ferrovia)
  al$Grupo_PNL <- texto(al$Grupo_PNL, "")
  al$Codigo_PNL <- sub("\\.0+$", "", texto(al$Codigo_PNL, ""))
  al$TU <- suppressWarnings(as.numeric(al$TU))
  if (any(!is.finite(al$TU) | al$TU < 0)) stop("TU inválido na alocação SAFF por trecho.", call. = FALSE)

  # A tabela de alocação preserva também trechos utilizados pelas ODs que não
  # possuem geometria disponível no GPKG. Isso é esperado e não invalida o
  # carregamento observado: esses trechos entram nas métricas OD/TKU, mas não
  # podem ser desenhados no mapa. Mantemos a tabela completa e filtramos pela
  # geometria somente no momento da representação espacial.
  al$tem_geometria <- al$SAFF_ID %in% as.character(z$SAFF_ID)

  trechos <- data.frame(
    trecho_id = as.character(z$SAFF_ID),
    codigo_linha = as.character(z$CodigoLi_1),
    codigo_ferrovia = as.character(z$CodigoFerr),
    codigo_origem = texto(z$CodigoOrigem, "Não identificado"),
    codigo_destino = texto(z$CodigoEsta, "Não identificado"),
    estacao_origem = texto(z$EstacaoOrigem, "Origem não identificada"),
    estacao_destino = texto(z$EstacaoDestino, "Destino não identificado"),
    extensao_cadastro_km = km,
    extensao_geometria_km = km,
    desenho_compativel = TRUE,
    status = "Geometria disponível no GPKG SAFF/ANTT preparado",
    stringsAsFactors = FALSE
  )

  links <- data.frame(
    no = trechos$trecho_id,
    fisico = trechos$trecho_id,
    from = trechos$codigo_origem,
    to = trechos$codigo_destino,
    link_name = paste(trechos$estacao_origem, trechos$estacao_destino, sep = " → "),
    link_type = paste("SAFF · linha", trechos$codigo_linha),
    ferrovia = rep("Malha SAFF", nrow(trechos)),
    km = km,
    TOTAL = NA_real_,
    stringsAsFactors = FALSE
  )

  rede <- list(
    cenario_id = "saff_observado",
    links = links,
    geometrias = geometrias,
    origem = "carregamento_ferroviario_ANTT_2023_SAFF2026.gpkg",
    fonte = "ANTT/SAFF"
  )

  saida <- list(
    assinatura = assinatura,
    fluxos = d,
    trechos = trechos,
    alocacao_trechos = al,
    caminhos = data.frame(),
    rede = rede,
    tem_geometria = rep(TRUE, nrow(trechos)),
    compativel = rep(TRUE, nrow(trechos)),
    criado_em = Sys.time()
  )
  gravar_cache_ferro(saida, cache)
  saida
}

recorte_saff_ferro <- function(saff, grupo = character(), produto = character(), ferrovia = character()) {
  d <- saff$fluxos
  ok <- corresponde_ferrovia(d$ferrovia_filtro, ferrovia)
  grupos <- selecoes_ferro(grupo)
  produtos <- selecoes_ferro(produto)
  if (length(grupos) || length(produtos)) {
    ok_grupo <- if (length(grupos)) !is.na(d$grupo_carga) & d$grupo_carga %in% grupos else rep(FALSE, nrow(d))
    ok_prod <- if (length(produtos)) !is.na(d$produto_id) & d$produto_id %in% produtos else rep(FALSE, nrow(d))
    ok <- ok & (ok_grupo | ok_prod)
  }
  which(ok)
}

rede_carregamento_saff <- function(saff, indices, incluir_alertas = FALSE) {
  d <- saff$fluxos
  r <- saff$rede
  valores <- rep(NA_real_, nrow(r$links))
  r$links$operadores_fluxo <- rep("", nrow(r$links))

  if (!length(indices)) {
    r$links$TOTAL <- valores
    return(list(
      rede = r, indices_alocados = integer(), total_od = 0, tku_od = 0, alocado_od = 0,
      visivel_od = 0, completo_od = 0, tu_cadastral = valores, numero_od = 0, numero_alocado = 0
    ))
  }

  sel <- d[indices, , drop = FALSE]
  chaves <- unique(data.frame(
    ferrovia_filtro = sel$ferrovia_filtro,
    Grupo_PNL = ifelse(is.na(sel$grupo_carga), "", sel$grupo_carga),
    Codigo_PNL = ifelse(is.na(sel$produto_id), "", sel$produto_id),
    stringsAsFactors = FALSE
  ))
  chaves$chave <- paste(chaves$ferrovia_filtro, chaves$Grupo_PNL, chaves$Codigo_PNL, sep = "|")

  al <- saff$alocacao_trechos
  chave_al <- paste(al$ferrovia_filtro, al$Grupo_PNL, al$Codigo_PNL, sep = "|")
  usar <- chave_al %in% chaves$chave
  # Só os trechos com geometria podem alimentar o mapa. Os demais permanecem
  # na base de alocação para auditoria e cobertura, sem derrubar a rede SAFF.
  al2 <- al[usar & al$tem_geometria, , drop = FALSE]

  if (nrow(al2)) {
    soma <- aggregate(TU ~ SAFF_ID, al2, sum)
    j <- match(as.character(r$links$no), as.character(soma$SAFF_ID))
    ok <- !is.na(j)
    valores[ok] <- soma$TU[j[ok]]

    ops <- tapply(al2$Ferrovia, al2$SAFF_ID, function(x) paste(sort(unique(sigla_ferro_saff(x))), collapse = " / "))
    jo <- match(as.character(r$links$no), names(ops))
    oko <- !is.na(jo)
    r$links$operadores_fluxo[oko] <- as.character(ops[jo[oko]])
  }

  # No GPKG novo, a linha visual é somente a parcela da malha com desenho disponível.
  r$links$TOTAL <- valores
  total_od <- sum(sel$tu)
  tku_od <- sum(sel$tku)
  completo <- sel$caminho_completo %in% TRUE
  visivel <- is.finite(sel$cobertura_geometria_pct) & sel$cobertura_geometria_pct > 0

  list(
    rede = r,
    indices_alocados = indices,
    total_od = total_od,
    tku_od = tku_od,
    alocado_od = total_od,
    visivel_od = sum(sel$tu[visivel]),
    completo_od = sum(sel$tu[completo]),
    tu_cadastral = valores,
    numero_od = length(indices),
    numero_alocado = length(indices)
  )
}

visual_saff_independente <- function(saff, alocacao, contexto, ferrovia = "Todos") {
  r <- alocacao$rede
  t <- saff$trechos
  d <- r$links
  d$estacao_origem <- t$estacao_origem
  d$estacao_destino <- t$estacao_destino
  d$ferrovia <- ifelse(nzchar(d$operadores_fluxo), d$operadores_fluxo, "SAFF")
  d$valor <- d$TOTAL
  d$tku <- NA_real_
  d$cenario_id <- rep("saff_observado", nrow(d))
  d$cenario <- rep("SAFF 2023 · malha própria", nrow(d))
  d$cor <- rep(COR_REFERENCIA_SAFF, nrow(d))
  d$categoria <- d$link_name
  d$valor_referencia <- d$diferenca <- d$variacao_pct <- rep(NA_real_, nrow(d))
  d$presente <- d$no_recorte <- rep(TRUE, nrow(d))
  d$leitura <- ifelse(is.finite(d$valor), "Carregamento reconstruído a partir das OD ANTT 2023", "Trecho SAFF sem fluxo no recorte selecionado")

  # Mantém a malha SAFF visível mesmo quando não há fluxo do recorte; o filtro de
  # ferrovia atua nos fluxos observados, e não elimina a infraestrutura de fundo.
  esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  d$tooltip <- vapply(seq_len(nrow(d)), function(i) paste0(
    "<b>", esc(d$ferrovia[i]), " · ", esc(d$link_name[i]), "</b><br>",
    "SAFF 2023 · malha mar/2026<br><b>",
    if (is.finite(d$valor[i])) paste0("TU reconstruído no trecho: ", num(d$valor[i], 2), " t") else "TU no trecho: sem fluxo no recorte", "</b><br>",
    "Estação de origem: ", esc(t$estacao_origem[i]), "<br>Estação de destino: ", esc(t$estacao_destino[i]),
    "<br>Trecho SAFF: ", esc(d$no[i]), " · linha ", esc(t$codigo_linha[i]),
    "<br>Operadores dos fluxos: ", esc(texto(d$operadores_fluxo[i], "Sem fluxo no recorte")),
    "<br>Extensão cadastrada: ", if (is.finite(d$km[i])) num(d$km[i], 2) else "Não informada", " km<br>",
    esc(contexto), "<br>Fonte: Produção OD ANTT 2023 + malha SAFF mar/2026"
  ), character(1))
  d
}

resumo_od_saff <- function(saff, indices) {
  d <- saff$fluxos[indices, , drop = FALSE]
  if (!nrow(d)) return(data.frame())
  a <- aggregate(cbind(tu, tku) ~ ferrovia_filtro, d, sum)
  a$cenario_id <- "saff_observado"
  a$cenario <- "SAFF 2023"
  a$cor <- COR_REFERENCIA_SAFF
  a$categoria <- a$ferrovia_filtro
  a$valor <- a$tu
  a$valor_referencia <- a$diferenca <- a$variacao_pct <- NA_real_
  a$leitura <- "TU/TKU observado nos registros OD ANTT"
  a$tooltip <- paste0(
    "<b>", htmltools::htmlEscape(a$categoria), " · SAFF 2023</b><br>TU observado OD: ", num(a$tu, 2),
    " t<br>TKU observado OD: ", num(a$tku, 2), "<br>Produção observada antes da distribuição espacial"
  )
  a
}

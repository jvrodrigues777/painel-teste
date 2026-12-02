# PNL2050 - resumos de distância a partir dos carregamentos do SQLite
#
# Salve este arquivo na pasta scripts do painel e carregue com source(...).
# Executar source() apenas disponibiliza a função; não processa nenhum banco.
#
# Uso:
# resultado <- preparar_distancia_sqlite(arquivo_sqlite, pasta_saida)
# resultado$geral
# resultado$produtos[resultado$produtos$modo == "Total", ]
#
# Método: sum(carregamento * LENGTH) / sum(carregamento).
# LENGTH vem do SQLite, em km. Cada registro direcional entra uma vez.
# A medida é o comprimento médio dos links ponderado pelo carregamento.
# O denominador é a soma do carregamento nos links, não TU única de viagens.
# GTYPE 0 fica excluído. Produtos, grupos e total são níveis independentes:
# não se somam campos de grupo/total novamente aos campos de produtos.
# O processamento é externo ao Shiny e abre o banco somente para leitura.

.cadastro_distancia_sqlite <- function() {
  codigo <- as.character(c(101:122, 201:205, 301:304, 401:406, 501, 601:604))
  nome <- c(
    "Alimentos Industrializados",
    "Bebidas",
    "Café, Chá, Mate",
    "Carnes",
    "Cimento",
    "Eletrônicos",
    "Embalagens plásticas, botijões para gás, pallets de madeira e garrafas de vidro",
    "Frutas e Verduras",
    "Inseticidas, Fungicidas e Herbicidas",
    "Laticínios",
    "Madeira e Carvão",
    "Máquinas, Aparelhos e Materiais Elétricos",
    "Medicamentos",
    "Obras de Ferro Fundido",
    "Outros CGC",
    "Papel e Celulose",
    "Plásticos e Suas Obras",
    "Pneus, Componentes e Acessórios de Automóveis",
    "Produtos de Higiene e Limpeza",
    "Produtos Químicos",
    "Ração Animal",
    "Vestuário",
    "Animais Vivos",
    "Cargas Especiais",
    "Outros CGNC",
    "Produtos Siderúrgicos",
    "Veículos Automotivos",
    "Biocombustíveis",
    "Combustíveis Derivados do Petróleo",
    "GLP",
    "Óleo Bruto",
    "Açúcar",
    "Arroz",
    "Farelo de Soja",
    "Milho",
    "Soja",
    "Trigo",
    "Minério de Ferro",
    "Adubos e Fertilizantes",
    "Outros Granéis Sólidos Minerais",
    "Petroquímicos Sólidos",
    "Sal"
  )
  data.frame(
    produto_id = codigo,
    produto = nome,
    grupo_carga = rep(c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM"),
                      c(22, 5, 4, 6, 1, 4)),
    campo = paste0("VOLPERS_TSYS(", codigo, ",AP)"),
    stringsAsFactors = FALSE
  )
}

preparar_distancia_sqlite <- function(arquivo_sqlite, pasta_saida = NULL) {
  for (pacote in c("DBI", "RSQLite")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop("Instale o pacote ", pacote, " antes de executar.", call. = FALSE)
    }
  }
  if (length(arquivo_sqlite) != 1L || is.na(arquivo_sqlite) ||
      !file.exists(arquivo_sqlite) || dir.exists(arquivo_sqlite)) {
    stop("Informe um arquivo SQLite existente.", call. = FALSE)
  }
  if (!is.null(pasta_saida) &&
      (length(pasta_saida) != 1L || is.na(pasta_saida) || !nzchar(pasta_saida))) {
    stop("pasta_saida deve ser um caminho de pasta ou NULL.", call. = FALSE)
  }
  arquivo_sqlite <- normalizePath(arquivo_sqlite, winslash = "/", mustWork = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = arquivo_sqlite,
                        flags = RSQLite::SQLITE_RO)
  on.exit(if (!is.null(con)) DBI::dbDisconnect(con), add = TRUE)
  quote_id <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  tabelas <- DBI::dbListTables(con)
  if (!all(c("LINK", "VERSION") %in% tabelas)) {
    stop("O SQLite deve conter as tabelas LINK e VERSION.", call. = FALSE)
  }
  if (!"UNIT" %in% DBI::dbListFields(con, "VERSION")) {
    stop("Campo VERSION.UNIT ausente; não é possível confirmar km.", call. = FALSE)
  }
  versao <- DBI::dbGetQuery(con, 'SELECT * FROM "VERSION"')
  unidades <- unique(toupper(trimws(as.character(versao$UNIT))))
  if (length(unidades) != 1L || is.na(unidades) || unidades != "KM") {
    stop("VERSION.UNIT precisa indicar KM para este cálculo.", call. = FALSE)
  }

  cadastro <- .cadastro_distancia_sqlite()
  grupos <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")
  categorias <- rbind(
    data.frame(nivel = "geral", grupo_carga = NA_character_,
               produto_id = NA_character_, produto = NA_character_, campo = "T_TOTAL"),
    data.frame(nivel = "grupo", grupo_carga = grupos,
               produto_id = NA_character_, produto = NA_character_,
               campo = paste0("T_", grupos)),
    data.frame(nivel = "produto", cadastro[, c("grupo_carga", "produto_id", "produto", "campo")])
  )
  obrigatorios <- c("NO", "FROMNODENO", "TONODENO", "GTYPE", "LENGTH", categorias$campo)
  ausentes <- setdiff(obrigatorios, DBI::dbListFields(con, "LINK"))
  if (length(ausentes)) {
    stop("Campos ausentes em LINK: ", paste(ausentes, collapse = ", "), call. = FALSE)
  }

  tipos_invalidos <- DBI::dbGetQuery(con, paste(
    'SELECT COUNT(*) AS n FROM "LINK"',
    'WHERE "GTYPE" IS NULL OR typeof("GTYPE") NOT IN (\'integer\', \'real\')',
    'OR "GTYPE" != CAST("GTYPE" AS INTEGER)'
  ))$n
  if (tipos_invalidos > 0) {
    stop("Há GTYPE ausente ou inválido em LINK; confira a exportação.", call. = FALSE)
  }
  chaves_invalidas <- DBI::dbGetQuery(con, paste(
    'SELECT COUNT(*) AS n FROM "LINK" WHERE "GTYPE" <> 0 AND',
    '("NO" IS NULL OR "FROMNODENO" IS NULL OR "TONODENO" IS NULL)'
  ))$n
  if (chaves_invalidas > 0) {
    stop("Há registros ativos sem NO, FROMNODENO ou TONODENO.", call. = FALSE)
  }
  duplicadas <- DBI::dbGetQuery(con, paste(
    'SELECT "NO", "FROMNODENO", "TONODENO", COUNT(*) AS registros',
    'FROM "LINK" WHERE "GTYPE" <> 0',
    'GROUP BY "NO", "FROMNODENO", "TONODENO" HAVING COUNT(*) > 1 LIMIT 1'
  ))
  if (nrow(duplicadas)) {
    stop("Há chave direcional repetida (NO, FROMNODENO, TONODENO). ",
         "Confira a exportação; nenhuma linha foi descartada.", call. = FALSE)
  }
  bloqueados <- DBI::dbGetQuery(con,
    'SELECT COUNT(*) AS n FROM "LINK" WHERE "GTYPE" = 0')$n

  # As somas são feitas no SQLite; as linhas da rede não são carregadas no R.
  # Valores ausentes/inválidos deixam indisponível somente a métrica afetada.
  numero_valido <- function(campo) {
    sprintf("(typeof(%s) IN ('integer','real') AND %s >= 0 AND %s <= 1.7976931348623157e308)",
            campo, campo, campo)
  }
  comprimento <- quote_id("LENGTH")
  comprimento_valido <- numero_valido(comprimento)
  modo_sql <- paste(
    "CASE WHEN GTYPE = 1 THEN 'Rodoviário'",
    "WHEN GTYPE IN (2,13) THEN 'Ferroviário'",
    "WHEN GTYPE IN (4,6,7,12,15,16,17,18) THEN 'Hidroviário/Marítimo'",
    "ELSE 'Outro' END"
  )
  expressoes <- character()
  for (i in seq_len(nrow(categorias))) {
    campo <- quote_id(categorias$campo[i])
    valido <- numero_valido(campo)
    expressoes <- c(expressoes,
      sprintf("SUM(CASE WHEN %s THEN %s ELSE 0 END) AS v%03d", valido, campo, i),
      sprintf(paste0("SUM(CASE WHEN %s AND %s = 0 THEN 0 ",
                     "WHEN %s AND %s THEN %s * %s ELSE 0 END) AS t%03d"),
              valido, campo, valido, comprimento_valido, campo, comprimento, i),
      sprintf("SUM(CASE WHEN NOT %s THEN 1 ELSE 0 END) AS iv%03d", valido, i),
      sprintf("SUM(CASE WHEN %s AND %s > 0 AND NOT %s THEN 1 ELSE 0 END) AS il%03d",
              valido, campo, comprimento_valido, i)
    )
  }
  consulta <- paste0(
    "SELECT ", modo_sql, " AS modo, COUNT(*) AS registros, ",
    paste(expressoes, collapse = ", "),
    ' FROM "LINK" WHERE "GTYPE" <> 0 GROUP BY ', modo_sql
  )
  message("Resumindo o SQLite: 42 produtos, 6 grupos e carregamento total.")
  agregado <- DBI::dbGetQuery(con, consulta)
  DBI::dbDisconnect(con)
  con <- NULL

  modos <- c("Rodoviário", "Ferroviário", "Hidroviário/Marítimo", "Outro")
  linhas <- lapply(seq_len(nrow(categorias)), function(i) {
    x <- categorias[rep(i, length(modos)), , drop = FALSE]
    x$modo <- modos
    posicao <- match(modos, agregado$modo)
    valor <- function(nome) {
      v <- as.numeric(agregado[[nome]][posicao])
      v[is.na(posicao)] <- 0
      v
    }
    x$registros <- valor("registros")
    x$carregamento_links_t <- valor(sprintf("v%03d", i))
    x$TKU <- valor(sprintf("t%03d", i))
    x$volumes_invalidos <- valor(sprintf("iv%03d", i))
    x$comprimentos_invalidos_com_carga <- valor(sprintf("il%03d", i))
    total <- x[1, , drop = FALSE]
    total$modo <- "Total"
    somar <- c("registros", "carregamento_links_t", "TKU", "volumes_invalidos",
               "comprimentos_invalidos_com_carga")
    for (coluna in somar) total[[coluna]] <- sum(x[[coluna]])
    rbind(x, total)
  })
  resumo <- do.call(rbind, linhas)
  rownames(resumo) <- NULL
  carga_invalida <- resumo$volumes_invalidos > 0 | !is.finite(resumo$carregamento_links_t)
  tku_invalido <- carga_invalida | resumo$comprimentos_invalidos_com_carga > 0 |
    !is.finite(resumo$TKU)
  resumo$carregamento_links_t[carga_invalida] <- NA_real_
  resumo$TKU[tku_invalido] <- NA_real_
  resumo$distancia_media_links_km <- NA_real_
  calculavel <- !tku_invalido & resumo$carregamento_links_t > 0
  resumo$distancia_media_links_km[calculavel] <-
    resumo$TKU[calculavel] / resumo$carregamento_links_t[calculavel]
  resumo$status <- "Completo"
  resumo$status[!carga_invalida & resumo$carregamento_links_t == 0] <- "Sem carregamento"
  resumo$status[tku_invalido] <- "Conferir valores inválidos"
  resumo$distancia_media_links_km[!is.finite(resumo$distancia_media_links_km)] <- NA_real_

  # Conferência independente: o total nativo é preservado mesmo se houver
  # diferença em relação à soma dos produtos. Nunca mistura os três níveis.
  auditoria <- list()
  for (modo in c(modos, "Total")) {
    for (grupo in c("TOTAL", grupos)) {
      fonte <- resumo[resumo$modo == modo & if (grupo == "TOTAL") {
        resumo$nivel == "geral"
      } else {
        resumo$nivel == "grupo" & !is.na(resumo$grupo_carga) & resumo$grupo_carga == grupo
      }, , drop = FALSE]
      componentes <- resumo[resumo$modo == modo & resumo$nivel == "produto" &
        (grupo == "TOTAL" | (!is.na(resumo$grupo_carga) & resumo$grupo_carga == grupo)), , drop = FALSE]
      tu_soma <- sum(componentes$carregamento_links_t)
      tku_soma <- sum(componentes$TKU)
      tu_dif <- fonte$carregamento_links_t - tu_soma
      tku_dif <- fonte$TKU - tku_soma
      confere <- is.finite(tu_dif) && is.finite(tku_dif) &&
        abs(tu_dif) <= 1e-8 * max(1, abs(fonte$carregamento_links_t), abs(tu_soma)) &&
        abs(tku_dif) <= 1e-8 * max(1, abs(fonte$TKU), abs(tku_soma))
      auditoria[[length(auditoria) + 1L]] <- data.frame(
        modo = modo, categoria = grupo,
        carregamento_nativo_t = fonte$carregamento_links_t,
        soma_produtos_t = tu_soma, diferenca_t = tu_dif,
        TKU_nativo = fonte$TKU, soma_TKU_produtos = tku_soma, diferenca_TKU = tku_dif,
        status = if (!is.finite(tu_dif) || !is.finite(tku_dif)) "Dados incompletos"
                 else if (confere) "Confere" else "Diferença",
        stringsAsFactors = FALSE
      )
    }
  }
  auditoria <- do.call(rbind, auditoria)
  fonte <- list(
    arquivo = arquivo_sqlite, versao = versao, unidade_comprimento = "km",
    unidade_carregamento = "t", unidade_TKU = "t.km",
    registros_considerados = sum(agregado$registros), registros_bloqueados = bloqueados,
    processado_em = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    indicador = "Comprimento médio dos links ponderado pelo carregamento",
    formula = "sum(carregamento * LENGTH) / sum(carregamento)",
    denominador = "Soma do carregamento nos links direcionais",
    mapeamento_modal = list(rodoviario = 1, ferroviario = c(2, 13),
                            hidroviario_maritimo = c(4, 6, 7, 12, 15, 16, 17, 18)),
    observacao = "GTYPE 0 excluído; demais códigos entram em Outro. Cenário e ano não inferidos."
  )
  resultado <- list(
    geral = resumo[resumo$nivel == "geral", , drop = FALSE],
    grupos = resumo[resumo$nivel == "grupo", , drop = FALSE],
    produtos = resumo[resumo$nivel == "produto", , drop = FALSE],
    resumo = resumo, cadastro_produtos = cadastro,
    auditoria_totais = auditoria, fonte = fonte
  )
  if (!is.null(pasta_saida)) {
    if (!dir.exists(pasta_saida) && !dir.create(pasta_saida, recursive = TRUE)) {
      stop("Não foi possível criar pasta_saida.", call. = FALSE)
    }
    tabelas_saida <- c("geral", "grupos", "produtos", "cadastro_produtos", "auditoria_totais")
    for (tabela in tabelas_saida) {
      write.table(resultado[[tabela]],
                  file.path(pasta_saida, paste0("distancia_sqlite_", tabela, ".csv")),
                  sep = ";", dec = ".", row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
    saveRDS(resultado, file.path(pasta_saida, "resumo_distancia_sqlite.rds"))
    message("Resumos salvos em: ", normalizePath(pasta_saida, winslash = "/"))
  }
  print(resultado$geral[, c("modo", "registros", "TKU", "carregamento_links_t",
                            "distancia_media_links_km", "status")], row.names = FALSE)
  divergencias <- sum(auditoria$status == "Diferença")
  incompletos <- sum(resumo$status == "Conferir valores inválidos")
  if (divergencias) message("Conferência: ", divergencias,
                           " comparações com diferença entre campo nativo e soma dos produtos.")
  if (incompletos) message("Conferência: ", incompletos, " resultados com valores inválidos.")
  message("Preparado: 42 produtos, 6 grupos, quatro modos e Total. Consulte resultado$produtos.")
  invisible(resultado)
}

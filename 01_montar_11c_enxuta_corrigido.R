modulos <- c("dados.R", "antaq.R", "complexos.R", "produtos_portos.R", "graficos.R", "mapas_portos.R", "ferrovias_rede.R", "ferrovias_saff.R", "mapas_ferrovias.R", "ferrovias_ui.R", "ferrovias_server.R", "matrizes_dados.R", "matrizes_regioes.R", "matrizes_ui.R", "matrizes_server.R", "carregamentos_dados.R", "carregamentos_mapas.R", "carregamentos_arquivos.R", "carregamentos_ui.R", "carregamentos_server.R", "emissoes_dados.R", "emissoes_graficos.R", "emissoes_ui.R", "emissoes_server.R", "distancia_dados.R", "distancia_sqlite.R", "distancia_graficos.R", "distancia_ui.R", "distancia_server.R", "custos_dados.R", "custos_graficos.R", "custos_server.R", "empreendimentos_dados.R", "empreendimentos_ui.R", "empreendimentos_server.R", "ui.R")

montar_11c <- function(base = "S:/CGIP/Atividades_modelo") {
  origem <- file.path(base, "11a_painel_PNL2050")
  anterior <- file.path(base, "11b_painel_PNL2050_publicacao")
  destino <- file.path(base, "11c_painel_PNL2050_publicacao")
  if (!dir.exists(origem)) stop("Pasta 11a não encontrada: ", origem)
  origem <- normalizePath(origem, winslash = "/", mustWork = TRUE)
  if (file.exists(destino)) {
    stop("A 11c já existe. Renomeie a pasta existente para guardar a cópia antes de montar outra.")
  }

  ler <- function(arquivo) read.csv2(arquivo, colClasses = "character",
                                   fileEncoding = "UTF-8-BOM", check.names = FALSE)
  cadastro <- ler(file.path(origem, "01_cadastros", "cenarios.csv"))
  stopifnot(all(c("cenario_id", "ativo") %in% names(cadastro)))
  ativos <- tolower(trimws(cadastro$ativo)) %in% c("sim", "s", "true", "t", "1", "yes", "y")
  cadastro <- cadastro[ativos, , drop = FALSE]
  ids <- trimws(cadastro$cenario_id)
  if (!length(ids) || anyNA(ids) || anyDuplicated(ids) ||
      any(!grepl("^[a-z0-9][a-z0-9_]*$", ids))) {
    stop("O cadastro deve conter cenários ativos com IDs válidos e únicos.")
  }
  cadastro$cenario_id <- ids
  message("Cenários ativos para publicação: ", length(ids))

  app <- readLines(file.path(origem, "app.R"), warn = FALSE, encoding = "UTF-8")
  linha <- grep("for (arq in c(", app, fixed = TRUE, value = TRUE)
  if (length(linha) != 1L) stop("A lista de módulos em app.R mudou. Revise o montador.")
  declarados <- regmatches(linha, gregexpr('"[^"]+[.]R"', linha))[[1]]
  stopifnot(identical(gsub('"', "", declarados, fixed = TRUE), modulos))

  arquivos <- data.frame(fonte = character(), destino = character())
  avisos <- character()
  incluir <- function(rel, raiz = origem, alvo = rel, obrigatorio = FALSE, avisar = FALSE) {
    if (!length(rel)) return(invisible(NULL))
    fontes <- file.path(raiz, rel)
    existe <- file.exists(fontes) & !dir.exists(fontes)
    if (obrigatorio && any(!existe)) {
      stop("Arquivos obrigatórios ausentes:\n", paste(fontes[!existe], collapse = "\n"))
    }
    if (avisar && any(!existe)) avisos <<- c(avisos, paste("Ausente:", rel[!existe]))
    arquivos <<- rbind(arquivos, data.frame(fonte = fontes[existe], destino = alvo[existe]))
  }

  incluir(c("app.R", "00_config/configuracao.R", file.path("R", modulos),
            "01_cadastros/cadastro_empreendimentos_disponiveis.csv",
            "01_cadastros/associacao_empreendimentos_links.csv",
            "01_cadastros/produtos_portuarios.csv", "www/dados/america_sul.csv"),
          obrigatorio = TRUE)
  # A tabela Característica da rodada carrega este módulo sob demanda.
  modulo_cobertura <- "R/cobertura_cenarios.R"
  dados_cobertura <- c(
    "01_cadastros/FatoresEmpreendimentos.xlsx",
    "01_cadastros/caracteristicas_cenarios.csv"
  )
  caminhos_cobertura <- file.path(origem, dados_cobertura)
  if (!any(file.exists(caminhos_cobertura) & !dir.exists(caminhos_cobertura))) {
    stop("Característica da rodada: falta FatoresEmpreendimentos.xlsx ou caracteristicas_cenarios.csv em 01_cadastros.")
  }
  incluir(modulo_cobertura, obrigatorio = TRUE)
  incluir(dados_cobertura)
  incluir(c(".gitlab-ci.yml", ".gitattributes", ".gitignore"), raiz = anterior)
  incluir(file.path("www", c(
    "styles.css", "home_executiva.css", "styles_ferrovias.css", "styles_emissoes.css",
    "styles_carregamentos.css", "styles_distancia.css", "mapas_portos.js",
    "ajuste_grafico_antaq.js", "mapas_ferrovias.js", "mapas_matrizes.js",
    "mapas_carregamentos.js")), obrigatorio = TRUE)
  incluir(file.path("01_cadastros", c(
    "ajustes_estacoes_saff.csv", "ajustes_trechos_saff.csv", "associacao_estacoes_saff.csv",
    "associacao_links_ferrovias.csv", "associacao_mercadorias_antt_pnl.csv",
    "associacao_pontos_complexos.csv", "complexos_portuarios.csv", "empreendimentos.csv",
    "empreendimentos_modos_emissoes.csv", "estacoes_saff.csv", "estados.geojson",
    "estados_portos_simplificado.geojson", "fundo_estados_matrizes.csv",
    "localizacao_complexos.csv", "pontos_complexos_antaq.csv",
    "regioes_imediatas.csv", "trechos_saff.csv", "vinculo_municipio_regiao_imediata.csv",
    "zonas.csv", "zonas_ibge_2022.csv", "zonas_municipios_ibge.csv"
  )))
  for (nome in c("produtos_matrizes", "zonas_externas_matrizes")) {
    rel <- file.path("01_cadastros", paste0(nome, ".csv"))
    if (!file.exists(file.path(origem, rel))) {
      rel <- file.path("01_cadastros", paste0(nome, ".modelo.csv"))
    }
    incluir(rel)
  }
  incluir(file.path("06_observados", "antaq", c(
    "02_processados/portos_complexos_2023.csv",
    "02_processados/portos_produtos_complexos_2023.csv",
    "03_auditoria/cobertura_complexos_2023.csv"
  )), avisar = TRUE)
  incluir(file.path("06_observados", "saff", c(
    "01_brutos/producao_origem_destino_2023.csv",
    "02_processados/carregamento_ferroviario_ANTT_2023_SAFF2026.gpkg",
    "02_processados/carregamento_saff_2023_trecho_filtro.csv",
    "02_processados/auditoria_rotas_2023.csv"
  )), avisar = TRUE)

  manifestos <- setNames(vector("list", length(ids)), ids)
  problemas <- character()
  for (id in ids) {
    message("Validando ", id)
    cenario <- file.path("02_cenarios", id)
    proc <- file.path(cenario, "02_processados")
    cache <- file.path(proc, "rede", "carregamentos")
    manifesto <- file.path(cache, "manifesto.rds")
    atributos <- file.path(proc, "empreendimentos", "atributos.rds")
    resultado <- tryCatch({
      m <- readRDS(file.path(origem, manifesto))
      if (!identical(m$versao, 1L) || !identical(m$cenario_id, id) ||
          length(m$geracao) != 1L || !isTRUE(grepl("^[A-Za-z0-9_-]+$", m$geracao)) ||
          !is.character(m$assinatura) || length(m$assinatura) != 1L ||
          !isTRUE(nzchar(m$assinatura))) {
        stop("Manifesto de Carregamentos inválido.")
      }
      a <- attr(readRDS(file.path(origem, atributos)), "origem")
      if (!identical(a$fonte_volumes, "SQLite") ||
          !identical(a$assinatura_carregamentos, m$assinatura)) {
        stop("Reprepare atributos.rds de Empreendimentos com o cache atual.")
      }
      campos <- unique(as.character(m$campos$campo))
      if (!length(campos) || anyNA(campos) || any(!grepl("^[A-Za-z0-9_]+$", campos))) {
        stop("Campos de volume inválidos no manifesto.")
      }
      ferro <- file.path(proc, "rede_ferroviaria.rds")
      f <- readRDS(file.path(origem, ferro))
      if (!identical(f$cenario_id, id) || !is.data.frame(f$links) ||
          !length(f$geometrias) || !isTRUE(startsWith(f$assinatura, "6 "))) {
        stop("RDS ferroviário inválido ou de versão diferente. Reprepare Ferrovias.")
      }
      incluir(c(manifesto, atributos, ferro, file.path(cache, m$geracao, c(
        "links.rds", "geometrias.rds", "resumos.rds",
        file.path("volumes", paste0(campos, ".rds"))
      ))), obrigatorio = TRUE)
      manifestos[[id]] <- m
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(resultado)) problemas <- c(problemas, paste(id, resultado, sep = " | "))
    saidas <- c("tku.csv", "portos.csv", "portos_produtos.csv", "ferrovias.csv",
                "ferrovias_pendencias.csv", "auditoria_tku.csv", "custos/resultado.rds",
                "distancia_media/resultado_distmed.rds", "emissoes/resultado.rds",
                "empreendimentos/custos_links.csv")
    incluir(file.path(proc, saidas), avisar = TRUE)
    incluir(file.path(cenario, "04_auditoria", "custos",
                      c("auditoria_grupo_produtos.csv", "parametros_alfa_beta.csv")))
  }
  if (length(problemas)) stop(paste(c("Pendências na 11a", problemas), collapse = "\n"))

  rel_catalogo <- "03_comparacoes/mapas_carregamento/catalogo.rds"
  if (file.exists(file.path(origem, rel_catalogo))) {
    catalogo <- readRDS(file.path(origem, rel_catalogo))
    stopifnot(identical(catalogo$versao, 1L), is.data.frame(catalogo$arquivos))
    d <- catalogo$arquivos
    d <- d[d$cenario_id %in% ids, , drop = FALSE]
    manter <- logical(nrow(d))
    for (id in ids) {
      i <- which(d$cenario_id == id)
      m <- manifestos[[id]]
      cenario <- cadastro[match(id, cadastro$cenario_id), , drop = FALSE]
      ok <- i[which(d$assinatura_fonte[i] == m$assinatura &
                      d$geracao_fonte[i] == m$geracao &
                      d$campo[i] %in% m$campos$campo &
                      d$cenario_nome[i] == cenario$nome &
                      as.character(d$ano[i]) == as.character(cenario$ano_matriz) &
                      grepl("^([a-f0-9]+/)?(mapa_|carregamentos_nacional_)[a-zA-Z0-9_]+[.]png$", d$arquivo[i]))]
      rel <- file.path("02_cenarios", id, "02_processados/rede/mapas_carregamento", d$arquivo[ok])
      if (length(ok)) {
        tamanho <- file.info(file.path(origem, rel))$size
        validos <- which(!is.na(tamanho) & tamanho == d$bytes[ok])
        manter[ok[validos]] <- TRUE
        incluir(rel[validos], obrigatorio = TRUE)
      }
      if (sum(manter[i]) < length(i) || !any(manter[i])) {
        avisos <- c(avisos, sprintf("%s: %d de %d PNGs cadastrados são válidos.", id, sum(manter[i]), length(i)))
      }
    }
    catalogo$arquivos <- d[manter, , drop = FALSE]
  } else {
    catalogo <- NULL
    avisos <- c(avisos, "Catálogo de PNGs ausente. A aba oferece mapas sob demanda.")
  }

  # A pasta temporária permite entregar a 11c somente depois de concluir a cópia.
  stage <- tempfile("pnl_11c_em_montagem_", tmpdir = dirname(destino))
  stopifnot(dir.create(stage, recursive = TRUE))
  preservar_stage <- FALSE
  on.exit(if (!preservar_stage) unlink(stage, recursive = TRUE), add = TRUE)
  stage <- normalizePath(stage, winslash = "/", mustWork = TRUE)
  dir.create(file.path(stage, "01_cadastros"))
  write.csv2(cadastro, file.path(stage, "01_cadastros", "cenarios.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  env <- new.env()
  sys.source(file.path(origem, "R", "matrizes_dados.R"), envir = env)
  fontes_matriz <- env$matriz_fontes(origem, ids)
  if (file.exists(file.path(origem, "01_cadastros", "matrizes.csv"))) {
    mapa <- env$matriz_csv(file.path(origem, "01_cadastros", "matrizes.csv"))
    write.csv2(mapa[mapa$cenario_id %in% ids, , drop = FALSE],
               file.path(stage, "01_cadastros", "matrizes.csv"), row.names = FALSE,
               fileEncoding = "UTF-8")
  }
  alvos_matriz <- env$matriz_fontes(stage, ids)
  resumos <- list()
  for (i in seq_along(ids)) {
    fonte <- fontes_matriz$arquivo_processado[i]
    alvo <- substring(alvos_matriz$arquivo_processado[i], nchar(stage) + 2L)
    if (!file.exists(fonte)) {
      avisos <- c(avisos, paste(ids[i], "sem matriz processada na 11a."))
      next
    }
    incluir(basename(fonte), dirname(fonte), alvo, obrigatorio = TRUE)
    resumo <- env$matriz_resumos_rapidos_arquivo(fonte)
    if (file.exists(resumo)) {
      obj <- readRDS(resumo)
      info <- file.info(fonte)
      if (identical(obj$token, paste(info$size, as.numeric(info$mtime), sep = "|"))) {
        resumos[[alvo]] <- resumo
        next
      }
    }
    avisos <- c(avisos, paste(ids[i], "sem resumo rápido de matrizes válido na 11a."))
  }

  arquivos <- unique(arquivos)
  if (anyDuplicated(arquivos$destino)) stop("Mais de uma origem para o mesmo arquivo da 11c.")
  message(sprintf("Copiando %d arquivos para a 11c.", nrow(arquivos)))
  alvos <- file.path(stage, arquivos$destino)
  for (pasta in unique(dirname(alvos))) dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  for (inicio in seq.int(1L, nrow(arquivos), by = 200L)) {
    i <- seq.int(inicio, min(inicio + 199L, nrow(arquivos)))
    ok <- mapply(function(fonte, alvo) file.copy(fonte, alvo, copy.date = TRUE),
                 arquivos$fonte[i], alvos[i], USE.NAMES = FALSE)
    if (any(!ok)) stop("Falha na cópia: ", paste(arquivos$destino[i[!ok]], collapse = ", "))
    message("Copiados ", max(i), "/", nrow(arquivos))
  }

  if (!file.exists(file.path(stage, ".gitlab-ci.yml"))) {
    writeLines(c(
      "stages:",
      "  - validate",
      "",
      "validate_shiny:",
      "  stage: validate",
      "  image: rocker/shiny:4.5.2",
      "  tags:",
      "    - docker",
      "",
      "  script:",
      "    - echo \"Validando Painel PNL 2050...\"",
      "    - R --version",
      "    - Rscript -e \"parse(file='app.R'); cat('app.R OK\\n')\"",
      "    - Rscript -e \"arquivos <- list.files('R', pattern='[.]R$', full.names=TRUE); for (f in arquivos) { parse(file=f); cat('OK:', f, '\\n') }\"",
      "    - Rscript -e \"stopifnot(file.exists('00_config/configuracao.R')); cat('configuracao.R OK\\n')\"",
      "    - Rscript -e \"stopifnot(file.exists('01_cadastros/cenarios.csv')); cat('cenarios.csv OK\\n')\"",
      "",
      "  rules:",
      "    - if: '$CI_COMMIT_BRANCH'"
    ), file.path(stage, ".gitlab-ci.yml"))
  }
  if (!file.exists(file.path(stage, ".gitattributes"))) {
    writeLines(c(
      "02_cenarios/base_13a/02_processados/matrizes/demanda_2023_2050.rds filter=lfs diff=lfs merge=lfs -text",
      "02_cenarios/**/02_processados/rede/mapas_carregamento/**/*.png filter=lfs diff=lfs merge=lfs -text"
    ), file.path(stage, ".gitattributes"))
  }

  for (rel in names(resumos)) {
    alvo <- file.path(stage, rel)
    obj <- readRDS(resumos[[rel]])
    info <- file.info(alvo)
    obj$token <- paste(info$size, as.numeric(info$mtime), sep = "|")
    saveRDS(obj, env$matriz_resumos_rapidos_arquivo(alvo))
  }
  if (!is.null(catalogo)) {
    arq <- file.path(stage, rel_catalogo)
    dir.create(dirname(arq), recursive = TRUE)
    saveRDS(catalogo, arq)
  }

  # Só a cópia de publicação usa o RDS ferroviário validado diretamente.
  ferro_r <- file.path(stage, "R", "ferrovias_rede.R")
  codigo <- readLines(ferro_r, warn = FALSE, encoding = "UTF-8")
  inicio <- which(trimws(codigo) == "importar_rede_ferro <- function(pasta, id, forcar = FALSE) {")
  if (length(inicio) != 1L) stop("A função de Ferrovias mudou. Revise o ajuste da publicação.")
  codigo <- append(codigo, c(
    '  if (!forcar) {',
    '    cache <- file.path(pasta, "02_cenarios", id, "02_processados", "rede_ferroviaria.rds")',
    '    preparado <- readRDS(cache)',
    '    if (!identical(preparado$cenario_id, id) || !is.data.frame(preparado$links) ||',
    '        !isTRUE(startsWith(preparado$assinatura, paste0(versao_cache_ferro, " ")))) {',
    '      stop("Resultado ferroviário incompatível.", call. = FALSE)',
    '    }',
    '    return(preparado)',
    '  }'
  ), after = inicio)
  writeLines(enc2utf8(codigo), ferro_r, useBytes = TRUE)
  scripts_validar <- c("app.R", "00_config/configuracao.R",
                       file.path("R", modulos), modulo_cobertura)
  for (arq in file.path(stage, scripts_validar)) {
    parse(arq, encoding = "UTF-8")
  }

  preservar_stage <- TRUE
  if (file.exists(destino)) {
    stop("O destino já existe. A montagem completa foi preservada em: ", stage)
  }
  if (!suppressWarnings(file.rename(stage, destino))) {
    message("O compartilhamento negou a renomeação. Tentando copiar para o nome final.")
    if (!dir.create(destino, showWarnings = FALSE)) {
      stop("Não foi possível criar a pasta final. A montagem completa está em: ", stage)
    }

    itens <- list.files(stage, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    copia <- tryCatch({
      if (!all(file.copy(itens, destino, recursive = TRUE, copy.date = TRUE))) {
        stop("Falha ao copiar para a pasta final.")
      }
      for (rel in names(resumos)) {
        alvo <- file.path(destino, rel)
        resumo <- env$matriz_resumos_rapidos_arquivo(alvo)
        obj <- readRDS(resumo)
        info <- file.info(alvo)
        obj$token <- paste(info$size, as.numeric(info$mtime), sep = "|")
        saveRDS(obj, resumo)
      }
      TRUE
    }, error = identity)
    if (inherits(copia, "error")) {
      stop(conditionMessage(copia), "\nA montagem completa está em: ", stage,
           "\nA pasta final pode estar incompleta: ", destino)
    }
    preservar_stage <- FALSE
  }
  if (length(avisos)) message(paste(c("Avisos de montagem", avisos), collapse = "\n"))
  message("11c montada em ", destino)
  invisible(destino)
}

destino_11c <- montar_11c()

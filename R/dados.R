# Dados normalizados por cenário. Funções sem dependências do Shiny.
texto <- function(x, padrao = "Não informado") {
  x <- as.character(x)
  x[is.na(x) | !nzchar(trimws(x))] <- padrao
  x
}

ler_csv <- function(caminho, sep = ",") {
  if (requireNamespace("data.table", quietly = TRUE)) {
    res <- tryCatch({
      d <- data.table::fread(
        file = caminho,
        sep = sep,
        quote = "\"",
        header = TRUE,
        encoding = "UTF-8",
        colClasses = "character",
        na.strings = c("NA", "NaN"),
        data.table = FALSE,
        showProgress = FALSE
      )
      if (ncol(d)) names(d)[1] <- sub("^\ufeff", "", names(d)[1])
      d
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
  }
  read.table(caminho, header = TRUE, sep = sep, quote = "\"", comment.char = "",
             check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character",
             fileEncoding = "UTF-8-BOM", na.strings = c("NA", "NaN"))
}

checar_colunas <- function(d, colunas, contexto) {
  faltam <- setdiff(colunas, names(d))
  if (length(faltam)) stop(contexto, ": faltam colunas ", paste(faltam, collapse = ", "), call. = FALSE)
  d
}

numero_seguro <- function(x, contexto) {
  v <- suppressWarnings(as.numeric(x))
  if (any(!is.finite(v))) stop(contexto, ": valor ausente ou não numérico; use ponto decimal e registre zero explicitamente.", call. = FALSE)
  if (any(v < 0)) stop(contexto, ": valores absolutos não podem ser negativos.", call. = FALSE)
  v
}

ler_cenarios <- function(caminho) {
  d <- ler_csv(caminho, ";")
  campos <- c("cenario_id", "nome", "ordem", "ativo", "referencia_padrao", "cor",
              "ano_matriz", "data_rodada", "descricao", "empreendimentos",
              "ajustes_rede", "matriz", "custos", "observacoes")
  checar_colunas(d, campos, "Cadastro de cenários")
  if (any(!grepl("^[a-z0-9][a-z0-9_]*$", d$cenario_id)) || anyDuplicated(d$cenario_id)) {
    stop("Cada cenario_id deve ser único e usar letras minúsculas, números e _.", call. = FALSE)
  }
  if (any(!nzchar(trimws(texto(d$nome, "")))) || anyDuplicated(d$nome)) stop("Os nomes dos cenários devem ser preenchidos e únicos.", call. = FALSE)
  d$ativo <- toupper(trimws(d$ativo)) %in% c("SIM", "TRUE", "1")
  d$referencia_padrao <- toupper(trimws(d$referencia_padrao)) %in% c("SIM", "TRUE", "1")
  d$ordem <- suppressWarnings(as.numeric(d$ordem))
  d$ordem[is.na(d$ordem)] <- seq_len(nrow(d))[is.na(d$ordem)]
  if (any(!grepl("^#[A-Fa-f0-9]{6}$", d$cor))) stop("Use cores no formato #7774DB no cadastro.", call. = FALSE)
  d <- d[d$ativo, , drop = FALSE]
  if (!nrow(d)) stop("Cadastre pelo menos um cenário ativo.", call. = FALSE)
  if (sum(d$referencia_padrao) > 1L) stop("Escolha apenas uma referência padrão no cadastro.", call. = FALSE)
  # O cenário base padrão permanece em primeiro lugar quando está no recorte.
  ref_padrao <- if (exists("cenario_referencia_padrao", inherits = TRUE)) cenario_referencia_padrao else "base_13a"
  d[order(d$cenario_id != ref_padrao, d$ordem, d$cenario_id), , drop = FALSE]
}

esquemas <- list(
  tku = c("nivel", "modo", "grupo_carga", "nome_grupo", "produto", "tku"),
  portos = c("porto_id", "porto_nome", "uf", "origem_uf", "perfil", "sentido", "no", "fromno", "tono", "tu"),
  portos_produtos = c("porto_id", "porto_nome", "uf", "origem_uf", "perfil", "sentido", "no", "fromno", "tono", "produto_id", "produto", "tu"),
  ferrovias = c("estacao", "uf", "origem_uf", "ferrovia", "descricao_ferrovia", "perfil", "sentido", "no", "fromno", "tono", "apoio_saff", "tu"),
  auditoria_tku = c("n_links_arquivo", "n_links_considerados", "n_links_descartados", "tku_total", "soma_tku_produtos", "soma_tku_grupos"),
  ferrovias_pendencias = c("estacao", "perfil", "no", "fromno", "tono", "motivo", "tu")
)

arquivo_resultado <- function(id, tipo, pasta) {
  file.path(pasta, id, "02_processados", paste0(tipo, ".csv"))
}

validar_resultado <- function(d, tipo, contexto) {
  checar_colunas(d, esquemas[[tipo]], contexto)
  d <- d[esquemas[[tipo]]]
  if (!nrow(d)) return(d)

  if (tipo == "tku") {
    d$tku <- numero_seguro(d$tku, contexto)
    if (any(!d$nivel %in% c("geral", "modo", "grupo", "produto", "modo_grupo"))) stop(contexto, ": nível de TKU inválido.", call. = FALSE)
    if (sum(d$nivel == "geral") != 1L) stop(contexto, ": deve haver exatamente uma linha de nível geral.", call. = FALSE)
    chave <- d[c("nivel", "modo", "grupo_carga", "produto")]
    if (anyDuplicated(chave)) stop(contexto, ": categoria de TKU duplicada.", call. = FALSE)
    exigencias <- list(modo = "modo", grupo = "grupo_carga", produto = "produto",
                       modo_grupo = c("modo", "grupo_carga"))
    for (nivel in names(exigencias)) for (campo in exigencias[[nivel]]) {
      if (any(!nzchar(trimws(texto(d[d$nivel == nivel, campo], ""))))) stop(contexto, ": preencha ", campo, " no nível ", nivel, call. = FALSE)
    }

  } else if (tipo == "auditoria_tku") {
    if (nrow(d) != 1L) stop(contexto, ": auditoria deve ter uma linha por cenário.", call. = FALSE)
    for (campo in esquemas[[tipo]]) d[[campo]] <- numero_seguro(d[[campo]], contexto)

  } else {
    d$tu <- numero_seguro(d$tu, contexto)

    # Normaliza campos opcionais ANTES das validações de unicidade.
    # "sentido" vazio é informação ausente, não erro de arquivo.
    if ("uf" %in% names(d)) d$uf <- texto(d$uf, "Não informada")
    if ("sentido" %in% names(d)) d$sentido <- texto(d$sentido, "Não identificado")

    if (tipo == "portos") {
      if (any(!nzchar(trimws(texto(d$porto_id, ""))))) stop(contexto, ": porto_id ausente.", call. = FALSE)
      if (anyDuplicated(d[c("porto_id", "perfil", "sentido", "no", "fromno", "tono")])) stop(contexto, ": ponto portuário duplicado.", call. = FALSE)
    }

    if (tipo == "portos_produtos") {
      # sentido pode vir vazio na exportação; nesse caso já foi normalizado acima
      # para "Não identificado", como ocorre com portos.csv.
      for (campo in c("porto_id", "no", "fromno", "tono", "perfil", "produto_id", "produto"))
        if (any(!nzchar(trimws(texto(d[[campo]], ""))))) stop(contexto, ": preencha ", campo, call. = FALSE)

      if (anyDuplicated(d[c("no", "fromno", "tono", "perfil", "sentido", "produto_id")]))
        stop(contexto, ": ponto/produto portuário duplicado.", call. = FALSE)

      if (any(!d$perfil %in% c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")))
        stop(contexto, ": perfil inválido; não inclua TOTAL junto dos produtos.", call. = FALSE)
    }

    if (tipo == "ferrovias" && anyDuplicated(d[c("estacao", "perfil", "sentido", "no", "fromno", "tono")]))
      stop(contexto, ": ponto ferroviário duplicado.", call. = FALSE)
  }

  d
}

carregar_resultados <- function(ids, tipo, pasta) {
  tabelas <- list()
  problemas <- character()
  for (id in ids) {
    arquivo <- arquivo_resultado(id, tipo, pasta)
    if (!file.exists(arquivo)) {
      problemas[id] <- "Ainda sem arquivo"
      next
    }
    resultado <- tryCatch({
      d <- validar_resultado(ler_csv(arquivo), tipo, paste(id, tipo))
      if (!nrow(d)) stop("Arquivo sem registros", call. = FALSE)
      d$cenario_id <- id
      d
    }, error = function(e) e)
    if (inherits(resultado, "error")) problemas[id] <- conditionMessage(resultado)
    else tabelas[[id]] <- resultado
  }
  vazio <- as.data.frame(setNames(rep(list(character()), length(esquemas[[tipo]]) + 1L),
                                  c(esquemas[[tipo]], "cenario_id")), stringsAsFactors = FALSE)
  list(dados = if (length(tabelas)) do.call(rbind, tabelas) else vazio,
       problemas = problemas)
}

status_cenarios_validar <- function(cadastro, pasta) {
  r <- cadastro[c("cenario_id", "nome")]
  for (tipo in c("tku", "portos", "ferrovias")) {
    r[[tipo]] <- vapply(r$cenario_id, function(id) {
      a <- arquivo_resultado(id, tipo, pasta)
      if (!file.exists(a)) return("Sem dados")
      tryCatch({
        d <- validar_resultado(ler_csv(a), tipo, paste(id, tipo))
        if (nrow(d)) "Disponível" else "Sem registros"
      }, error = function(e) "Revisar arquivo")
    }, character(1))
  }
  r
}

somar_categorias <- function(d, categoria, valor) {
  if (!nrow(d)) return(data.frame(cenario_id = character(), categoria = character(), valor = numeric()))
  data <- data.frame(cenario_id = d$cenario_id, categoria = as.character(d[[categoria]]), valor = d[[valor]])
  aggregate(valor ~ cenario_id + categoria, data, sum)
}

comparar_resultados <- function(d, ids, referencia, cadastro) {
  categorias <- sort(unique(d$categoria))
  grade <- expand.grid(categoria = categorias, cenario_id = ids, stringsAsFactors = FALSE)
  z <- merge(grade, d, by = c("categoria", "cenario_id"), all.x = TRUE, sort = FALSE)
  b <- d[d$cenario_id == referencia, c("categoria", "valor"), drop = FALSE]
  names(b)[2] <- "valor_referencia"
  z <- merge(z, b, by = "categoria", all.x = TRUE, sort = FALSE)
  z$diferenca <- z$valor - z$valor_referencia
  z$variacao_pct <- rep(NA_real_, nrow(z))
  i <- !is.na(z$valor) & !is.na(z$valor_referencia) & z$valor_referencia > 0
  z$variacao_pct[i] <- 100 * z$diferenca[i] / z$valor_referencia[i]
  z$leitura <- rep("Comparável", nrow(z))
  z$leitura[is.na(z$valor) | is.na(z$valor_referencia)] <- "Sem dado comparável"
  z$leitura[!is.na(z$valor) & !is.na(z$valor_referencia) & z$valor_referencia == 0 & z$valor == 0] <- "Sem fluxo"
  z$leitura[!is.na(z$valor) & !is.na(z$valor_referencia) & z$valor_referencia == 0 & z$valor > 0] <- "Novo fluxo"
  z$leitura[z$cenario_id == referencia & !is.na(z$valor)] <- "Referência"
  z$cenario <- cadastro$nome[match(z$cenario_id, cadastro$cenario_id)]
  z[order(match(z$cenario_id, ids), z$categoria), , drop = FALSE]
}

filtrar_igual <- function(d, campo, escolha, todos = "Todos") {
  if (is.null(escolha) || escolha == todos) return(d)
  d[!is.na(d[[campo]]) & d[[campo]] == escolha, , drop = FALSE]
}


# A cobertura inicial verifica existencia/tamanho, sem abrir CSVs de toda a rede.
# A validacao de conteudo permanece no carregamento de cada aba.
status_cenarios <- function(cadastro, pasta, validar = FALSE) {
  if (isTRUE(validar)) return(status_cenarios_validar(cadastro, pasta))
  r <- cadastro[c("cenario_id", "nome")]
  for (tipo in c("tku", "portos", "ferrovias")) {
    caminhos <- vapply(r$cenario_id, function(id) arquivo_resultado(id, tipo, pasta), character(1))
    info <- file.info(caminhos)
    existe <- !is.na(info$size) & info$isdir %in% FALSE
    r[[tipo]] <- ifelse(!existe, "Sem arquivo",
      ifelse(info$size > 0, "Arquivo disponível", "Arquivo vazio"))
  }
  r
}

# Carregamento ferroviário completo: GTYPE=2, sem recorte por estações.
versao_cache_ferro <- 7L
grupos_ferro <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")

no_menor_ferro <- function(a, b) {
  # Compara IDs inteiros sem perder precisão de int64 e sem ordenar 10 antes de 2.
  out <- a < b
  ok <- grepl("^[0-9]+$", a) & grepl("^[0-9]+$", b)
  aa <- sub("^0+(?=.)", "", a[ok], perl = TRUE)
  bb <- sub("^0+(?=.)", "", b[ok], perl = TRUE)
  out[ok] <- nchar(aa) < nchar(bb) | (nchar(aa) == nchar(bb) & aa < bb)
  out
}

normalizar_ferro <- function(x) {
  z <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  z[is.na(z)] <- ""
  gsub("[^a-z0-9]", "", tolower(z))
}

produtos_rede_ferro <- function(pasta) {
  d <- ler_csv(file.path(pasta, "01_cadastros", "produtos_portuarios.csv"), ";")
  checar_colunas(d, c("produto_id", "produto", "perfil"), "Cadastro de produtos")
  if (anyDuplicated(d$produto_id) || anyDuplicated(normalizar_ferro(d$produto)))
    stop("Produto duplicado no cadastro.", call. = FALSE)
  d
}


# Cadastro manual de ferrovias por link físico.
# Prioridade:
#   1) associação NO + FROMNODENO + TONODENO deste cadastro;
#   2) identificação automática por LINK_TYPE / LINK_NAME;
#   3) "Sem identificação".
#
# A chave é tratada sem direção: A-B e B-A representam o mesmo link físico.
cadastro_links_ferro <- function(pasta) {
  arquivo <- file.path(pasta, "01_cadastros", "associacao_links_ferrovias.csv")

  if (!file.exists(arquivo)) return(NULL)

  d <- ler_csv(arquivo, ";")
  checar_colunas(
    d,
    c("NO", "FROMNODENO", "TONODENO", "NOME_FERRO"),
    "Cadastro de associação dos links ferroviários"
  )

  d$NO <- trimws(as.character(d$NO))
  d$FROMNODENO <- trimws(as.character(d$FROMNODENO))
  d$TONODENO <- trimws(as.character(d$TONODENO))
  d$NOME_FERRO <- trimws(as.character(d$NOME_FERRO))

  vazio <- !nzchar(d$NO) | !nzchar(d$FROMNODENO) |
    !nzchar(d$TONODENO) | !nzchar(d$NOME_FERRO)

  if (any(vazio))
    stop(
      "Há NO, FROMNODENO, TONODENO ou NOME_FERRO vazio em ",
      "associacao_links_ferrovias.csv.",
      call. = FALSE
    )

  menor <- no_menor_ferro(d$FROMNODENO, d$TONODENO)
  d$chave_fisica <- paste(
    d$NO,
    ifelse(menor, d$FROMNODENO, d$TONODENO),
    ifelse(menor, d$TONODENO, d$FROMNODENO),
    sep = "|"
  )

  # Permite que a planilha contenha os dois sentidos, desde que a
  # classificação do mesmo link físico seja igual.
  grupos <- split(seq_len(nrow(d)), d$chave_fisica)
  conflito <- vapply(
    grupos,
    function(i) length(unique(d$NOME_FERRO[i])) > 1L,
    logical(1)
  )

  if (any(conflito)) {
    exemplos <- paste(head(names(conflito)[conflito], 5), collapse = ", ")
    stop(
      "O cadastro ferroviário possui classificações conflitantes para ",
      "o mesmo link físico. Exemplos: ", exemplos,
      call. = FALSE
    )
  }

  d <- d[!duplicated(d$chave_fisica), , drop = FALSE]

  if (anyDuplicated(d$chave_fisica))
    stop("Chave física duplicada no cadastro ferroviário.", call. = FALSE)

  d
}

aplicar_cadastro_links_ferro <- function(d, cadastro) {
  automatico <- identificar_ferrovia(d$link_type, d$link_name)
  
  d$ferrovia <- automatico
  d$fonte_ferrovia <- ifelse(
    automatico == "Sem identificação",
    "Sem identificação",
    "Automático por nome"
  )
  
  if (is.null(cadastro) || !nrow(cadastro)) return(d)
  
  j <- match(d$fisico, cadastro$chave_fisica)
  achou <- !is.na(j)
  
  d$ferrovia[achou] <- cadastro$NOME_FERRO[j[achou]]
  d$fonte_ferrovia[achou] <- "Cadastro NO/FROM/TO"
  
  # Normaliza nomes remanescentes da identificação automática.
  mapa_final <- c("RUMO" = "Rumo - Não Especificada")
  d$ferrovia <- ifelse(d$ferrovia %in% names(mapa_final), mapa_final[d$ferrovia], d$ferrovia)

  d
}

numero_rede_ferro <- function(x, campo) {
  n <- suppressWarnings(as.numeric(x))
  ausente <- is.na(x) | trimws(as.character(x)) %in% c("", "NA", "NaN")
  if (any(!ausente & (!is.finite(n) | n < 0)))
    stop("Volume inválido em ", campo, ". Valores devem ser toneladas não negativas.", call. = FALSE)
  n[ausente] <- NA_real_
  n
}

identificar_ferrovia <- function(tipo, nome) {
  siglas <- c("EFVM", "EFC", "MRS", "FCA", "FNSTN", "FNS", "RMN", "RMP", "RMS", "RMC", "RMO", "FTC", "FTL", "EFPO", "FIOL", "FICO", "VLI", "RUMO")
  rotulos_siglas <- ifelse(siglas == "FNSTN", "FNS",
                    ifelse(siglas == "RUMO", "Rumo - Outros", siglas))
  s <- toupper(iconv(paste(tipo, nome), to = "ASCII//TRANSLIT"))
  s[is.na(s)] <- ""
  out <- rep("Sem identificação", length(s))
  if (!length(s)) return(out)

  matriz_hits <- vapply(
    siglas,
    function(k) grepl(paste0("(^|[^A-Z])", k, "([^A-Z]|$)"), s),
    logical(length(s))
  )
  if (is.null(dim(matriz_hits))) matriz_hits <- matrix(matriz_hits, nrow = length(s))

  tem_sigla <- rowSums(matriz_hits) > 0L
  if (any(tem_sigla)) {
    out[tem_sigla] <- apply(matriz_hits[tem_sigla, , drop = FALSE], 1, function(hit) {
      paste(unique(rotulos_siglas[hit]), collapse = " / ")
    })
  }

  sem_sigla <- !tem_sigla
  if (any(sem_sigla)) {
    trans <- sem_sigla & grepl("TRANSNORDESTINA", s)
    out[trans] <- "Transnordestina"
    fns_ext <- sem_sigla & !trans & grepl("NORTE.?SUL", s)
    out[fns_ext] <- "FNS"
  }
  out
}

arquivo_rede_ferro <- function(pasta, id) {
  # Cadastro opcional. Se a referência cadastrada ficar desatualizada,
  # tenta automaticamente o único GeoPackage existente na pasta do cenário.
  manual <- file.path(pasta, "01_cadastros", "redes_ferroviarias.csv")
  camada <- "links"
  caminho <- ""

  dir <- file.path(pasta, "02_cenarios", id, "01_brutos", "02_rede")

  resolver_absoluto <- function(x) {
    if (is.na(x) || !nzchar(trimws(as.character(x)))) return("")
    x <- trimws(as.character(x))
    if (!grepl("^([A-Za-z]:[/\\]|/|\\\\)", x)) x <- file.path(pasta, x)
    x
  }

  if (file.exists(manual)) {
    d <- ler_csv(manual, ";")
    checar_colunas(d, c("cenario_id", "arquivo", "camada"), "Cadastro de redes")

    d$cenario_id <- trimws(as.character(d$cenario_id))

    if (anyDuplicated(d$cenario_id))
      stop("Cenário duplicado em redes_ferroviarias.csv.", call. = FALSE)

    j <- match(id, d$cenario_id)

    if (!is.na(j)) {
      caminho_cadastrado <- resolver_absoluto(d$arquivo[j])

      if (!is.na(d$camada[j]) && nzchar(trimws(as.character(d$camada[j]))))
        camada <- trimws(as.character(d$camada[j]))

      # Usa o cadastro somente quando o arquivo realmente existe.
      if (nzchar(caminho_cadastrado) && file.exists(caminho_cadastrado)) {
        caminho <- caminho_cadastrado
      } else if (nzchar(caminho_cadastrado)) {
        warning(
          "GeoPackage cadastrado para ", id, " não foi encontrado: ",
          caminho_cadastrado,
          ". Tentando localizar automaticamente o GPKG da pasta do cenário.",
          call. = FALSE
        )
      }
    }
  }

  # Compatibilidade com cenários históricos.
  padrao <- c(
    base_13a = "BASE_13a_final.gpkg",
    meta_v01 = "META-V01_final.gpkg"
  )

  if (!nzchar(caminho) &&
      id %in% names(padrao) &&
      file.exists(file.path(dir, padrao[id]))) {
    caminho <- file.path(dir, padrao[id])
  }

  # Fallback estrutural: se o cadastro estiver ausente/desatualizado,
  # usa automaticamente o único .gpkg da pasta.
  if (!nzchar(caminho)) {
    opcoes <- list.files(
      dir,
      pattern = "\\.gpkg$",
      full.names = TRUE,
      ignore.case = TRUE
    )

    if (length(opcoes) != 1L) {
      stop(
        "Não foi possível determinar a rede ferroviária de ", id, ". ",
        "Foram encontrados ", length(opcoes), " GeoPackages em ",
        dir, ". Se houver vários, indique o correto em ",
        "01_cadastros/redes_ferroviarias.csv.",
        call. = FALSE
      )
    }

    caminho <- opcoes[1]
  }

  if (!file.exists(caminho))
    stop("GeoPackage não encontrado: ", caminho, call. = FALSE)

  list(
    arquivo = normalizePath(caminho, winslash = "/"),
    camada = camada
  )
}

assinatura_ferro <- function(arquivos) {
  fi <- file.info(arquivos)
  paste(paste(arquivos, fi$size, as.numeric(fi$mtime), sep = ":"), collapse = "|")
}

gravar_cache_ferro <- function(objeto, arquivo) {
  dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("ferro_", tmpdir = dirname(arquivo))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(objeto, tmp, compress = TRUE)
  # Renomeia um arquivo fechado: leitores nunca abrem um RDS parcialmente copiado.
  # No Windows, retire a versão anterior antes de renomear; uma leitura nesse
  # intervalo simplesmente prepara o cache novamente.
  if (.Platform$OS.type == "windows" && file.exists(arquivo)) unlink(arquivo)
  if (!file.rename(tmp, arquivo)) stop("Não foi possível gravar: ", arquivo, call. = FALSE)
}

coordenadas_link_ferro <- function(g) {
  if (inherits(g, "LINESTRING")) return(as.matrix(g)[, 1:2, drop = FALSE])
  if (inherits(g, "MULTILINESTRING")) {
    partes <- lapply(g, function(z) rbind(as.matrix(z)[, 1:2, drop = FALSE], c(NA_real_, NA_real_)))
    return(do.call(rbind, partes))
  }
  stop("Geometria ferroviária deve ser LINESTRING ou MULTILINESTRING.", call. = FALSE)
}

nos_da_rede_ferro <- function(links, geometrias, origem) {
  ids <- unique(c(links$from, links$to))
  # Uma camada de nós evita pressupor a orientação das linhas exportadas.
  camadas <- sf::st_layers(origem$arquivo)$name
  candidatas <- camadas[tolower(camadas) %in% c("nodes", "nos", "nós")]
  if (length(candidatas)) {
    n <- sf::st_read(origem$arquivo, layer = candidatas[1], quiet = TRUE, int64_as_string = TRUE)
    col <- names(n)[toupper(names(n)) %in% c("NO", "NODENO", "NODE_NO")][1]
    if (!is.na(col) && !is.na(sf::st_crs(n)) && all(sf::st_geometry_type(n) == "POINT")) {
      n <- n[as.character(n[[col]]) %in% ids, , drop = FALSE]
      if (anyDuplicated(n[[col]])) stop("Nós duplicados na camada de nós.", call. = FALSE)
      xy <- sf::st_coordinates(sf::st_transform(n, 4326))
      return(data.frame(no = as.character(n[[col]]), long = xy[, 1], lat = xy[, 2],
        confiavel = TRUE, fonte = paste("Camada", candidatas[1]), stringsAsFactors = FALSE))
    }
  }
  extremos <- lapply(geometrias, function(x) x[which(is.finite(x[, 1]))[c(1, sum(is.finite(x[, 1])))], , drop = FALSE])
  candidatos <- rbind(data.frame(no = links$from, do.call(rbind, lapply(extremos, function(x) x[1, ]))),
                      data.frame(no = links$to, do.call(rbind, lapply(extremos, function(x) x[2, ]))))
  names(candidatos) <- c("no", "long", "lat")
  out <- lapply(split(candidatos, candidatos$no), function(x) {
    xy <- c(stats::median(x$long), stats::median(x$lat))
    desvio <- distancia_ferro_km(x$long, x$lat, xy[1], xy[2])
    data.frame(no = x$no[1], long = xy[1], lat = xy[2], confiavel = max(desvio) < .1,
      fonte = if (max(desvio) < .1) "Extremos da geometria; orientação presumida" else "Extremos incompatíveis; ajuste necessário")
  })
  do.call(rbind, out)
}

distancia_ferro_km <- function(lon1, lat1, lon2, lat2) {
  rad <- pi / 180
  a <- sin((lat2-lat1)*rad/2)^2 + cos(lat1*rad)*cos(lat2*rad)*sin((lon2-lon1)*rad/2)^2
  6371.0088 * 2 * asin(pmin(1, sqrt(a)))
}

importar_rede_ferro <- function(pasta, id, forcar = FALSE) {
  origem <- arquivo_rede_ferro(pasta, id)
  arq_prod <- file.path(pasta, "01_cadastros", "produtos_portuarios.csv")
  arq_assoc <- file.path(pasta, "01_cadastros", "associacao_links_ferrovias.csv")
  arquivos_assinatura <- c(origem$arquivo, arq_prod)
  if (file.exists(arq_assoc)) arquivos_assinatura <- c(arquivos_assinatura, arq_assoc)
  assinatura <- paste(
    versao_cache_ferro,
    assinatura_ferro(arquivos_assinatura),
    origem$camada
  )
  cache <- file.path(pasta, "02_cenarios", id, "02_processados", "rede_ferroviaria.rds")
  if (!forcar && file.exists(cache)) {
    anterior <- tryCatch(readRDS(cache), error = function(e) NULL)
    if (!is.null(anterior) && identical(anterior$assinatura, assinatura)) return(anterior)
  }
  if (!requireNamespace("sf", quietly = TRUE)) stop("Instale sf executando scripts/03_instalar_pacotes.R.", call. = FALSE)
  camada_sql <- gsub('"', '""', origem$camada, fixed = TRUE)
  consulta <- paste0('SELECT * FROM "', camada_sql, '" WHERE CAST("GTYPE" AS INTEGER) = 2')
  z <- sf::st_read(origem$arquivo, query = consulta, quiet = TRUE, int64_as_string = TRUE)
  checar_colunas(z, c("NO", "FROMNODENO", "TONODENO", "GTYPE", "T_TOTAL", "LINK_NAME", "LINK_TYPE"), paste("Rede", id))
  if (!nrow(z)) stop("A camada links não contém GTYPE = 2.", call. = FALSE)
  if (is.na(sf::st_crs(z))) stop("GeoPackage sem sistema de coordenadas declarado. Defina o CRS correto no SIG antes de importar.", call. = FALSE)
  if (any(sf::st_is_empty(z))) stop("Há geometrias vazias entre os links ferroviários.", call. = FALSE)
  z <- sf::st_transform(z, 4326)
  attrs <- sf::st_drop_geometry(z)
  produtos <- produtos_rede_ferro(pasta)
  chave_produto <- normalizar_ferro(produtos$produto)
  chave_produto[produtos$produto_id == "103"] <- "cafechamate"
  indices <- match(chave_produto, normalizar_ferro(names(attrs)))
  campos <- setNames(names(attrs)[indices], produtos$produto_id)
  campos <- campos[!is.na(campos)]
  d <- data.frame(no = as.character(attrs$NO), from = as.character(attrs$FROMNODENO), to = as.character(attrs$TONODENO),
    link_name = texto(attrs$LINK_NAME, "Sem nome"), link_type = texto(attrs$LINK_TYPE, "Sem tipo"),
    typeno = if ("TYPENO" %in% names(attrs)) as.character(attrs$TYPENO) else rep(NA_character_, nrow(attrs)), stringsAsFactors = FALSE)
  if (any(is.na(d$no) | is.na(d$from) | is.na(d$to) | !nzchar(d$no) | !nzchar(d$from) | !nzchar(d$to)))
    stop("NO, FROMNODENO e TONODENO devem estar preenchidos.", call. = FALSE)
  d$chave <- paste(d$no, d$from, d$to, sep = "|")
  menor <- no_menor_ferro(d$from, d$to)
  d$fisico <- paste(d$no, ifelse(menor, d$from, d$to), ifelse(menor, d$to, d$from), sep = "|")
  if (anyDuplicated(d$chave)) stop("Chave NO + FROMNODENO + TONODENO duplicada. Confira a camada links.", call. = FALSE)

  cadastro_ferro <- cadastro_links_ferro(pasta)
  d <- aplicar_cadastro_links_ferro(d, cadastro_ferro)

  n_cadastro <- sum(d$fonte_ferrovia == "Cadastro NO/FROM/TO")
  n_fallback <- sum(d$fonte_ferrovia == "Automático por nome")
  n_sem <- sum(d$fonte_ferrovia == "Sem identificação")

  message(
    "[Ferrovias · ", id, "] ",
    "links GTYPE=2: ", nrow(d),
    " | cadastro NO/FROM/TO: ", n_cadastro,
    " | fallback por nome: ", n_fallback,
    " | sem identificação: ", n_sem
  )
  # ADICIONE ESTA LINHA AQUI
  faltantes <- d[d$fonte_ferrovia == "Automático por nome", c("no", "from", "to", "link_name", "ferrovia")]
  if (nrow(faltantes) > 0) {
    arquivo_faltantes <- file.path(pasta, "01_cadastros", paste0("links_faltantes_", id, ".csv"))
    write.csv2(faltantes, arquivo_faltantes, row.names = FALSE, fileEncoding = "UTF-8")
    message("Atenção: ", nrow(faltantes), " links não achados no CSV. Tabela salva em: ", arquivo_faltantes)
  }

  if (n_sem > 0) {
    sem_id <- unique(d[d$fonte_ferrovia == "Sem identificação",
                       c("no", "from", "to", "link_name", "link_type"), drop = FALSE])
    arquivo_sem <- file.path(pasta, "01_cadastros", paste0("links_sem_identificacao_", id, ".csv"))
    write.csv2(sem_id, arquivo_sem, row.names = FALSE, fileEncoding = "UTF-8")
    message(
      "[Ferrovias · ", id, "] ",
      nrow(sem_id),
      " link(s) continuam sem identificação (lista salva em ", arquivo_sem, "). ",
      "Eles permanecem no painel como 'Sem identificação'."
    )
  }

  d$km <- as.numeric(sf::st_length(z)) / 1000
  if (any(!is.finite(d$km) | d$km <= 0)) stop("Há links com comprimento nulo ou inválido.", call. = FALSE)
  d$TOTAL <- numero_rede_ferro(attrs$T_TOTAL, "T_TOTAL")
  for (g in grupos_ferro) d[[paste0("G_", g)]] <- if (paste0("T_", g) %in% names(attrs))
    numero_rede_ferro(attrs[[paste0("T_", g)]], paste0("T_", g)) else rep(NA_real_, nrow(d))
  for (p in produtos$produto_id) d[[paste0("P_", p)]] <- if (p %in% names(campos))
    numero_rede_ferro(attrs[[campos[p]]], campos[p]) else rep(NA_real_, nrow(d))
  geometrias <- lapply(sf::st_geometry(z), coordenadas_link_ferro)
  nos <- nos_da_rede_ferro(d, geometrias, origem)
  saida <- list(cenario_id = id, assinatura = assinatura, origem = origem, importado_em = Sys.time(),
    links = d, geometrias = geometrias, nos = nos, produtos = produtos,
    produtos_disponiveis = names(campos), grupos_disponiveis = grupos_ferro[paste0("T_", grupos_ferro) %in% names(attrs)])
  gravar_cache_ferro(saida, cache)
  saida
}

carregar_redes_ferro <- function(pasta, ids) {
  redes <- list(); problemas <- character()
  for (id in ids) {
    r <- tryCatch(importar_rede_ferro(pasta, id), error = function(e) e)
    if (inherits(r, "error")) problemas[id] <- conditionMessage(r) else redes[[id]] <- r
  }
  list(redes = redes, problemas = problemas)
}

# Grupos e produtos são filtros de união; grupos selecionados e produtos
# individuais de outros grupos são somados sem contar o mesmo produto duas vezes.
selecoes_ferro <- function(x) {
  x <- unique(as.character(x))
  x[!is.na(x) & nzchar(x) & x != "Todos"]
}

campo_volume_ferro <- function(grupo = character(), produto = character(), cadastro = NULL) {
  grupos <- selecoes_ferro(grupo)
  produtos <- selecoes_ferro(produto)
  
  if (!length(grupos) && !length(produtos)) return("TOTAL")
  
  if (!is.null(cadastro) && nrow(cadastro) && length(grupos) && length(produtos)) {
    produtos <- setdiff(produtos, cadastro$produto_id[cadastro$perfil %in% grupos])
  }
  
  # CORREÇÃO AQUI: Só adiciona o prefixo se a lista não estiver vazia
  colunas <- c()
  if (length(grupos)) {
    colunas <- c(colunas, paste0("G_", grupos))
  }
  if (length(produtos)) {
    colunas <- c(colunas, paste0("P_", produtos))
  }
  
  unique(colunas)
}

campo_disponivel_ferro <- function(rede, campos) {
  if (is.null(rede)) return(FALSE)
  all(vapply(campos, function(campo) {
    campo %in% names(rede$links) &&
      (campo == "TOTAL" ||
       (startsWith(campo, "P_") && substring(campo, 3) %in% rede$produtos_disponiveis) ||
       (startsWith(campo, "G_") && substring(campo, 3) %in% rede$grupos_disponiveis))
  }, logical(1)))
}


agrupar_links_ferro <- function(rede, campo, ferrovia = "Todos", sentido = "Todos") {
  d <- rede$links
  if (length(selecoes_ferro(ferrovia))) d <- d[corresponde_ferrovia(d$ferrovia, ferrovia), , drop = FALSE]
  # Um sentido reprodutível entre versões, mesmo quando a ordem de exportação muda.
  if (length(selecoes_ferro(sentido)) == 1L) {
    if ("Menor → maior nó" %in% sentido) d <- d[no_menor_ferro(d$from, d$to), , drop = FALSE]
    if ("Maior → menor nó" %in% sentido) d <- d[no_menor_ferro(d$to, d$from), , drop = FALSE]
  }
  if (!nrow(d)) return(data.frame(fisico = character(), no = character(), from = character(), to = character(),
    link_name = character(), link_type = character(), ferrovia = character(), km = numeric(), valor = numeric(), tku = numeric(), presente = logical()))
  ix <- split(seq_len(nrow(d)), d$fisico)
  soma <- function(x) if (any(!is.finite(x))) NA_real_ else sum(x)
  do.call(rbind, lapply(ix, function(i) {
    a <- d[i[1], c("fisico", "no", "from", "to", "link_name", "link_type", "ferrovia", "km"), drop = FALSE]
    if (!no_menor_ferro(a$from, a$to)) { tmp <- a$from; a$from <- a$to; a$to <- tmp }
    campos_ok <- length(campo) > 0L && all(campo %in% names(d)) && campo_disponivel_ferro(rede, campo)
    if (campos_ok) {
      v <- rowSums(as.matrix(d[i, campo, drop = FALSE]))
      a$valor <- soma(v)
      a$tku <- soma(v * d$km[i])
    } else {
      a$valor <- NA_real_
      a$tku <- NA_real_
    }
    a$presente <- TRUE
    a
  }))
}

comparar_links_ferro <- function(redes, ids, referencia, cadastro, campo, ferrovia = "Todos", sentido = "Todos") {
  partes <- lapply(redes[intersect(ids, names(redes))], agrupar_links_ferro, campo = campo, ferrovia = ferrovia, sentido = sentido)
  metadados <- if (length(partes)) do.call(rbind, partes) else NULL
  if (is.null(metadados) || !nrow(metadados)) return(data.frame())
  metadados <- metadados[!duplicated(metadados$fisico), c("fisico", "no", "from", "to", "link_name", "link_type", "ferrovia", "km"), drop = FALSE]
  out <- lapply(ids, function(id) {
    d <- metadados; a <- partes[[id]]; j <- if (!is.null(a)) match(d$fisico, a$fisico) else rep(NA_integer_, nrow(d))
    d$cenario_id <- id
    disponivel <- id %in% names(redes) && campo_disponivel_ferro(redes[[id]], campo)
    j_rede <- if (id %in% names(redes)) match(d$fisico, redes[[id]]$links$fisico) else rep(NA_integer_, nrow(d))
    d$presente <- if (id %in% names(redes)) !is.na(j_rede) else rep(NA, nrow(d))
    d$no_recorte <- if (id %in% names(redes)) !is.na(j) else rep(NA, nrow(d))
    d$valor <- d$tku <- rep(NA_real_, nrow(d))
    if (disponivel) {
      d$valor <- ifelse(is.na(j), 0, a$valor[j]); d$tku <- ifelse(is.na(j), 0, a$tku[j])
    }
    if (id %in% names(redes)) {
      ok <- !is.na(j_rede)
      for (c in c("link_name", "link_type", "ferrovia", "km")) d[[c]][ok] <- redes[[id]]$links[[c]][j_rede[ok]]
    }
    d$km[is.na(j_rede)] <- NA_real_
    d$link_name[is.na(j_rede)] <- if (id %in% names(redes)) "Trecho ausente nesta versão" else "Rede indisponível"
    d$link_type[is.na(j_rede)] <- NA_character_
    d
  })
  d <- do.call(rbind, out)
  ref <- d[d$cenario_id == referencia, , drop = FALSE]
  d$valor_referencia <- ref$valor[match(d$fisico, ref$fisico)]
  d$diferenca <- d$valor - d$valor_referencia
  d$variacao_pct <- ifelse(is.finite(d$valor_referencia) & d$valor_referencia > 0, 100*d$diferenca/d$valor_referencia, NA_real_)
  d$leitura <- ifelse(!is.finite(d$valor) | !is.finite(d$valor_referencia), "Sem dado comparável",
    ifelse(d$valor_referencia == 0 & d$valor > 0, "Novo fluxo ou trecho", ifelse(d$valor_referencia == 0, "Referência zero", "Comparável")))
  d$leitura[!is.na(d$presente) & !d$presente] <- "Trecho ausente nesta versão"
  fora <- !is.na(d$presente) & d$presente & !is.na(d$no_recorte) & !d$no_recorte
  d$leitura[fora & is.finite(d$valor)] <- "Fora do recorte de ferrovia/sentido nesta versão"
  d$categoria <- paste0("Link ", d$no, " · ", d$from, " ↔ ", d$to)
  d$cenario <- cadastro$nome[match(d$cenario_id, cadastro$cenario_id)]
  d
}

# Uma categoria por ferrovia, usando somente os trechos reais no recorte de
# cada versão. O maior TU é um indicador de carregamento, não o TU único OD.
resumir_ferrovias_modelo <- function(d, redes, ids, referencia, cadastro, campo) {
  if (!nrow(d)) return(data.frame())
  reais <- d[d$presente %in% TRUE & d$no_recorte %in% TRUE, , drop = FALSE]
  ferrovias <- sort(unique(reais$ferrovia))
  if (!length(ferrovias)) return(data.frame())
  out <- lapply(ids, function(id) {
    r <- redes[[id]]
    disponivel <- campo_disponivel_ferro(r, campo)
    do.call(rbind, lapply(ferrovias, function(f) {
      z <- reais[reais$cenario_id == id & reais$ferrovia == f, , drop = FALSE]
      completo <- disponivel && all(is.finite(z$valor))
      valor <- if (!completo) NA_real_ else if (nrow(z)) max(z$valor) else 0
      data.frame(cenario_id = id, ferrovia = f, categoria = f,
        valor = valor, links = if (is.null(r)) NA_integer_ else nrow(z),
        links_com_fluxo = if (completo) sum(z$valor > 0) else NA_integer_,
        leitura = if (is.null(r)) "Rede indisponível" else if (!completo) "Volume ausente ou incompleto" else
          if (!nrow(z)) "Ferrovia ausente neste recorte da versão" else "Maior TU entre os trechos da ferrovia",
        stringsAsFactors = FALSE)
    }))
  })
  a <- do.call(rbind, out)
  ref <- a[a$cenario_id == referencia, , drop = FALSE]
  a$valor_referencia <- ref$valor[match(a$ferrovia, ref$ferrovia)]
  a$diferenca <- a$valor - a$valor_referencia
  a$variacao_pct <- ifelse(is.finite(a$valor_referencia) & a$valor_referencia > 0,
    100 * a$diferenca / a$valor_referencia, NA_real_)
  a$cenario <- cadastro$nome[match(a$cenario_id, cadastro$cenario_id)]
  esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  nome_ref <- cadastro$nome[match(referencia, cadastro$cenario_id)]
  a$tooltip <- vapply(seq_len(nrow(a)), function(i) {
    z <- a[i, ]
    volume <- if (is.finite(z$valor)) paste0(num(z$valor, 2), " t") else "Sem dado disponível"
    dif <- if (is.finite(z$diferenca)) paste0(if (z$diferenca > 0) "+" else "", num(z$diferenca, 2), " t",
      if (is.finite(z$variacao_pct)) paste0(" · ", num(z$variacao_pct, 2), "%") else " · referência zero") else "Indisponível"
    paste0("<b>", esc(z$ferrovia), "</b><br>", esc(z$cenario), "<br><b>TU máximo: ", volume,
      "</b><br>Diferença vs. ", esc(nome_ref), ": ", dif, "<br>", esc(z$leitura),
      "<br>Trechos na ferrovia: ", z$links, "<br>O maior TU não equivale ao total único transportado.")
  }, character(1))
  a
}



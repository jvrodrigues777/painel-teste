# ==============================================================================
# 27_preparar_portos_cenario.R
# PORTOS - geração a partir da PRÓPRIA REDE do cenário
#
# Metodologia:
#   1) lê os links GTYPE = 12 do GPKG do cenário;
#   2) identifica o porto prioritariamente pelo LINK_TYPE do GPKG atual;
#   3) obtém o perfil pelas colunas T_CGC, T_CGNC, T_GL, T_GSA, T_GSM, T_OGSM;
#   4) obtém o sentido pela planilha sentido_porto.xlsx;
#   5) seleciona um único link por porto + perfil + sentido,
#      usando o maior fluxo do próprio cenário;
#   6) gera portos.csv e portos_produtos.csv;
#   7) preserva IDs/UF da Base 13A quando o nome do porto coincide.
#
# NÃO herda NO/FROM/TO da Base 13A.
# ==============================================================================

RAIZ_PAINEL <- getOption(
  "pnl2050.pasta",
  "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
)

CENARIO_ID <- getOption(
  "pnl2050.cenario_id",
  Sys.getenv("PNL_CENARIO_ID", unset = "")
)

if (!nzchar(CENARIO_ID)) {
  stop("Defina options(pnl2050.cenario_id=...) ou PNL_CENARIO_ID.", call. = FALSE)
}

if (!grepl("^[a-z0-9_]+$", CENARIO_ID)) {
  stop("CENARIO_ID deve usar somente letras minúsculas, números e _.", call. = FALSE)
}

pacotes <- c("DBI", "RSQLite", "readxl", "dplyr", "tidyr", "stringr", "stringi")

faltam_pacotes <- pacotes[
  !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
]

if (length(faltam_pacotes)) {
  stop(
    "Pacotes ausentes: ",
    paste(faltam_pacotes, collapse = ", "),
    call. = FALSE
  )
}

perfis <- c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")

# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  x[x %in% c("", "-", "—", "n/a", "N/A", "NA")] <- NA_character_
  padrao_br <- "^[-+]?\\d{1,3}(\\.\\d{3})*,\\d+$"
  padrao_en <- "^[-+]?\\d{1,3}(,\\d{3})*\\.\\d+$"
  x <- ifelse(grepl(padrao_br, x), gsub("\\.", "", x), x)
  x <- ifelse(grepl(padrao_en, x), gsub(",", "", x), x)
  x <- gsub(",", ".", x)
  suppressWarnings(as.numeric(x))
}

normalizar_texto <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- tolower(x)
  x <- trimws(x)
  x
}

normalizar_campo <- function(x) {
  gsub("[^a-z0-9]", "", normalizar_texto(x))
}

normalizar_nomes_colunas <- function(x) {
  x <- normalizar_texto(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

limpar_nome_porto <- function(x) {
  resultado <- as.character(x)
  
  # IMPORTANTE:
  # usar [[:space:]] em vez de \\s.
  # No padrão anterior, [_\\s]* com ignore.case = TRUE podia consumir
  # o "S" inicial após "Porto_", gerando Santos -> antos,
  # Salvador -> alvador, São -> ão etc.
  resultado <- sub(
    "^[[:space:]]*Transbordo[[:space:]]+Porto[[:space:]_]*",
    "",
    resultado,
    ignore.case = TRUE
  )
  
  resultado <- sub(
    "_(CGC|CGNC|GL|GSA|GSM|OGSM|TOTAL)$",
    "",
    resultado,
    ignore.case = TRUE
  )
  
  resultado <- gsub("_+", " ", resultado)
  resultado <- gsub("\\s+", " ", resultado)
  resultado <- trimws(resultado)
  resultado[resultado == ""] <- NA_character_
  
  resultado
}

ler_csv_auto <- function(arq) {
  if (!file.exists(arq)) {
    stop("Arquivo ausente: ", arq, call. = FALSE)
  }
  
  tentativas <- list(
    function() read.csv(
      arq,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    ),
    function() read.csv2(
      arq,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    )
  )
  
  for (f in tentativas) {
    z <- tryCatch(f(), error = function(e) NULL)
    if (is.data.frame(z) && ncol(z) > 1L) return(z)
  }
  
  stop("Não foi possível ler: ", arq, call. = FALSE)
}

achar_gpkg <- function() {
  pasta <- file.path(
    RAIZ_PAINEL,
    "02_cenarios",
    CENARIO_ID,
    "01_brutos",
    "02_rede"
  )
  
  arqs <- list.files(
    pasta,
    pattern = "\\.gpkg$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(arqs) != 1L) {
    stop(
      "Esperava exatamente 1 GPKG em ", pasta,
      ". Encontrados: ", length(arqs),
      call. = FALSE
    )
  }
  
  normalizePath(arqs[1], winslash = "/")
}

achar_sentido_porto <- function() {
  
  candidatos_preferidos <- c(
    file.path(RAIZ_PAINEL, "01_cadastros", "sentido_porto.xlsx"),
    file.path(RAIZ_PAINEL, "01_cadastros", "portos", "sentido_porto.xlsx"),
    file.path(RAIZ_PAINEL, "01_entradas", "03_arquivos_apoio", "portos", "sentido_porto.xlsx"),
    file.path(RAIZ_PAINEL, "sentido_porto.xlsx")
  )
  
  hit <- candidatos_preferidos[file.exists(candidatos_preferidos)]
  
  if (length(hit)) {
    return(normalizePath(hit[1], winslash = "/"))
  }
  
  todos <- list.files(
    RAIZ_PAINEL,
    pattern = "^sentido_porto\\.xlsx$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  todos <- todos[
    !grepl(
      "[/\\\\](?:_old|backup|backups|04_exportacoes)[/\\\\]",
      todos,
      ignore.case = TRUE,
      perl = TRUE
    )
  ]
  
  todos <- unique(todos)
  
  if (length(todos) == 1L) {
    return(normalizePath(todos[1], winslash = "/"))
  }
  
  if (!length(todos)) {
    stop(
      "sentido_porto.xlsx não foi encontrado dentro do painel. ",
      "Copie a planilha de apoio para 01_cadastros/portos/sentido_porto.xlsx.",
      call. = FALSE
    )
  }
  
  stop(
    "Foram encontrados vários sentido_porto.xlsx. ",
    "Mantenha o arquivo oficial em 01_cadastros/portos/sentido_porto.xlsx. Candidatos: ",
    paste(todos, collapse = " | "),
    call. = FALSE
  )
}

pick_col <- function(nomes_originais, alternativas) {
  nm <- normalizar_nomes_colunas(nomes_originais)
  alt <- normalizar_nomes_colunas(alternativas)
  j <- match(alt, nm)
  j <- j[!is.na(j)]
  if (!length(j)) return(NA_character_)
  nomes_originais[j[1]]
}

# ------------------------------------------------------------------------------
# Entradas
# ------------------------------------------------------------------------------

cat("\n============================================================\n")
cat("PORTOS - ", CENARIO_ID, "\n", sep = "")
cat("METODOLOGIA: REDE PRÓPRIA DO CENÁRIO\n")
cat("============================================================\n")

gpkg <- achar_gpkg()
xlsx_sentido <- achar_sentido_porto()

cat("GPKG: ", gpkg, "\n", sep = "")
cat("Sentido: ", xlsx_sentido, "\n", sep = "")

# ------------------------------------------------------------------------------
# Planilha de sentido
# ------------------------------------------------------------------------------

sentidos_raw <- readxl::read_excel(xlsx_sentido)
names(sentidos_raw) <- normalizar_nomes_colunas(names(sentidos_raw))

col_no_sent   <- pick_col(names(sentidos_raw), c("no"))
col_from_sent <- pick_col(
  names(sentidos_raw),
  c("fromnodeno", "from_node_no", "from_node", "fromnode_no", "fromnode")
)
col_to_sent <- pick_col(
  names(sentidos_raw),
  c("tonodeno", "to_node_no", "to_node", "tonode_no", "tonode")
)
col_sent <- pick_col(
  names(sentidos_raw),
  c("sentido", "id_sentido", "sentido_id", "sentido_portuario")
)

if (any(is.na(c(col_no_sent, col_from_sent, col_to_sent, col_sent)))) {
  stop(
    "sentido_porto.xlsx precisa possuir NO, FROMNODENO, TONODENO e SENTIDO.",
    call. = FALSE
  )
}

normalizar_sentido <- function(x) {
  z <- toupper(trimws(as.character(x)))
  r <- suppressWarnings(as.integer(z))
  r[z %in% c("EMBARQUE", "EMBARCANDO", "E")] <- 0L
  r[z %in% c("DESEMBARQUE", "DESEMBARCANDO", "D")] <- 1L
  r[!r %in% c(0L, 1L)] <- NA_integer_
  r
}

mapa_sentido <- data.frame(
  no = trimws(as.character(sentidos_raw[[col_no_sent]])),
  fromno = trimws(as.character(sentidos_raw[[col_from_sent]])),
  tono = trimws(as.character(sentidos_raw[[col_to_sent]])),
  id_sentido = normalizar_sentido(sentidos_raw[[col_sent]]),
  stringsAsFactors = FALSE
)

mapa_sentido <- mapa_sentido[
  nzchar(mapa_sentido$no) &
    nzchar(mapa_sentido$fromno) &
    nzchar(mapa_sentido$tono),
  ,
  drop = FALSE
]

mapa_sentido$key <- paste(
  mapa_sentido$no,
  mapa_sentido$fromno,
  mapa_sentido$tono,
  sep = "|"
)

conflitos <- aggregate(
  mapa_sentido$id_sentido,
  list(key = mapa_sentido$key),
  function(x) length(unique(x[!is.na(x)]))
)

if (any(conflitos$x > 1L)) {
  stop(
    "Existem links com mais de um sentido na planilha sentido_porto.xlsx.",
    call. = FALSE
  )
}

mapa_sentido <- mapa_sentido[
  !duplicated(mapa_sentido$key),
  c("key", "id_sentido"),
  drop = FALSE
]

# ------------------------------------------------------------------------------
# GPKG - links GTYPE 12
# ------------------------------------------------------------------------------

ler_links_portuarios <- function(gpkg) {
  
  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = gpkg,
    flags = RSQLite::SQLITE_RO
  )
  
  on.exit(
    if (DBI::dbIsValid(con)) DBI::dbDisconnect(con),
    add = TRUE
  )
  
  tabelas <- DBI::dbListTables(con)
  
  layer <- tabelas[tolower(tabelas) == "links"][1]
  
  if (is.na(layer)) {
    stop("Camada/tabela links não encontrada no GPKG.", call. = FALSE)
  }
  
  campos <- DBI::dbListFields(con, layer)
  
  col_no <- pick_col(campos, c("NO"))
  col_from <- pick_col(campos, c("FROMNODENO"))
  col_to <- pick_col(campos, c("TONODENO"))
  col_gtype <- pick_col(campos, c("GTYPE"))
  col_nome <- pick_col(
    campos,
    c(
      "LINK_TYPE",
      "LINKTYPE_NAME",
      "LINK_TYPE_NAME",
      "LINKTYPENAME",
      "LINK_NAME",
      "LINKNAME"
    )
  )
  
  obrig <- c(col_no, col_from, col_to, col_gtype, col_nome)
  
  if (any(is.na(obrig))) {
    stop(
      "Não foi possível identificar NO/FROMNODENO/TONODENO/GTYPE/",
      "LINK_TYPE (ou campo legado equivalente) no GPKG.\nCampos disponíveis: ",
      paste(campos, collapse = ", "),
      call. = FALSE
    )
  }
  
  # Totais por grupo
  campos_grupo <- setNames(
    rep(NA_character_, length(perfis)),
    perfis
  )
  
  for (g in perfis) {
    j <- match(
      normalizar_campo(paste0("T_", g)),
      normalizar_campo(campos)
    )
    if (!is.na(j)) campos_grupo[g] <- campos[j]
  }
  
  if (anyNA(campos_grupo)) {
    stop(
      "GPKG sem campos de grupo: ",
      paste(names(campos_grupo)[is.na(campos_grupo)], collapse = ", "),
      call. = FALSE
    )
  }
  
  # Produtos cadastrados
  arq_prod <- file.path(
    RAIZ_PAINEL,
    "01_cadastros",
    "produtos_portuarios.csv"
  )
  
  produtos <- ler_csv_auto(arq_prod)
  
  if (!all(c("produto_id", "produto", "perfil") %in% names(produtos))) {
    stop(
      "produtos_portuarios.csv precisa ter produto_id, produto e perfil.",
      call. = FALSE
    )
  }
  
  produtos$produto_id <- trimws(as.character(produtos$produto_id))
  produtos$produto <- trimws(as.character(produtos$produto))
  produtos$perfil <- toupper(trimws(as.character(produtos$perfil)))
  
  produtos <- produtos[
    produtos$perfil %in% perfis,
    c("produto_id", "produto", "perfil"),
    drop = FALSE
  ]
  
  campo_prod <- setNames(
    rep(NA_character_, nrow(produtos)),
    produtos$produto_id
  )
  
  nc <- normalizar_campo(campos)
  
  for (i in seq_len(nrow(produtos))) {
    
    pid <- produtos$produto_id[i]
    
    candidatos <- c(
      pid,
      paste0("T_", pid),
      paste0("P_", pid),
      paste0("T", pid),
      paste0("P", pid),
      produtos$produto[i]
    )
    
    jj <- match(
      normalizar_campo(candidatos),
      nc
    )
    
    jj <- jj[!is.na(jj)]
    
    if (length(jj)) {
      campo_prod[pid] <- campos[jj[1]]
    }
  }
  
  # --- Fix 1: overrides explícitos para nomes divergentes entre cadastro e GPKG ---
  overrides_produto <- c(
    "103" = "Café, Chá, Mate"   # cadastro: "Café, chá, mate e especiarias"
  )
  
  for (pid in names(overrides_produto)) {
    j <- match(overrides_produto[pid], campos)
    if (!is.na(j)) campo_prod[pid] <- campos[j]
  }
  # -------------------------------------------------------------------------------
  
  selecionar <- unique(
    c(
      col_no,
      col_from,
      col_to,
      col_gtype,
      col_nome,
      unname(campos_grupo),
      unname(campo_prod[!is.na(campo_prod)])
    )
  )
  
  qid <- function(x) {
    as.character(DBI::dbQuoteIdentifier(con, x))
  }
  
  sql <- paste0(
    "SELECT ",
    paste(qid(selecionar), collapse = ", "),
    " FROM ",
    qid(layer),
    " WHERE CAST(",
    qid(col_gtype),
    " AS INTEGER) = 12"
  )
  
  d <- DBI::dbGetQuery(con, sql)
  
  if (!nrow(d)) {
    stop("Nenhum link GTYPE = 12 encontrado no cenário.", call. = FALSE)
  }
  
  # Padroniza os campos estruturais
  names(d)[match(col_no, names(d))] <- "no"
  names(d)[match(col_from, names(d))] <- "fromno"
  names(d)[match(col_to, names(d))] <- "tono"
  names(d)[match(col_nome, names(d))] <- "link_porto_nome"
  
  d$no <- trimws(as.character(d$no))
  d$fromno <- trimws(as.character(d$fromno))
  d$tono <- trimws(as.character(d$tono))
  d$link_porto_nome <- trimws(as.character(d$link_porto_nome))
  
  list(
    links = d,
    campos_grupo = campos_grupo,
    produtos = produtos,
    campo_prod = campo_prod
  )
}

obj <- ler_links_portuarios(gpkg)

links <- obj$links
campos_grupo <- obj$campos_grupo
produtos <- obj$produtos
campo_prod <- obj$campo_prod

cat("Links GTYPE 12 encontrados: ", nrow(links), "\n", sep = "")

# ------------------------------------------------------------------------------
# Nome e sentido
# ------------------------------------------------------------------------------

links$porto_nome <- limpar_nome_porto(links$link_porto_nome)

cat(
  "Nomes de porto identificados no campo de nome da rede: ",
  length(unique(links$porto_nome[!is.na(links$porto_nome) & nzchar(links$porto_nome)])),
  "\n",
  sep = ""
)

if (all(is.na(links$porto_nome) | !nzchar(links$porto_nome))) {
  stop(
    "Nenhum nome de porto foi identificado em LINK_TYPE para os links GTYPE = 12.",
    call. = FALSE
  )
}

links$porto_key <- normalizar_texto(links$porto_nome)

links$key <- paste(
  links$no,
  links$fromno,
  links$tono,
  sep = "|"
)

links$id_sentido <- mapa_sentido$id_sentido[
  match(links$key, mapa_sentido$key)
]

links$sentido <- ifelse(
  is.na(links$id_sentido),
  "Não identificado",
  ifelse(
    links$id_sentido == 0L,
    "Embarcando",
    "Desembarcando"
  )
)

links <- links[
  !is.na(links$porto_nome) &
    nzchar(links$porto_nome),
  ,
  drop = FALSE
]

# ------------------------------------------------------------------------------
# Cadastro de IDs / UF
# ------------------------------------------------------------------------------

base_path <- file.path(
  RAIZ_PAINEL,
  "02_cenarios",
  "base_13a",
  "02_processados",
  "portos.csv"
)

base <- if (file.exists(base_path)) {
  ler_csv_auto(base_path)
} else {
  data.frame()
}

if (
  nrow(base) &&
  all(c("porto_id", "porto_nome", "uf", "origem_uf") %in% names(base))
) {
  
  cadastro_base <- unique(
    base[
      c("porto_id", "porto_nome", "uf", "origem_uf")
    ]
  )
  
  cadastro_base$porto_key <- normalizar_texto(
    cadastro_base$porto_nome
  )
  
  # Se um nome tiver mais de um ID na base, não usa ID ambíguo.
  n_id <- aggregate(
    cadastro_base$porto_id,
    list(porto_key = cadastro_base$porto_key),
    function(x) length(unique(x))
  )
  
  validas <- n_id$porto_key[n_id$x == 1L]
  
  cadastro_base <- cadastro_base[
    cadastro_base$porto_key %in% validas,
    ,
    drop = FALSE
  ]
  
  cadastro_base <- cadastro_base[
    !duplicated(cadastro_base$porto_key),
    ,
    drop = FALSE
  ]
  
} else {
  
  cadastro_base <- data.frame(
    porto_id = character(),
    porto_nome = character(),
    uf = character(),
    origem_uf = character(),
    porto_key = character(),
    stringsAsFactors = FALSE
  )
}

nomes_cenario <- unique(
  links[c("porto_key", "porto_nome")]
)

nomes_cenario <- nomes_cenario[
  order(nomes_cenario$porto_key),
  ,
  drop = FALSE
]

jbase <- match(
  nomes_cenario$porto_key,
  cadastro_base$porto_key
)

nomes_cenario$porto_id <- ifelse(
  !is.na(jbase),
  as.character(cadastro_base$porto_id[jbase]),
  NA_character_
)

max_id <- suppressWarnings(
  max(as.numeric(cadastro_base$porto_id), na.rm = TRUE)
)

if (!is.finite(max_id)) max_id <- 0

novos <- which(is.na(nomes_cenario$porto_id))

if (length(novos)) {
  nomes_cenario$porto_id[novos] <- as.character(
    max_id + seq_along(novos)
  )
}

nomes_cenario$uf <- ifelse(
  !is.na(jbase),
  as.character(cadastro_base$uf[jbase]),
  "Não informada"
)

nomes_cenario$origem_uf <- ifelse(
  !is.na(jbase),
  as.character(cadastro_base$origem_uf[jbase]),
  ""
)

links$porto_id <- nomes_cenario$porto_id[
  match(links$porto_key, nomes_cenario$porto_key)
]

links$uf <- nomes_cenario$uf[
  match(links$porto_key, nomes_cenario$porto_key)
]

links$origem_uf <- nomes_cenario$origem_uf[
  match(links$porto_key, nomes_cenario$porto_key)
]

# ------------------------------------------------------------------------------
# Transformar grupos em linhas porto + perfil + sentido
# ------------------------------------------------------------------------------

partes <- vector("list", length(perfis))

for (i in seq_along(perfis)) {
  
  g <- perfis[i]
  campo <- unname(campos_grupo[g])
  
  z <- data.frame(
    porto_id = links$porto_id,
    porto_nome = links$porto_nome,
    uf = links$uf,
    origem_uf = links$origem_uf,
    perfil = g,
    sentido = links$sentido,
    id_sentido = links$id_sentido,
    no = links$no,
    fromno = links$fromno,
    tono = links$tono,
    tu = to_num(links[[campo]]),
    stringsAsFactors = FALSE
  )
  
  partes[[i]] <- z
}

portos_longo <- do.call(rbind, partes)

portos_longo$tu[is.na(portos_longo$tu)] <- 0

# Um único link por porto + perfil + sentido.
# Critério histórico: maior fluxo da própria rodada.
chave <- paste(
  portos_longo$porto_id,
  portos_longo$perfil,
  portos_longo$sentido,
  sep = "|"
)

ord <- order(
  chave,
  -portos_longo$tu,
  portos_longo$no,
  portos_longo$fromno,
  portos_longo$tono
)

portos_longo <- portos_longo[ord, , drop = FALSE]
chave_ord <- chave[ord]

portos_sel <- portos_longo[
  !duplicated(chave_ord),
  ,
  drop = FALSE
]

portos_saida <- portos_sel[
  c(
    "porto_id", "porto_nome", "uf", "origem_uf",
    "perfil", "sentido", "no", "fromno", "tono", "tu"
  )
]

# ------------------------------------------------------------------------------
# Produtos no MESMO ponto selecionado
# ------------------------------------------------------------------------------

link_key <- paste(
  links$no,
  links$fromno,
  links$tono,
  sep = "|"
)

sel_key <- paste(
  portos_sel$no,
  portos_sel$fromno,
  portos_sel$tono,
  sep = "|"
)

idx_link <- match(sel_key, link_key)

prod_partes <- list()
k <- 0L

for (i in seq_len(nrow(portos_sel))) {
  
  perfil_i <- portos_sel$perfil[i]
  
  prod_i <- produtos[
    produtos$perfil == perfil_i,
    ,
    drop = FALSE
  ]
  
  if (!nrow(prod_i)) next
  
  li <- idx_link[i]
  
  if (is.na(li)) next
  
  for (p in seq_len(nrow(prod_i))) {
    
    pid <- prod_i$produto_id[p]
    campo <- unname(campo_prod[pid])
    
    valor <- NA_real_
    
    if (
      length(campo) == 1L &&
      !is.na(campo) &&
      campo %in% names(links)
    ) {
      valor <- to_num(links[[campo]][li])
    }
    
    k <- k + 1L
    
    prod_partes[[k]] <- data.frame(
      porto_id = portos_sel$porto_id[i],
      porto_nome = portos_sel$porto_nome[i],
      uf = portos_sel$uf[i],
      origem_uf = portos_sel$origem_uf[i],
      perfil = perfil_i,
      sentido = portos_sel$sentido[i],
      no = portos_sel$no[i],
      fromno = portos_sel$fromno[i],
      tono = portos_sel$tono[i],
      produto_id = pid,
      produto = prod_i$produto[p],
      tu = ifelse(is.finite(valor), valor, 0),
      stringsAsFactors = FALSE
    )
  }
}

portos_produtos <- if (length(prod_partes)) {
  do.call(rbind, prod_partes)
} else {
  data.frame(
    porto_id = character(),
    porto_nome = character(),
    uf = character(),
    origem_uf = character(),
    perfil = character(),
    sentido = character(),
    no = character(),
    fromno = character(),
    tono = character(),
    produto_id = character(),
    produto = character(),
    tu = numeric(),
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Validações
# ------------------------------------------------------------------------------

if (!nrow(portos_saida)) {
  stop("Nenhum porto foi selecionado.", call. = FALSE)
}

if (anyDuplicated(
  portos_saida[
    c(
      "porto_id", "perfil", "sentido",
      "no", "fromno", "tono"
    )
  ]
)) {
  stop("portos.csv resultaria em chave duplicada.", call. = FALSE)
}

if (
  nrow(portos_produtos) &&
  anyDuplicated(
    portos_produtos[
      c(
        "no", "fromno", "tono",
        "perfil", "sentido", "produto_id"
      )
    ]
  )
) {
  stop("portos_produtos.csv resultaria em chave duplicada.", call. = FALSE)
}

# ------------------------------------------------------------------------------
# Backup
# ------------------------------------------------------------------------------

pasta_saida <- file.path(
  RAIZ_PAINEL,
  "02_cenarios",
  CENARIO_ID,
  "02_processados"
)

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

pasta_backup <- file.path(
  RAIZ_PAINEL,
  "04_exportacoes",
  "backup_portos",
  CENARIO_ID,
  stamp
)

atuais <- c(
  file.path(pasta_saida, "portos.csv"),
  file.path(pasta_saida, "portos_produtos.csv")
)

atuais <- atuais[file.exists(atuais)]

if (length(atuais)) {
  dir.create(
    pasta_backup,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  ok <- file.copy(
    atuais,
    pasta_backup,
    overwrite = FALSE
  )
  
  if (any(!ok)) {
    stop("Falha ao fazer backup dos portos atuais.", call. = FALSE)
  }
  
  cat("Backup anterior: ", pasta_backup, "\n", sep = "")
}

# ------------------------------------------------------------------------------
# Gravação
# ------------------------------------------------------------------------------

write.csv(
  portos_saida,
  file.path(pasta_saida, "portos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  portos_produtos,
  file.path(pasta_saida, "portos_produtos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# ------------------------------------------------------------------------------
# Auditoria
# ------------------------------------------------------------------------------

pasta_aud <- file.path(
  RAIZ_PAINEL,
  "02_cenarios",
  CENARIO_ID,
  "04_auditoria",
  "portos"
)

dir.create(
  pasta_aud,
  recursive = TRUE,
  showWarnings = FALSE
)

sem_sentido <- portos_saida[
  !is.na(portos_saida$sentido) &
    portos_saida$sentido == "Não identificado",
  ,
  drop = FALSE
]

produtos_sem_campo <- produtos[
  !produtos$produto_id %in% names(
    campo_prod[!is.na(campo_prod)]
  ),
  ,
  drop = FALSE
]

novos_portos <- nomes_cenario[
  is.na(jbase),
  ,
  drop = FALSE
]

write.csv(
  sem_sentido,
  file.path(pasta_aud, "portos_sem_sentido.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  produtos_sem_campo,
  file.path(pasta_aud, "produtos_sem_campo_na_rede.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  novos_portos,
  file.path(pasta_aud, "portos_novos_sem_cadastro_base.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

resumo <- data.frame(
  cenario_id = CENARIO_ID,
  links_gtype12 = nrow(links),
  portos_identificados = length(unique(portos_saida$porto_id)),
  registros_porto_perfil_sentido = nrow(portos_saida),
  registros_sem_sentido = nrow(sem_sentido),
  portos_novos = nrow(novos_portos),
  produtos_cadastrados = nrow(produtos),
  produtos_sem_campo = nrow(produtos_sem_campo),
  registros_portos_produtos = nrow(portos_produtos),
  stringsAsFactors = FALSE
)

write.csv(
  resumo,
  file.path(pasta_aud, "auditoria_portos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n============================================================\n")
cat("PORTOS - RESULTADO\n")
cat("============================================================\n")

print(resumo, row.names = FALSE)

cat("\nPORTOS: OK\n")
cat(
  "Arquivo: ",
  file.path(pasta_saida, "portos.csv"),
  "\n",
  sep = ""
)
cat(
  "Produtos: ",
  file.path(pasta_saida, "portos_produtos.csv"),
  "\n",
  sep = ""
)

if (nrow(sem_sentido) > 0) {
  warning(
    "Existem pontos portuários sem sentido identificado. ",
    "Confira 04_auditoria/portos/portos_sem_sentido.csv."
  )
}

if (nrow(produtos_sem_campo) > 0) {
  warning(
    "Existem produtos sem campo correspondente no GPKG. ",
    "Confira 04_auditoria/portos/produtos_sem_campo_na_rede.csv."
  )
}

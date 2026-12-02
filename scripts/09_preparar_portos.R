# ==============================================================================
# 09_preparar_portos.R
# Painel PNL2050 - preparação reproduzível de portos e produtos portuários
#
# Correções incorporadas:
#   1) não corta o S inicial de São / Santos / Salvador;
#   2) preserva nome bruto e cria nome limpo antes das associações;
#   3) usa um único NO por porto + perfil + sentido;
#   4) os produtos são lidos no MESMO ponto escolhido para o perfil;
#   5) São Luís é associado explicitamente ao Complexo de Itaqui/São Luís;
#   6) cria backups antes de substituir resultados;
#   7) processa todos os cenários ativos de 01_cadastros/cenarios.csv.
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(stringi)
  library(readxl)
  library(janitor)
})

# ------------------------------------------------------------------------------
# 0. LOCALIZAR RAIZ
# ------------------------------------------------------------------------------
localizar_raiz <- function() {
  candidatos <- unique(normalizePath(c(
    getwd(),
    file.path(getwd(), '..'),
    'S:/CGIP/Atividades_modelo/11a_painel_PNL2050'
  ), winslash = '/', mustWork = FALSE))
  for (p in candidatos) {
    if (file.exists(file.path(p, '01_cadastros', 'cenarios.csv')) &&
        dir.exists(file.path(p, '02_cenarios'))) return(p)
  }
  stop('Não localizei a raiz da 11a_painel_PNL2050.', call. = FALSE)
}

RAIZ <- localizar_raiz()
setwd(RAIZ)
cat('\nRAIZ:', RAIZ, '\n')

PERFIS <- c('CGC','CGNC','GL','GSA','GSM','OGSM')
PERFIS_TOTAL <- c(PERFIS, 'TOTAL')
TIMESTAMP <- format(Sys.time(), '%Y%m%d_%H%M%S')

# ------------------------------------------------------------------------------
# 1. FUNÇÕES BÁSICAS
# ------------------------------------------------------------------------------
normalizar <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ''
  x <- stringi::stri_trans_general(x, 'Latin-ASCII')
  x <- tolower(trimws(x))
  x <- gsub('[[:space:]]+', ' ', x)
  x
}

numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  z <- trimws(as.character(x))
  z[z %in% c('', 'NA', 'NaN', 'NULL', '-', '—')] <- NA_character_
  br <- grepl('^[-+]?\\d{1,3}(\\.\\d{3})*,\\d+$', z)
  en <- grepl('^[-+]?\\d{1,3}(,\\d{3})*\\.\\d+$', z)
  z[br] <- gsub('\\.', '', z[br])
  z[en] <- gsub(',', '', z[en])
  z <- gsub(',', '.', z)
  suppressWarnings(as.numeric(z))
}

limpar_nome_porto <- function(x) {
  z <- as.character(x)
  # IMPORTANTE: [[:space:]] em vez de \\s. Isso preserva o S inicial.
  z <- sub(
    '^[[:space:]]*Transbordo[[:space:]]+(Porto|IP4)[[:space:]_]*',
    '', z, ignore.case = TRUE
  )
  z <- sub('_(CGC|CGNC|GL|GSA|GSM|OGSM|TOTAL)$', '', z, ignore.case = TRUE)
  z <- gsub('_+', ' ', z)
  z <- trimws(z)
  z[z == ''] <- NA_character_
  z
}

normalizar_sentido <- function(x) {
  z <- toupper(trimws(as.character(x)))
  out <- rep(NA_character_, length(z))
  out[z %in% c('0','EMBARQUE','EMBARCANDO','E')] <- 'Embarcando'
  out[z %in% c('1','DESEMBARQUE','DESEMBARCANDO','D')] <- 'Desembarcando'
  out
}

pick <- function(nms, opcoes) {
  x <- intersect(opcoes, nms)
  if (length(x)) x[[1]] else NA_character_
}

primeiro_valido <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x)) x[[1]] else NA_character_
}

chave5 <- function(d) paste(d$no, d$fromno, d$tono, d$perfil, d$sentido, sep='|')

ler_csv_auto <- function(path) {
  if (!file.exists(path)) return(NULL)
  primeira <- readLines(path, n = 1, warn = FALSE, encoding = 'UTF-8')
  sep <- if (length(primeira) && lengths(regmatches(primeira, gregexpr(';', primeira, fixed=TRUE))) >
             lengths(regmatches(primeira, gregexpr(',', primeira, fixed=TRUE)))) ';' else ','
  read.table(path, header=TRUE, sep=sep, quote='"', comment.char='', check.names=FALSE,
             stringsAsFactors=FALSE, fileEncoding='UTF-8-BOM', na.strings=c('NA','NaN'))
}

salvar_csv <- function(d, path) {
  dir.create(dirname(path), recursive=TRUE, showWarnings=FALSE)
  write.csv(d, path, row.names=FALSE, na='', fileEncoding='UTF-8')
}

backup_se_existir <- function(path, pasta_backup) {
  if (!file.exists(path)) return(invisible(FALSE))
  dir.create(pasta_backup, recursive=TRUE, showWarnings=FALSE)
  ok <- file.copy(path, file.path(pasta_backup, basename(path)), overwrite=TRUE)
  if (!ok) stop('Falha ao criar backup de: ', path, call.=FALSE)
  invisible(TRUE)
}

# ------------------------------------------------------------------------------
# 2. CENÁRIOS ATIVOS E CADASTROS
# ------------------------------------------------------------------------------
cenarios <- read.table(
  file.path(RAIZ, '01_cadastros', 'cenarios.csv'),
  header=TRUE, sep=';', quote='"', comment.char='', check.names=FALSE,
  stringsAsFactors=FALSE, fileEncoding='UTF-8-BOM'
)
if (!all(c('cenario_id','ativo') %in% names(cenarios))) {
  stop('01_cadastros/cenarios.csv precisa ter cenario_id e ativo.', call.=FALSE)
}
ativos <- toupper(trimws(as.character(cenarios$ativo))) %in% c('SIM','TRUE','1')
ids <- as.character(cenarios$cenario_id[ativos])
ids <- ids[dir.exists(file.path(RAIZ, '02_cenarios', ids))]
if (!length(ids)) stop('Nenhum cenário ativo encontrado.', call.=FALSE)
cat('Cenários ativos:', paste(ids, collapse=', '), '\n')

cad_prod <- ler_csv_auto(file.path(RAIZ, '01_cadastros', 'produtos_portuarios.csv'))
if (is.null(cad_prod) || !all(c('produto_id','produto','perfil') %in% names(cad_prod))) {
  stop('Cadastro 01_cadastros/produtos_portuarios.csv inválido.', call.=FALSE)
}
cad_prod$produto_id <- trimws(as.character(cad_prod$produto_id))
cad_prod$produto <- trimws(as.character(cad_prod$produto))
cad_prod$perfil <- toupper(trimws(as.character(cad_prod$perfil)))

# equivalências explícitas e permanentes
arq_eq <- file.path(RAIZ, '01_cadastros', 'portos', 'equivalencias_complexos.csv')
eq <- ler_csv_auto(arq_eq)
if (is.null(eq)) stop('Arquivo de equivalências ausente: ', arq_eq, call.=FALSE)
for (cc in c('alias_modelo','complexo_nome','municipio_modelo','uf_complexo')) {
  if (!cc %in% names(eq)) stop('equivalencias_complexos.csv: falta coluna ', cc, call.=FALSE)
}
eq$alias_key <- normalizar(eq$alias_modelo)

# ------------------------------------------------------------------------------
# 3. SENTIDO PORTUÁRIO
# ------------------------------------------------------------------------------
arq_sent <- file.path(RAIZ, '01_cadastros', 'portos', 'sentido_porto.xlsx')
if (!file.exists(arq_sent)) stop('Não encontrei ', arq_sent, call.=FALSE)
sent0 <- readxl::read_xlsx(arq_sent) |> janitor::clean_names()
nm <- names(sent0)
c_no <- pick(nm, c('no'))
c_from <- pick(nm, c('fromnodeno','fromno','from_node_no','fromnode'))
c_to <- pick(nm, c('tonodeno','tono','to_node_no','tonode'))
c_sent <- pick(nm, c('sentido','id_sentido','sentido_id'))
if (any(is.na(c(c_no,c_from,c_to,c_sent)))) {
  stop('sentido_porto.xlsx precisa conter NO, FROMNO/FROMNODENO, TONO/TONODENO e SENTIDO.', call.=FALSE)
}
sentidos <- sent0 |>
  transmute(
    no = as.numeric(.data[[c_no]]),
    fromno = as.numeric(.data[[c_from]]),
    tono = as.numeric(.data[[c_to]]),
    sentido = normalizar_sentido(.data[[c_sent]])
  ) |>
  filter(!is.na(no), !is.na(fromno), !is.na(tono)) |>
  distinct()

conf <- sentidos |>
  filter(!is.na(sentido)) |>
  count(no, fromno, tono, name='n') |>
  filter(n > 1)
if (nrow(conf)) stop('Há links com sentidos conflitantes em sentido_porto.xlsx.', call.=FALSE)

sentidos <- sentidos |>
  group_by(no,fromno,tono) |>
  summarise(sentido=primeiro_valido(sentido), .groups='drop')

# ------------------------------------------------------------------------------
# 4. LEITURA FLEXÍVEL DOS BRUTOS
# ------------------------------------------------------------------------------
achar_tabela_fluxo <- function(con) {
  for (tb in dbListTables(con)) {
    cols <- tolower(dbListFields(con, tb))
    if (all(c('no','fromnodeno','tonodeno') %in% cols) && any(grepl('^t_', cols))) return(tb)
  }
  NA_character_
}

ler_sqlite_fluxo <- function(path) {
  con <- dbConnect(SQLite(), path)
  on.exit(dbDisconnect(con), add=TRUE)
  tb <- achar_tabela_fluxo(con)
  if (is.na(tb)) return(NULL)
  d <- dbReadTable(con, tb) |> janitor::clean_names()
  if (!all(c('no','fromnodeno','tonodeno') %in% names(d))) return(NULL)
  d$no <- as.numeric(d$no); d$fromno <- as.numeric(d$fromnodeno); d$tono <- as.numeric(d$tonodeno)
  d
}

localizar_fluxo <- function(pasta_cen) {
  preferidos <- c(
    file.path(pasta_cen,'01_brutos','03_carregamentos','links_export.sqlite3'),
    file.path(pasta_cen,'01_brutos','03_carregamentos','tku.sqlite3')
  )
  candidatos <- unique(c(preferidos[file.exists(preferidos)],
                         list.files(file.path(pasta_cen,'01_brutos'), pattern='\\.sqlite3$', full.names=TRUE, recursive=TRUE, ignore.case=TRUE)))
  for (a in candidatos) {
    d <- tryCatch(ler_sqlite_fluxo(a), error=function(e) NULL)
    if (!is.null(d) && nrow(d)) return(list(path=a, dados=d))
  }
  stop('Não encontrei SQLite bruto com NO/FROMNODENO/TONODENO e T_* em ', basename(pasta_cen), call.=FALSE)
}

ler_mapa_nome_sqlite <- function(path) {
  con <- dbConnect(SQLite(), path); on.exit(dbDisconnect(con), add=TRUE)
  for (tb in dbListTables(con)) {
    d <- tryCatch(dbReadTable(con, tb) |> janitor::clean_names(), error=function(e) NULL)
    if (is.null(d)) next
    if (!all(c('no','fromnodeno','tonodeno') %in% names(d))) next
    cn <- pick(names(d), c('linktype_name','link_type_name','name','nome'))
    if (is.na(cn)) next
    return(d |> transmute(no=as.numeric(no), fromno=as.numeric(fromnodeno), tono=as.numeric(tonodeno), nome_bruto=as.character(.data[[cn]])))
  }
  NULL
}

obter_nomes <- function(pasta_cen, fluxo) {
  # 1) no próprio banco/tabela de fluxo
  cn <- pick(names(fluxo), c('linktype_name','link_type_name','name','nome'))
  if (!is.na(cn)) {
    return(fluxo |> transmute(no,fromno,tono,nome_bruto=as.character(.data[[cn]])) |> distinct())
  }
  # 2) outros SQLite da pasta bruta (ex.: No_from_to_name.sqlite3)
  sq <- list.files(file.path(pasta_cen,'01_brutos'), pattern='\\.sqlite3$', full.names=TRUE, recursive=TRUE, ignore.case=TRUE)
  for (a in sq) {
    m <- tryCatch(ler_mapa_nome_sqlite(a), error=function(e) NULL)
    if (!is.null(m) && nrow(m)) return(m |> distinct())
  }
  stop('Não encontrei LINKTYPE_NAME/nome dos links em ', basename(pasta_cen), call.=FALSE)
}


# ------------------------------------------------------------------------------
# 4B. PRODUTOS PORTUÁRIOS A PARTIR DOS VOLUMES P_*.RDS
# ------------------------------------------------------------------------------
# A 11A já prepara os produtos da rede em:
# 02_processados/rede/carregamentos/<versao>/volumes/P_XXX.rds
# Estes arquivos são a fonte correta para a desagregação por produto no painel.

localizar_pasta_volumes_produtos <- function(pasta_cen) {
  raiz <- file.path(pasta_cen, '02_processados', 'rede', 'carregamentos')
  manifesto_path <- file.path(raiz, 'manifesto.rds')

  if (!file.exists(manifesto_path)) {
    stop(
      basename(pasta_cen),
      ': manifesto.rds de carregamentos não encontrado. ',
      'Execute scripts/11_preparar_carregamentos.R antes dos portos.',
      call. = FALSE
    )
  }

  m <- readRDS(manifesto_path)
  if (is.null(m$geracao) || !nzchar(as.character(m$geracao))) {
    stop(
      basename(pasta_cen),
      ': manifesto.rds não contém o campo geracao.',
      call. = FALSE
    )
  }

  pasta_versao <- file.path(raiz, as.character(m$geracao))
  pasta_vol <- file.path(pasta_versao, 'volumes')

  if (!dir.exists(pasta_versao) || !dir.exists(pasta_vol)) {
    stop(
      basename(pasta_cen),
      ': a geração indicada no manifesto não existe: ',
      pasta_versao,
      call. = FALSE
    )
  }

  arqs <- list.files(
    pasta_vol,
    pattern = '^P_[0-9]+\\.rds$',
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (!length(arqs)) {
    stop(
      basename(pasta_cen),
      ': a geração indicada no manifesto não possui P_*.rds: ',
      pasta_vol,
      call. = FALSE
    )
  }

  pasta_vol
}

achar_coluna <- function(nms, opcoes) {
  n0 <- tolower(nms)
  for (o in tolower(opcoes)) {
    i <- match(o, n0)
    if (!is.na(i)) return(nms[i])
  }
  NA_character_
}

padronizar_links_rds <- function(obj) {
  if (!is.data.frame(obj)) {
    if (is.matrix(obj)) obj <- as.data.frame(obj, stringsAsFactors = FALSE)
  }
  if (!is.data.frame(obj)) return(NULL)

  nms <- names(obj)

  # Estrutura oficial do cache da 11A:
  # links.rds -> no, from, to, chave, modo, nome, tipo...
  c_no <- achar_coluna(nms, c('no','link_no','linkno'))
  c_fr <- achar_coluna(nms, c(
    'from','fromno','fromnodeno','from_node_no','fromnode'
  ))
  c_to <- achar_coluna(nms, c(
    'to','tono','tonodeno','to_node_no','tonode'
  ))

  if (any(is.na(c(c_no,c_fr,c_to)))) {
    return(NULL)
  }

  data.frame(
    no = as.numeric(obj[[c_no]]),
    fromno = as.numeric(obj[[c_fr]]),
    tono = as.numeric(obj[[c_to]]),
    stringsAsFactors = FALSE
  )
}

extrair_volume_rds <- function(obj, links, produto_id, arquivo) {
  # Caso 1: vetor numérico com mesma ordem de links.rds
  if (is.numeric(obj) && is.atomic(obj) && length(obj) == nrow(links)) {
    return(data.frame(
      no = links$no, fromno = links$fromno, tono = links$tono,
      produto_id = produto_id, tu = as.numeric(obj),
      stringsAsFactors = FALSE
    ))
  }

  # Caso 2: matriz/data.frame
  if (is.matrix(obj)) obj <- as.data.frame(obj, stringsAsFactors = FALSE)
  if (is.data.frame(obj)) {
    nms <- names(obj)
    c_no <- achar_coluna(nms, c('no','link_no','linkno'))
    c_fr <- achar_coluna(nms, c('fromno','fromnodeno','from_node_no','fromnode'))
    c_to <- achar_coluna(nms, c('tono','tonodeno','to_node_no','tonode'))
    c_val <- achar_coluna(nms, c(
      'tu','volume','valor','value','toneladas','tons','t',
      paste0('p_', produto_id), paste0('P_', produto_id)
    ))

    # 2A: dataframe já possui chave do link
    if (!any(is.na(c(c_no,c_fr,c_to,c_val)))) {
      return(data.frame(
        no = as.numeric(obj[[c_no]]),
        fromno = as.numeric(obj[[c_fr]]),
        tono = as.numeric(obj[[c_to]]),
        produto_id = produto_id,
        tu = numero(obj[[c_val]]),
        stringsAsFactors = FALSE
      ))
    }

    # 2B: uma coluna de volume na mesma ordem de links.rds
    numericas <- which(vapply(obj, is.numeric, logical(1)))
    if (nrow(obj) == nrow(links) && length(numericas) == 1) {
      return(data.frame(
        no = links$no, fromno = links$fromno, tono = links$tono,
        produto_id = produto_id,
        tu = as.numeric(obj[[numericas[[1]]]]),
        stringsAsFactors = FALSE
      ))
    }
  }

  stop(
    'Não consegui interpretar o volume de produto em: ', arquivo,
    '\nClasse: ', paste(class(obj), collapse = '/'),
    '\nComprimento/linhas: ',
    if (is.data.frame(obj) || is.matrix(obj)) nrow(obj) else length(obj),
    call. = FALSE
  )
}

ler_produtos_rede_rds <- function(pasta_cen) {
  pasta_vol <- localizar_pasta_volumes_produtos(pasta_cen)
  if (is.na(pasta_vol)) {
    stop(
      basename(pasta_cen),
      ': não encontrei volumes P_*.rds em 02_processados/rede/carregamentos. ',
      'Os produtos não serão zerados nem sobrescritos.',
      call. = FALSE
    )
  }

  pasta_versao <- dirname(pasta_vol)
  cat('  cache carregamentos:', basename(pasta_versao), '\n')
  arq_links <- file.path(pasta_versao, 'links.rds')
  if (!file.exists(arq_links)) {
    stop('Não encontrei links.rds junto aos volumes de produtos: ', pasta_versao, call. = FALSE)
  }

  links_obj <- readRDS(arq_links)
  links <- padronizar_links_rds(links_obj)
  if (is.null(links)) {
    stop(
      'links.rds não possui chave reconhecível no/from/to (ou equivalentes) em: ',
      arq_links,
      call. = FALSE
    )
  }

  arqs <- list.files(
    pasta_vol,
    pattern = '^P_[0-9]+\\.rds$',
    full.names = TRUE,
    ignore.case = TRUE
  )

  partes <- lapply(arqs, function(a) {
    pid <- sub('^P_([0-9]+)\\.rds$', '\\1', basename(a), ignore.case = TRUE)
    obj <- readRDS(a)
    extrair_volume_rds(obj, links, pid, a)
  })

  d <- bind_rows(partes)
  d$tu[is.na(d$tu)] <- 0
  d |>
    group_by(no,fromno,tono,produto_id) |>
    summarise(tu=max(tu,na.rm=TRUE), .groups='drop')
}

# ------------------------------------------------------------------------------
# 5. PRÉ-LEITURA DE TODOS OS CENÁRIOS
# ------------------------------------------------------------------------------
brutos <- list()
nomes_globais <- character()

for (id in ids) {
  cat('\nLendo bruto:', id, '...\n')
  pc <- file.path(RAIZ, '02_cenarios', id)
  obj <- localizar_fluxo(pc)
  d <- obj$dados
  mapa_nome <- obter_nomes(pc, d)
  d <- d |> left_join(mapa_nome, by=c('no','fromno','tono'))

  cg <- pick(names(d), c('gtype','grp_gtype','grp_g_type'))
  if (!is.na(cg)) d$gtype_std <- suppressWarnings(as.numeric(d[[cg]])) else d$gtype_std <- NA_real_

  nome_norm <- coalesce(as.character(d$nome_bruto), '')
  eh_porto_nome <- grepl('^[[:space:]]*Transbordo[[:space:]]+(Porto|IP4)[[:space:]_]', nome_norm, ignore.case=TRUE)
  eh_porto <- eh_porto_nome | (!is.na(d$gtype_std) & d$gtype_std == 12)
  d <- d[eh_porto, , drop=FALSE]
  if (!nrow(d)) stop(id, ': nenhum link portuário encontrado.', call.=FALSE)

  d$porto_nome_original <- as.character(d$nome_bruto)
  d$porto_nome_limpo <- limpar_nome_porto(d$nome_bruto)
  # GTYPE=12 sem nome explícito permanece auditável, mas não recebe nome inventado.
  d$porto_nome_limpo[is.na(d$porto_nome_limpo)] <- paste0('NO_', d$no[is.na(d$porto_nome_limpo)])
  d$porto_key <- normalizar(d$porto_nome_limpo)
  nomes_globais <- c(nomes_globais, d$porto_nome_limpo)
  brutos[[id]] <- list(path=obj$path, dados=d)
}

cad_portos <- data.frame(porto_nome=sort(unique(nomes_globais)), stringsAsFactors=FALSE)
cad_portos$porto_key <- normalizar(cad_portos$porto_nome)
cad_portos <- cad_portos[order(cad_portos$porto_key, cad_portos$porto_nome), , drop=FALSE]
cad_portos$porto_id <- seq_len(nrow(cad_portos))

# ------------------------------------------------------------------------------
# 6. PROCESSAR CADA CENÁRIO
# ------------------------------------------------------------------------------
aud_resumo <- list(); todos_selecionados <- list(); auditoria_nomes <- list(); auditoria_prod <- list()

for (id in ids) {
  cat('\n============================================================\n')
  cat('PROCESSANDO:', id, '\n')
  cat('============================================================\n')
  pc <- file.path(RAIZ, '02_cenarios', id)
  proc <- file.path(pc, '02_processados')
  dir.create(proc, recursive=TRUE, showWarnings=FALSE)
  pasta_backup <- file.path(proc, '_backup_portos', TIMESTAMP)
  backup_se_existir(file.path(proc,'portos.csv'), pasta_backup)
  backup_se_existir(file.path(proc,'portos_produtos.csv'), pasta_backup)

  d <- brutos[[id]]$dados
  tcols <- grep('^t_', names(d), value=TRUE, ignore.case=TRUE)
  if (!length(tcols)) stop(id, ': nenhuma coluna T_* encontrada.', call.=FALSE)
  # converter uma única vez
  for (cc in tcols) d[[cc]] <- numero(d[[cc]])

  # sentidos
  d <- d |> left_join(sentidos, by=c('no','fromno','tono'))
  d$sentido[is.na(d$sentido)] <- 'Não identificado'

  # fluxos por PERFIL no ponto
  cols_grupo <- tcols[toupper(sub('^t_','',tcols,ignore.case=TRUE)) %in% PERFIS_TOTAL]
  longo_g <- d |>
    select(no,fromno,tono,porto_nome_original,porto_nome_limpo,porto_key,sentido,all_of(cols_grupo)) |>
    pivot_longer(cols=all_of(cols_grupo), names_to='col_t', values_to='tu') |>
    mutate(perfil=toupper(sub('^t_','',col_t,ignore.case=TRUE)), tu=coalesce(tu,0)) |>
    group_by(no,fromno,tono,porto_nome_original,porto_nome_limpo,porto_key,sentido,perfil) |>
    summarise(tu=max(tu, na.rm=TRUE), .groups='drop')

  # um único NO por porto + perfil + sentido; desempate determinístico por chave
  selecionados <- longo_g |>
    filter(perfil %in% PERFIS_TOTAL) |>
    arrange(porto_key, perfil, sentido, desc(tu), no, fromno, tono) |>
    group_by(porto_key, perfil, sentido) |>
    slice(1) |>
    ungroup() |>
    left_join(cad_portos[,c('porto_key','porto_id')], by='porto_key')

  # UF: associação ao complexo poderá sobrescrever no Shiny; não inventar UF.
  portos <- selecionados |>
    transmute(
      porto_id=as.character(porto_id),
      porto_nome=porto_nome_limpo,
      uf='Não informada',
      origem_uf='Preparação 09 - complexo aplicado no painel',
      perfil=perfil,
      sentido=sentido,
      no=as.character(no), fromno=as.character(fromno), tono=as.character(tono),
      tu=as.numeric(tu)
    )

  # produtos: SEM escolher outro NO.
  # A desagregação vem dos volumes P_*.rds já preparados pela aba de carregamentos.
  # O produto é lido EXATAMENTE no NO/FROMNO/TONO escolhido para o perfil.
  prod_rede <- ler_produtos_rede_rds(pc) |>
    left_join(cad_prod[,c('produto_id','produto','perfil')], by='produto_id') |>
    filter(!is.na(perfil), perfil %in% PERFIS)

  if (!nrow(prod_rede)) {
    stop(id, ': volumes P_*.rds foram encontrados, mas nenhum produto casou com produtos_portuarios.csv.', call.=FALSE)
  }

  sel_prod <- selecionados |>
    filter(perfil %in% PERFIS) |>
    select(
      porto_id,porto_nome_limpo,porto_key,perfil,sentido,
      no,fromno,tono,tu_grupo=tu
    )

  portos_prod <- sel_prod |>
    inner_join(prod_rede, by=c('no','fromno','tono','perfil')) |>
    transmute(
      porto_id=as.character(porto_id),
      porto_nome=porto_nome_limpo,
      uf='Não informada',
      origem_uf='Preparação 09 - complexo aplicado no painel',
      perfil=perfil,
      sentido=sentido,
      no=as.character(no),
      fromno=as.character(fromno),
      tono=as.character(tono),
      produto_id=as.character(produto_id),
      produto=as.character(produto),
      tu=as.numeric(tu),
      tu_grupo=as.numeric(tu_grupo)
    )

  if (!nrow(portos_prod)) {
    stop(
      id,
      ': há produtos na rede, mas nenhum caiu nos pontos portuários selecionados. ',
      'O arquivo portos_produtos.csv NÃO será sobrescrito.',
      call.=FALSE
    )
  }

  audp <- portos_prod |>
    group_by(porto_id,porto_nome,perfil,sentido,no,fromno,tono,tu_grupo) |>
    summarise(soma_produtos=sum(tu,na.rm=TRUE), .groups='drop') |>
    mutate(
      tolerancia=pmax(5, abs(tu_grupo)*1e-6),
      diferenca=soma_produtos-tu_grupo,
      status=ifelse(soma_produtos <= tu_grupo+tolerancia, 'OK', 'REVISAR')
    )

  auditoria_prod[[id]] <- transform(audp, cenario_id=id)

  portos_prod <- portos_prod |>
    select(-tu_grupo)


  salvar_csv(portos, file.path(proc,'portos.csv'))
  salvar_csv(portos_prod, file.path(proc,'portos_produtos.csv'))

  todos_selecionados[[id]] <- transform(selecionados, cenario_id=id)
  auditoria_nomes[[id]] <- data.frame(
    cenario_id=id,
    porto_nome_original=selecionados$porto_nome_original,
    porto_nome_limpo=selecionados$porto_nome_limpo,
    no=selecionados$no, fromno=selecionados$fromno, tono=selecionados$tono,
    perfil=selecionados$perfil, sentido=selecionados$sentido,
    stringsAsFactors=FALSE
  )
  aud_resumo[[id]] <- data.frame(
    cenario_id=id, fonte=brutos[[id]]$path,
    n_portos=nrow(portos), n_produtos=nrow(portos_prod),
    n_sem_sentido=sum(portos$sentido=='Não identificado'),
    n_nomes_cortados=sum(grepl('^ão ', portos$porto_nome, ignore.case=TRUE)),
    stringsAsFactors=FALSE
  )
  cat('  portos.csv:', nrow(portos), 'linhas\n')
  cat('  portos_produtos.csv:', nrow(portos_prod), 'linhas\n')
}

# ------------------------------------------------------------------------------
# 7. REGERAR/ATUALIZAR ASSOCIAÇÃO A COMPLEXOS
# ------------------------------------------------------------------------------
sel_all <- bind_rows(todos_selecionados) |> filter(perfil %in% PERFIS_TOTAL)
sel_unicos <- sel_all |>
  arrange(porto_key,perfil,sentido,desc(tu)) |>
  distinct(no,fromno,tono,perfil,sentido,.keep_all=TRUE)

arq_assoc <- file.path(RAIZ,'01_cadastros','associacao_pontos_complexos.csv')
backup_assoc <- file.path(RAIZ,'01_cadastros','_backup_portos',TIMESTAMP)
backup_se_existir(arq_assoc, backup_assoc)
assoc_ant <- ler_csv_auto(arq_assoc)

campos_assoc <- c('no','fromno','tono','perfil','sentido','complexo_id','complexo_nome','uf_complexo','municipio_modelo','status_associacao','fonte_associacao')
if (is.null(assoc_ant)) assoc_ant <- as.data.frame(setNames(rep(list(character()),length(campos_assoc)),campos_assoc),stringsAsFactors=FALSE)
for (cc in setdiff(campos_assoc,names(assoc_ant))) assoc_ant[[cc]] <- ''
assoc_ant <- assoc_ant[campos_assoc]
assoc_ant$key <- chave5(assoc_ant)

complexos <- ler_csv_auto(file.path(RAIZ,'01_cadastros','complexos_portuarios.csv'))
if (is.null(complexos)) stop('complexos_portuarios.csv ausente.', call.=FALSE)
cn_id <- pick(names(complexos), c('complexo_id','id_complexo','id'))
cn_nome <- pick(names(complexos), c('complexo_nome','nome_complexo','complexo','nome'))
cn_uf <- pick(names(complexos), c('uf_complexo','uf'))
if (is.na(cn_id) || is.na(cn_nome)) stop('Não reconheci ID/nome em complexos_portuarios.csv.', call.=FALSE)
complexos$.__id <- as.character(complexos[[cn_id]])
complexos$.__nome <- as.character(complexos[[cn_nome]])
complexos$.__uf <- if (!is.na(cn_uf)) as.character(complexos[[cn_uf]]) else ''
complexos$.__key <- normalizar(complexos$.__nome)

resolver_complexo <- function(porto_nome) {
  pk <- normalizar(porto_nome)
  ie <- match(pk, eq$alias_key)
  alvo <- if (!is.na(ie)) as.character(eq$complexo_nome[ie]) else porto_nome
  ak <- normalizar(alvo)
  j <- which(complexos$.__key == ak)
  if (!length(j)) {
    # Permite diferenças como "Complexo Portuário de X" x "X".
    # grepl() não aceita vetor de padrões; por isso testamos chave a chave.
    ok_fuzzy <- vapply(
      complexos$.__key,
      function(k) {
        nzchar(k) && nzchar(ak) &&
          (grepl(ak, k, fixed = TRUE) || grepl(k, ak, fixed = TRUE))
      },
      logical(1)
    )
    j <- which(ok_fuzzy)
  }
  if (!length(j) && grepl('sao luis', pk, fixed=TRUE)) {
    j <- which(grepl('itaqui', complexos$.__key, fixed=TRUE) & grepl('sao luis', complexos$.__key, fixed=TRUE))
  }
  if (!length(j)) return(list(id='',nome='',uf='',status='Ponto ainda sem cadastro',fonte='Preparação 09'))
  j <- j[[1]]
  list(id=complexos$.__id[j], nome=complexos$.__nome[j], uf=complexos$.__uf[j],
       status='Associado', fonte=if (!is.na(ie)) 'Equivalência explícita' else 'Correspondência de nome')
}

nova_assoc <- lapply(seq_len(nrow(sel_unicos)), function(i) {
  r <- sel_unicos[i,]
  key <- chave5(r)
  old <- assoc_ant[match(key, assoc_ant$key),,drop=FALSE]
  # Equivalência explícita sempre prevalece (corrige São Luís -> Itaqui/São Luís).
  ie <- match(normalizar(r$porto_nome_limpo), eq$alias_key)
  if (!is.na(ie)) {
    rc <- resolver_complexo(r$porto_nome_limpo)
    return(data.frame(no=r$no,fromno=r$fromno,tono=r$tono,perfil=r$perfil,sentido=r$sentido,
      complexo_id=rc$id,complexo_nome=rc$nome,uf_complexo=if(nzchar(rc$uf)) rc$uf else eq$uf_complexo[ie],
      municipio_modelo=eq$municipio_modelo[ie],status_associacao=rc$status,fonte_associacao=rc$fonte,
      stringsAsFactors=FALSE))
  }
  # Associação antiga validada é preservada por chave.
  if (nrow(old) && nzchar(trimws(as.character(old$complexo_id[1])))) {
    old$key <- NULL
    return(old[1,campos_assoc,drop=FALSE])
  }
  rc <- resolver_complexo(r$porto_nome_limpo)
  data.frame(no=r$no,fromno=r$fromno,tono=r$tono,perfil=r$perfil,sentido=r$sentido,
    complexo_id=rc$id,complexo_nome=rc$nome,uf_complexo=rc$uf,
    municipio_modelo=r$porto_nome_limpo,status_associacao=rc$status,fonte_associacao=rc$fonte,
    stringsAsFactors=FALSE)
}) |> bind_rows()

# chave única obrigatória
# Alguns NOs podem reaparecer em mais de um porto nominal/cenário. A associação
# operacional do painel, porém, é exclusivamente NO/FROMNO/TONO/PERFIL/SENTIDO.
# Portanto consolidamos por essa chave, priorizando:
#   1) equivalência explícita;
#   2) associação já existente;
#   3) correspondência automática de nome;
#   4) ponto ainda sem cadastro.
nova_assoc <- nova_assoc |>
  mutate(
    .prioridade = case_when(
      fonte_associacao == 'Equivalência explícita' ~ 1L,
      nzchar(trimws(as.character(complexo_id))) &
        !fonte_associacao %in% c('Correspondência de nome', 'Preparação 09') ~ 2L,
      fonte_associacao == 'Correspondência de nome' ~ 3L,
      TRUE ~ 4L
    ),
    .tem_complexo = nzchar(trimws(as.character(complexo_id)))
  ) |>
  arrange(
    no, fromno, tono, perfil, sentido,
    .prioridade,
    desc(.tem_complexo),
    complexo_nome
  )

duplicadas_assoc <- nova_assoc |>
  add_count(no, fromno, tono, perfil, sentido, name = 'n_chave') |>
  filter(n_chave > 1)

nova_assoc <- nova_assoc |>
  distinct(no, fromno, tono, perfil, sentido, .keep_all = TRUE) |>
  select(-.prioridade, -.tem_complexo)

if (anyDuplicated(nova_assoc[c('no','fromno','tono','perfil','sentido')])) {
  stop('Falha interna: a associação continua duplicada após consolidação.', call.=FALSE)
}

write.table(nova_assoc, arq_assoc, sep=';', row.names=FALSE, quote=TRUE, na='', fileEncoding='UTF-8')

# ------------------------------------------------------------------------------
# 8. AUDITORIA GLOBAL
# ------------------------------------------------------------------------------
pasta_aud <- file.path(RAIZ,'04_auditorias_locais',paste0('preparacao_portos_',TIMESTAMP))
dir.create(pasta_aud, recursive=TRUE, showWarnings=FALSE)
salvar_csv(bind_rows(aud_resumo), file.path(pasta_aud,'01_resumo_cenarios.csv'))
salvar_csv(bind_rows(auditoria_nomes), file.path(pasta_aud,'02_nomes_portos.csv'))
if (length(auditoria_prod)) salvar_csv(bind_rows(auditoria_prod), file.path(pasta_aud,'03_validacao_grupo_produtos.csv'))
salvar_csv(nova_assoc, file.path(pasta_aud,'04_associacao_complexos_gerada.csv'))
salvar_csv(nova_assoc[nova_assoc$status_associacao!='Associado',], file.path(pasta_aud,'05_pontos_sem_complexo.csv'))
if (exists('duplicadas_assoc') && nrow(duplicadas_assoc)) {
  salvar_csv(duplicadas_assoc, file.path(pasta_aud,'05b_chaves_associacao_consolidadas.csv'))
}

# controles especiais
controle <- bind_rows(auditoria_nomes)
controle <- controle[grepl('são luís|sao luis|itaqui|^ão ', normalizar(controle$porto_nome_limpo)),,drop=FALSE]
salvar_csv(controle, file.path(pasta_aud,'06_controle_itaqui_sao_luis.csv'))

res <- bind_rows(aud_resumo)
if (any(res$n_nomes_cortados > 0)) {
  warning('Ainda há nome(s) começando por "ão ". Consulte 02_nomes_portos.csv.', call.=FALSE)
}

cat('\n============================================================\n')
cat('PORTOS REPROCESSADOS COM SUCESSO\n')
cat('Auditoria:', pasta_aud, '\n')
cat('Backups dos cenários: 02_processados/_backup_portos/', TIMESTAMP, '\n', sep='')
cat('Backup associação: 01_cadastros/_backup_portos/', TIMESTAMP, '\n', sep='')
cat('============================================================\n\n')
print(res)
cat('\nAgora abra o painel e confira primeiro Itaqui/São Luís.\n')

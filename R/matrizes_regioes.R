# O arquivo de demanda continua municipal/por zona. A agregação regional é
# aplicada depois dos filtros OD e nunca elimina volume dos indicadores.
matriz_campo_geo <- function(d, possibilidades) {
  c <- intersect(possibilidades, names(d))
  if (!length(c)) stop("Campo geográfico ausente: ", paste(possibilidades, collapse = " / "), call. = FALSE)
  c[1]
}

matriz_catalogo_regioes <- function(g, ano = 2020L) {
  matriz_exigir("sf")
  if (!inherits(g, "sf") || !nrow(g) || is.na(sf::st_crs(g))) stop("Camada de Regiões Imediatas inválida.", call. = FALSE)
  codigo <- matriz_campo_geo(g, c("code_immediate", "code_immediate_region", "code_immediate_geographic_region", "CD_RGI"))
  nome <- matriz_campo_geo(g, c("name_immediate", "name_immediate_region", "name_immediate_geographic_region", "NM_RGI"))
  tipo <- as.character(sf::st_geometry_type(g))
  if (!all(tipo %in% c("POINT", "MULTIPOINT"))) {
    g <- sf::st_transform(g, 5880)
    sf::st_geometry(g) <- suppressWarnings(sf::st_point_on_surface(sf::st_make_valid(sf::st_geometry(g))))
  }
  xy <- sf::st_coordinates(sf::st_transform(g, 4326))
  if (nrow(xy) != nrow(g)) stop("É necessário um ponto por Região Imediata.", call. = FALSE)
  ids <- trimws(as.character(g[[codigo]]))
  if (anyNA(ids) || anyDuplicated(ids) || any(!grepl("^[0-9]{6}$", ids))) stop("Códigos regionais inválidos ou duplicados.", call. = FALSE)
  u <- matriz_ufs()
  d <- data.frame(regiao_id = ids, regiao_nome = as.character(g[[nome]]), uf = u$sigla[match(substr(ids,1,2),u$codigo)],
    latitude = xy[,2], longitude = xy[,1],
    ponto_referencia = paste("Ponto interno da Região Geográfica Imediata · geobr/IBGE", ano), stringsAsFactors = FALSE)
  if (anyNA(d$uf) || any(!is.finite(d$latitude) | !is.finite(d$longitude))) stop("Regiões com UF ou ponto inválido.", call. = FALSE)
  d
}

matriz_fundo_estados <- function(g) {
  if (!inherits(g, "sf") || !nrow(g)) stop("Camada de estados inválida.", call. = FALSE)
  g <- sf::st_transform(g, 4326)
  partes <- list(); grupo <- 0L
  for (i in seq_len(nrow(g))) {
    ps <- suppressWarnings(sf::st_cast(sf::st_geometry(g[i,]), "POLYGON"))
    for (p in ps) for (anel in p) {
      grupo <- grupo + 1L
      partes[[length(partes)+1L]] <- data.frame(long = anel[,1], lat = anel[,2], group = grupo, region = "Brazil")
    }
  }
  if (!length(partes)) return(data.frame(long=numeric(),lat=numeric(),group=numeric(),region=character()))
  do.call(rbind, partes)
}

matriz_vinculo_antigo <- function(d) {
  if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
  d <- as.data.frame(d)
  codigo <- matriz_campo_geo(d, c("code_muni", "zona_id", "codigo_ibge"))
  reg <- matriz_campo_geo(d, c("code_immediate", "regiao_id", "code_immediate_region"))
  out <- data.frame(zona_id = trimws(as.character(d[[codigo]])), regiao_id = trimws(as.character(d[[reg]])),
    origem_vinculo = "Vínculo espacial do script anterior", stringsAsFactors = FALSE)
  out <- out[!is.na(out$zona_id) & grepl("^[0-9]{7}$",out$zona_id) & !is.na(out$regiao_id) & grepl("^[0-9]{6}$",out$regiao_id),,drop=FALSE]
  out <- unique(out)
  if (anyDuplicated(out$zona_id)) stop("Um município está associado a mais de uma Região Imediata no cache anterior.", call. = FALSE)
  out
}

matriz_localidades_json <- function(arquivo) {
  matriz_exigir("jsonlite")
  lista <- jsonlite::fromJSON(arquivo, simplifyVector = FALSE)
  if (!length(lista) || !is.list(lista)) stop("Cadastro municipal IBGE vazio.", call. = FALSE)
  texto <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
  partes <- lapply(lista, function(m) {
    r <- m[["regiao-imediata"]]
    uf <- r[["regiao-intermediaria"]][["UF"]][["sigla"]]
    if (is.null(uf)) uf <- m[["microrregiao"]][["mesorregiao"]][["UF"]][["sigla"]]
    data.frame(zona_id = texto(m$id), zona_nome = texto(m$nome), uf = texto(uf), regiao_id = texto(r$id), stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, partes)
  if (anyDuplicated(d$zona_id) || anyNA(d$zona_id) || any(!grepl("^[0-9]{7}$",d$zona_id))) stop("Cadastro IBGE com município inválido ou duplicado.", call. = FALSE)
  d
}

matriz_preparar_regioes <- function(pasta, pasta_camadas_anteriores = "", ano = 2020L, baixar = TRUE) {
  matriz_exigir("sf")
  geo <- file.path(pasta, "01_cadastros", "geografia", "matrizes")
  dir.create(geo, recursive = TRUE, showWarnings = FALSE)
  destinos <- file.path(pasta, "01_cadastros", c("regioes_imediatas.csv", "vinculo_municipio_regiao_imediata.csv", "zonas_municipios_ibge.csv", "fundo_estados_matrizes.csv"))
  meta <- file.path(geo, "preparacao_regioes.rds")
  if (all(file.exists(destinos[1:3])) && file.exists(meta) && identical(readRDS(meta)$ano, as.integer(ano)) && !length(readRDS(meta)$avisos) && !nzchar(pasta_camadas_anteriores))
    return(invisible("Regiões Imediatas já preparadas"))
  candidatas <- unique(c(pasta_camadas_anteriores,
    file.path(pasta,c("mapas_mercado_interno_regioes_imediatas_95pct","mapas_mercado_interno_regioes_imediatas","mapas_exportacao_regioes_imediatas"),"02_camadas_espaciais")))
  candidatas <- candidatas[nzchar(candidatas)]
  for (nome in c("malha_estados_geobr.rds","regioes_imediatas_geobr.rds","pontos_regioes_imediatas.rds","vinculo_municipio_regiao_imediata.rds")) {
    fontes <- file.path(candidatas,nome); fontes <- fontes[file.exists(fontes)]
    dest <- file.path(geo,nome)
    if (length(fontes) && (!file.exists(dest) || nzchar(pasta_camadas_anteriores))) file.copy(fontes[1],dest,overwrite=TRUE)
  }
  ler_ou_baixar <- function(nome, funcao, argumentos) {
    arq <- file.path(geo,nome)
    if (file.exists(arq)) return(readRDS(arq))
    if (!baixar) stop("Camada não encontrada: ",nome,". Informe pasta_camadas_anteriores.",call.=FALSE)
    matriz_exigir("geobr")
    if (identical(as.character(utils::packageVersion("geobr")),"2.0.0")) stop("Atualize geobr: a versão 2.0.0 tem erro conhecido na leitura de todas as Regiões Imediatas.",call.=FALSE)
    fn <- getExportedValue("geobr",funcao)
    argumentos <- argumentos[names(argumentos) %in% names(formals(fn))]
    g <- do.call(fn,argumentos)
    if (!inherits(g,"sf") || !nrow(g)) stop("Falha ao obter ",nome,call.=FALSE)
    saveRDS(g,arq); g
  }
  pontos_arq <- file.path(geo,"pontos_regioes_imediatas.rds")
  if (file.exists(pontos_arq)) pontos <- readRDS(pontos_arq) else
    pontos <- ler_ou_baixar("regioes_imediatas_geobr.rds","read_immediate_region",list(code_immediate="all",year=ano,simplified=TRUE))
  regioes <- matriz_catalogo_regioes(pontos,ano)
  estados <- tryCatch(ler_ou_baixar("malha_estados_geobr.rds","read_state",list(code_state="all",year=ano,simplified=TRUE)),error=function(e)e)
  if (!inherits(estados,"error")) matriz_gravar_csv(matriz_fundo_estados(estados),destinos[4]) else message("Fundo estadual: ",conditionMessage(estados))

  vinculo <- data.frame(zona_id=character(),regiao_id=character(),origem_vinculo=character())
  arq_antigo <- file.path(geo,"vinculo_municipio_regiao_imediata.rds")
  if (file.exists(arq_antigo)) vinculo <- matriz_vinculo_antigo(readRDS(arq_antigo))
  json <- file.path(geo,"municipios_ibge.json")
  aviso <- character()
  if (!file.exists(json) && baixar) {
    r <- tryCatch({
      tmp <- tempfile(tmpdir=geo,fileext=".json");on.exit(unlink(tmp),add=TRUE)
      anterior <- getOption("timeout");options(timeout=max(300,anterior));on.exit(options(timeout=anterior),add=TRUE)
      utils::download.file("https://servicodados.ibge.gov.br/api/v1/localidades/municipios",tmp,mode="wb",method="libcurl")
      matriz_localidades_json(tmp)
      if (!file.rename(tmp,json)) stop("Não foi possível gravar o cadastro municipal IBGE.")
      TRUE
    },error=function(e)e)
    if (inherits(r,"error")) aviso <- paste("O vínculo antigo foi mantido; cadastro municipal complementar indisponível:",conditionMessage(r))
  }
  if (file.exists(json)) {
    municipios <- matriz_localidades_json(json)
    novos <- municipios[!municipios$zona_id %in% vinculo$zona_id & municipios$regiao_id %in% regioes$regiao_id,c("zona_id","regiao_id"),drop=FALSE]
    novos$origem_vinculo <- rep("Cadastro de localidades IBGE",nrow(novos))
    vinculo <- rbind(vinculo,novos)
    nomes <- municipios[c("zona_id","zona_nome","uf")]
    nomes$codigo_ibge <- nomes$zona_id; nomes$tipo_zona <- "Município"
    matriz_gravar_csv(nomes,destinos[3])
  }
  if (!nrow(vinculo)) stop("Nenhum vínculo município × Região Imediata foi obtido. Informe o cache anterior ou permita o download do cadastro IBGE.",call.=FALSE)
  # Municípios ligados a códigos que não existem na malha escolhida ficam
  # identificados fora do mapa; não são associados por proximidade.
  matriz_gravar_csv(regioes,destinos[1]); matriz_gravar_csv(vinculo,destinos[2])
  saveRDS(list(ano=as.integer(ano),preparado_em=Sys.time(),avisos=aviso),meta)
  if (length(aviso)) message(aviso)
  message("Regiões Imediatas preparadas: ",nrow(regioes)," pontos · ",nrow(vinculo)," vínculos municipais.")
  invisible(destinos)
}

matriz_geo_regioes <- function(pasta) {
  regs <- data.frame(regiao_id=character(),regiao_nome=character(),uf=character(),latitude=numeric(),longitude=numeric(),ponto_referencia=character())
  vinc <- data.frame(zona_id=character(),regiao_id=character(),origem_vinculo=character())
  fundo <- data.frame(long=numeric(),lat=numeric(),group=numeric(),region=character())
  problemas <- character()
  for (nome in c("regioes_imediatas","vinculo_municipio_regiao_imediata","fundo_estados_matrizes")) {
    arq <- file.path(pasta,"01_cadastros",paste0(nome,".csv"))
    if (!file.exists(arq)) {
      if (nome != "fundo_estados_matrizes") problemas <- c(problemas,"Execute scripts/10_preparar_matrizes.R para preparar os pontos e vínculos das Regiões Imediatas.")
      next
    }
    d <- matriz_csv(arq)
    if (nome=="regioes_imediatas") {
      matriz_colunas(d,names(regs),nome)
      if (anyDuplicated(d$regiao_id)) stop("Cadastro regional com IDs duplicados.",call.=FALSE)
      d$latitude <- as.numeric(d$latitude);d$longitude <- as.numeric(d$longitude)
      regs <- d[names(regs)]
    } else if (nome=="vinculo_municipio_regiao_imediata") {
      matriz_colunas(d,names(vinc),nome)
      if (anyDuplicated(d$zona_id)) stop("Vínculo municipal ambíguo.",call.=FALSE)
      vinc <- d[names(vinc)]
    } else {
      matriz_colunas(d,names(fundo),nome)
      for (col in c("long","lat","group")) d[[col]] <- as.numeric(d[[col]])
      fundo <- d[names(fundo)]
    }
  }
  list(regioes=regs,vinculo=vinc,fundo=fundo,problemas=unique(problemas))
}

matriz_agrupar_regioes <- function(d, geografia) {
  if (!nrow(d)) return(d)
  reg <- geografia$regioes;v <- geografia$vinculo
  rid <- v$regiao_id[match(d$zona_id,v$zona_id)]
  # Zonas já codificadas como região entram apenas por correspondência exata.
  diretas <- d$zona_id %in% reg$regiao_id
  rid[diretas] <- d$zona_id[diretas]
  ligada <- !is.na(rid) & rid %in% reg$regiao_id
  d$regiao_id <- rid; d$chave_local <- ifelse(ligada,paste0("rgi:",rid),paste0("zona:",d$zona_id))
  d$municipios <- as.integer(grepl("^[0-9]{7}$",d$zona_id) & ligada)
  campos <- c("ton_2023","ton_2050","registros","ausentes_2023","ausentes_2050","comparaveis","comum_2023","comum_2050")
  dt <- data.table::as.data.table(d)
  r <- dt[, c(lapply(.SD,matriz_soma),list(municipios=sum(municipios),zonas_agregadas=.N)),by=c("cenario_id","cenario","chave_local"),.SDcols=campos]
  r <- as.data.frame(r)
  primeira <- match(paste(r$cenario_id,r$chave_local),paste(d$cenario_id,d$chave_local))
  for (campo in c("zona_id","codigo_ibge","zona_nome","uf","tipo_zona","latitude","longitude","ponto_referencia")) r[[campo]] <- d[[campo]][primeira]
  regional <- startsWith(r$chave_local,"rgi:");i <- match(sub("^rgi:","",r$chave_local[regional]),reg$regiao_id)
  r$zona_id[regional] <- reg$regiao_id[i];r$codigo_ibge[regional] <- ""
  r$zona_nome[regional] <- reg$regiao_nome[i];r$uf[regional] <- reg$uf[i]
  r$tipo_zona[regional] <- "Região Geográfica Imediata"
  r$latitude[regional] <- reg$latitude[i];r$longitude[regional] <- reg$longitude[i]
  r$ponto_referencia[regional] <- reg$ponto_referencia[i]
  r$latitude[!regional] <- NA_real_;r$longitude[!regional] <- NA_real_
  r$diferenca_t <- r$comum_2050-r$comum_2023
  r$variacao_pct <- ifelse(is.finite(r$comum_2023)&r$comum_2023>0,100*r$diferenca_t/r$comum_2023,
    ifelse(r$comum_2023==0&r$comum_2050==0,0,NA_real_))
  r
}

matriz_selecionar_mapa <- function(d, ids, anos, percentual=1) {
  if (!nrow(d)) return(character())
  todas <- unique(d$zona_id[is.finite(d$latitude)&is.finite(d$longitude)])
  if (percentual>=1) return(todas)
  selecionadas <- character()
  for (i in seq_along(ids)) {
    z <- d[d$cenario_id==ids[i]&is.finite(d$latitude)&is.finite(d$longitude),,drop=FALSE]
    valor <- z[[paste0("ton_",anos[i])]]
    ok <- is.finite(valor)&valor>0;z <- z[ok,,drop=FALSE];valor <- valor[ok]
    if (!length(valor)) next
    ordem <- order(-valor,z$zona_id);ac <- cumsum(valor[ordem])/sum(valor)
    limite <- which(ac>=percentual)[1];if(is.na(limite))limite<-length(valor)
    selecionadas <- union(selecionadas,z$zona_id[ordem[seq_len(limite)]])
  }
  selecionadas
}

# Mercado: selecao multipla sem duplicar fluxos OD.
# Sem selecao, considera todos os mercados.
matriz_recortar_mercado <- function(d, zonas, mercado = character()) {
  mercados <- unique(as.character(mercado))
  mercados <- mercados[!is.na(mercados) & nzchar(mercados) & mercados != "todos" & mercados != "Todos"]
  if (!length(mercados) || !nrow(d)) return(d)
  validos <- c("interno", "exportacao", "importacao")
  if (any(!mercados %in% validos)) stop("Mercado inválido.", call. = FALSE)
  mun <- zonas$zona_id[zonas$tipo_zona == "Município"]
  ext <- zonas$zona_id[zonas$tipo_zona == "Zona externa"]
  manter <- rep(FALSE, nrow(d))
  if ("interno" %in% mercados)
    manter <- manter | (d$mun_origem %in% mun & d$mun_destino %in% mun)
  if ("exportacao" %in% mercados)
    manter <- manter | (d$mun_origem %in% mun & d$mun_destino %in% ext)
  if ("importacao" %in% mercados)
    manter <- manter | (d$mun_origem %in% ext & d$mun_destino %in% mun)
  d[manter]
}

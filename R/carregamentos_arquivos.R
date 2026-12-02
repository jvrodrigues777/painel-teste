# Mesmo padrao de nomes do script 102; o cenario fica na pasta.
nome_png_carregamento <- function(rotulo, campo, modo, cobertura) {
  limpar <- function(x) {
    x <- tolower(as.character(x)[1])
    x <- gsub("carregamento de ", "", x, fixed = TRUE)
    x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
    if (is.na(x)) x <- ""
    x <- gsub("[^a-z0-9 ]", "", x)
    gsub(" +", "_", trimws(x))
  }
  carga <- limpar(rotulo)
  if (!nzchar(carga)) carga <- limpar(campo)
  recorte <- if (cobertura == 100L) "maior_0_1t" else "95"
  modo_arquivo <- if (modo == "Todos") "modo" else limpar(modo)
  paste0("carregamentos_nacional_", carga, "_", recorte, "_", modo_arquivo, ".png")
}

# Mapas gerados fora da sessão Shiny. O catálogo contém uma única escala
# por campo/modo e uma mesma geração para todas as versões comparáveis.
catalogo_mapas_carregamento <- function(pasta) {
  file.path(pasta, "03_comparacoes", "mapas_carregamento", "catalogo.rds")
}

pasta_mapas_carregamento <- function(pasta, id) {
  file.path(pasta, "02_cenarios", id, "02_processados", "rede", "mapas_carregamento")
}

ler_catalogo_mapas_carregamento <- function(pasta) {
  arq <- catalogo_mapas_carregamento(pasta)
  if (!file.exists(arq)) return(NULL)
  d <- ler_rds_carregamento(arq)
  if (!identical(d$versao, 1L) || !is.data.frame(d$arquivos))
    stop("Catálogo de mapas incompatível. Execute scripts/12_gerar_mapas_carregamento.R.", call. = FALSE)
  d
}

consultar_mapa_carregamento <- function(catalogo, manifestos, id, campo, modo, cobertura, nome = NULL, ano = NULL) {
  falha <- function(mensagem) list(disponivel = FALSE, mensagem = mensagem)
  if (is.null(catalogo)) return(falha("Gere os mapas com scripts/12_gerar_mapas_carregamento.R."))
  m <- manifestos[[id]]
  if (is.null(m)) return(falha("Rede ainda não preparada."))
  if (!campo %in% m$campos$campo) return(falha("Campo indisponível nesta versão."))
  chave <- paste(id, campo, modo, cobertura, sep = "|")
  d <- catalogo$arquivos
  d <- d[d$chave == chave, , drop = FALSE]
  if (!nrow(d)) return(falha("Mapa ainda não gerado para esta seleção. Execute a geração em lote ou escolha o formato sob demanda."))
  if (!identical(as.character(d$assinatura_fonte[1]), as.character(m$assinatura)) ||
      !identical(as.character(d$geracao_fonte[1]), as.character(m$geracao)))
    return(falha("A rede foi preparada novamente. Atualize os mapas em lote."))
  if ((!is.null(nome) && !identical(d$cenario_nome[1], nome)) ||
      (!is.null(ano) && !identical(d$ano[1], ano))) return(falha("O nome/ano do cenário mudou. Atualize os mapas em lote."))
  if (any(!grepl("^([a-f0-9]+/)?(mapa_|carregamentos_nacional_)[a-zA-Z0-9_]+[.]png$", d$arquivo)))
    return(falha("Caminho de imagem inválido no catálogo. Execute a geração novamente."))
  list(disponivel = TRUE, registro = d[1, , drop = FALSE])
}

arquivo_mapa_carregamento <- function(pasta, registro) {
  arq <- file.path(pasta_mapas_carregamento(pasta, registro$cenario_id[1]), registro$arquivo[1])
  if (!file.exists(arq) || file.info(arq)$size != registro$bytes[1])
    stop("Imagem ausente ou alterada. Execute scripts/12_gerar_mapas_carregamento.R.", call. = FALSE)
  arq
}

url_mapa_carregamento <- function(pasta, registro) {
  arq <- arquivo_mapa_carregamento(pasta, registro)
  id <- registro$cenario_id[1]
  base <- normalizePath(pasta_mapas_carregamento(pasta, id), winslash = "/")
  prefixo <- paste0("pnl-mapas-", substr(digest::digest(normalizePath(pasta, winslash = "/")), 1, 10), "-", id)
  caminhos <- shiny::resourcePaths()
  if (!identical(unname(caminhos[prefixo]), base)) shiny::addResourcePath(prefixo, base)
  paste0(prefixo, "/", registro$arquivo[1], "?v=", registro$bytes[1])
}

gravar_png_carregamento_editorial <- function(arquivo, d, manifestos, chaves, maximo, fundo,
  titulo, dpi = 180, estilo = "ggplot") {
  if (estilo == "leve") return(gravar_png_carregamento(arquivo, d, manifestos, chaves,
    maximo, fundo, titulo, largura = 12, altura = 8, dpi = dpi))
  p <- png_carregamento(d, manifestos, chaves, maximo, fundo, titulo)
  if (!length(chaves)) p <- p + ggplot2::annotate("text", x = -51, y = -15,
    label = "Sem carregamento positivo neste recorte", color = "#25354a", size = 4)
  tipo <- if (isTRUE(capabilities("cairo"))) "cairo" else
    if (.Platform$OS.type == "windows") "windows" else getOption("bitmapType", "Xlib")
  grDevices::png(arquivo, width = 12, height = 8, units = "in", res = dpi, type = tipo, bg = "white")
  dispositivo <- grDevices::dev.cur()
  on.exit(if (dispositivo %in% grDevices::dev.list()) grDevices::dev.off(dispositivo), add = TRUE)
  print(p)
  invisible(arquivo)
}

gerar_mapas_carregamento <- function(pasta, cadastro, campos = NULL,
  modos = c("Todos", names(cores_modos_carregamentos)), coberturas = 95L,
  dpi = 180, estilo = "ggplot", forcar = FALSE) {
  if (identical(estilo, "102")) return(gerar_mapas_carregamento_102(
    pasta, cadastro, campos, modos, coberturas, dpi, forcar))
  if (!all(modos %in% c("Todos", names(cores_modos_carregamentos))) ||
      !all(coberturas %in% c(95L, 100L)) || !length(modos) || !length(coberturas))
    stop("Confira modos e coberturas (95/100) para gerar os mapas.", call. = FALSE)
  if (!is.finite(dpi) || dpi < 50 || dpi > 600 || !estilo %in% c("ggplot", "leve"))
    stop("Confira dpi (50 a 600) e estilo (ggplot/leve).", call. = FALSE)
  r <- manifestos_carregamentos(pasta, cadastro$cenario_id)
  if (length(r$problemas)) for (id in names(r$problemas)) message(id, ": ", r$problemas[id])
  ms <- r$dados
  if (!length(ms)) stop("Prepare as redes antes de gerar os mapas.", call. = FALSE)
  ids <- intersect(cadastro$cenario_id, names(ms))
  cad <- cadastro[match(ids, cadastro$cenario_id), , drop = FALSE]
  geo <- carregar_fundo_mapa(file.path(pasta, "www", "dados", "america_sul.csv"))
  if (length(geo$problemas)) stop(paste(geo$problemas, collapse = "\n"), call. = FALSE)
  fundo <- fundo_carregamentos(geo$dados, pasta)
  lista <- do.call(rbind, lapply(ms, function(m) m$campos))
  lista <- lista[!duplicated(lista$campo), , drop = FALSE]
  if (is.null(campos)) campos <- lista$campo
  if (any(!campos %in% lista$campo)) stop("Campo não encontrado na rede: ", paste(setdiff(campos, lista$campo), collapse = ", "), call. = FALSE)
  campos <- unique(campos); modos <- unique(modos); coberturas <- unique(coberturas)
  # Escalas usam todas as redes preparadas deste lote, mesmo ao gerar só um
  # produto/modo. Imagens de gerações diferentes nunca são misturadas no painel.
  fontes <- lapply(ms[ids], function(m) list(assinatura = m$assinatura, geracao = m$geracao))
  assinatura <- digest::digest(list(template = 5L, fontes = fontes,
    nomes = cad[c("cenario_id", "nome", "ano_matriz")], fundo = fundo, dpi = dpi, estilo = estilo))
  arq_catalogo <- catalogo_mapas_carregamento(pasta)
  anterior <- ler_catalogo_mapas_carregamento(pasta)
  if (!is.null(anterior) && !"assinatura_render" %in% names(anterior$arquivos)) anterior <- NULL
  arquivos <- if (!is.null(anterior) && identical(anterior$assinatura, assinatura)) anterior$arquivos else data.frame()
  publicar <- function() gravar_rds_carregamento(list(versao = 1L, assinatura = assinatura,
    fontes = fontes, atualizado_em = Sys.time(), dpi = dpi, estilo = estilo, arquivos = arquivos), arq_catalogo)
  relatorio <- list(); total <- length(campos)*length(modos)*length(coberturas)*length(ids); passo <- 0L
  for (campo in campos) {
    meta <- lista[match(campo, lista$campo), , drop = FALSE]
    dados <- lapply(ms[ids], function(m) recorte_carregamento(m, campo))
    for (modo in modos) {
      partes <- lapply(dados, function(a) {
        a$no_recorte <- if (modo == "Todos") rep(TRUE, nrow(a)) else a$modo == modo
        a$presente <- TRUE; a$geometria_id <- a$cenario_id <- ""
        a$empreendimento <- ""
        a
      })
      for (id in ids) partes[[id]]$geometria_id <- partes[[id]]$cenario_id <- id
      valores <- unlist(lapply(partes, function(d) d$valor[d$no_recorte & d$com_geometria]), use.names = FALSE)
      maximo <- if (any(is.finite(valores))) max(valores[is.finite(valores)]) else 0
      for (cobertura in coberturas) for (id in ids) {
        passo <- passo + 1L; chave <- paste(id, campo, modo, cobertura, sep = "|")
        message("[", passo, "/", total, "] ", id, " · ", meta$rotulo, " · ", modo, " · ", cobertura, "%")
        if (!campo %in% ms[[id]]$campos$campo) {
          relatorio[[length(relatorio) + 1L]] <- data.frame(chave = chave, status = "Campo indisponível", mensagem = "")
          next
        }
        ano <- texto(cad$ano_matriz[match(id, cad$cenario_id)], "Ano a confirmar")
        assinatura_render <- digest::digest(list(template = 5L, fonte = fontes[[id]], campo = campo,
          modo = modo, cobertura = cobertura, maximo = maximo, fundo = fundo, dpi = dpi,
          estilo = estilo, nome = cad$nome[match(id, cad$cenario_id)], ano = ano))
        previo <- if (!is.null(anterior)) anterior$arquivos[anterior$arquivos$chave == chave, , drop = FALSE] else data.frame()
        pronto <- nrow(previo) > 0 && identical(previo$assinatura_render[1], assinatura_render) &&
          !inherits(tryCatch(arquivo_mapa_carregamento(pasta, previo), error = function(e) e), "error")
        nome_png <- nome_png_carregamento(meta$rotulo, campo, modo, cobertura)
        if (pronto && !forcar) {
          # Reaproveita o PNG antigo: acrescenta o nome sem redesenhar o mapa.
          origem <- arquivo_mapa_carregamento(pasta, previo)
          if (!identical(previo$arquivo[1], nome_png)) {
            destino <- file.path(pasta_mapas_carregamento(pasta, id), nome_png)
            # As subpastas antigas ficam preservadas; o catalogo passa a usar a pasta principal.
            if (file.exists(destino)) {
              if (!identical(unname(tools::md5sum(origem)), unname(tools::md5sum(destino))))
                stop("Ja existe outro PNG com este nome. Rode com forcar = TRUE: ", destino, call. = FALSE)
            } else if (!isTRUE(file.copy(origem, destino, overwrite = FALSE))) {
              stop("Nao foi possivel reunir o PNG na pasta principal: ", destino, call. = FALSE)
            }
            previo$arquivo[1] <- nome_png
            previo$bytes[1] <- file.info(destino)$size
          }
          arquivos <- if (nrow(arquivos)) rbind(arquivos[arquivos$chave != chave, , drop = FALSE], previo) else previo
          publicar()
          relatorio[[length(relatorio) + 1L]] <- data.frame(chave = chave, status = "Já gerado", mensagem = "")
          next
        }
        d <- partes[[id]]
        chaves <- if (cobertura == 100L) {
          d$chave[d$no_recorte & d$com_geometria & is.finite(d$valor) & d$valor > 0.1]
        } else selecionar_95_carregamento(list(d), cobertura/100)
        diretorio <- pasta_mapas_carregamento(pasta, id)
        dir.create(diretorio, recursive = TRUE, showWarnings = FALSE)
        arquivo <- file.path(diretorio, nome_png)
        temporario <- tempfile(".mapa_", tmpdir = diretorio, fileext = ".tmp")
        backup <- tempfile(".anterior_", tmpdir = diretorio, fileext = ".bak")
        publicado <- FALSE
        titulo <- paste0(meta$rotulo, " — ", cad$nome[match(id, cad$cenario_id)],
          "\n", modo, " · ", if (cobertura == 100L) "fluxos > 0,1 t" else "95% das passagens", " · ", ano)
        arquivos_antes <- arquivos
        resultado <- tryCatch({
          gravar_png_carregamento_editorial(temporario, d, ms, chaves, maximo, fundo, titulo, dpi, estilo)
          cabecalho <- readBin(temporario, "raw", n = 8)
          if (!identical(as.integer(cabecalho), c(137L,80L,78L,71L,13L,10L,26L,10L)))
            stop("A geração não produziu um PNG completo.", call. = FALSE)
          if (file.exists(arquivo) && !file.rename(arquivo, backup))
            stop("Nao foi possivel preservar o PNG anterior.", call. = FALSE)
          if (!file.rename(temporario, arquivo)) stop("Não foi possível publicar o PNG concluído.", call. = FALSE)
          publicado <- TRUE
          v <- d$valor; elegivel <- d$no_recorte & d$com_geometria & is.finite(v)
          exibido <- elegivel & d$chave %in% chaves; soma <- sum(v[elegivel])
          linha <- data.frame(chave = chave, cenario_id = id, cenario_nome = cad$nome[match(id, cad$cenario_id)],
            ano = ano, campo = campo, modo = modo, cobertura = cobertura, escala_max = maximo,
            arquivo = basename(arquivo), bytes = file.info(arquivo)$size,
            assinatura_fonte = ms[[id]]$assinatura, geracao_fonte = ms[[id]]$geracao,
            assinatura_render = assinatura_render,
            links_exibidos = sum(exibido), links_recorte = sum(d$no_recorte),
            sem_valor = sum(d$no_recorte & !is.finite(v)), sem_geometria = sum(d$no_recorte & !d$com_geometria),
            cobertura_pct = if (soma > 0) 100*sum(v[exibido])/soma else NA_real_, stringsAsFactors = FALSE)
          arquivos <- if (nrow(arquivos)) rbind(arquivos[arquivos$chave != chave, , drop = FALSE], linha) else linha
          publicar()
          if (file.exists(backup)) unlink(backup)
          data.frame(chave = chave, status = "Gerado", mensagem = "")
        }, error = function(e) {
          arquivos <<- arquivos_antes
          if (publicado && file.exists(arquivo)) unlink(arquivo)
          if (file.exists(backup) && !file.rename(backup, arquivo))
            warning("Nao foi possivel restaurar o PNG anterior: ", backup)
          if (file.exists(temporario)) unlink(temporario)
          registrar_erro_carregamento(e, pasta, id, campo, "lote")
          data.frame(chave = chave, status = "Erro", mensagem = conditionMessage(e))
        })
        relatorio[[length(relatorio) + 1L]] <- resultado
      }
    }
    rm(dados, partes); gc(FALSE)
  }
  resumo <- do.call(rbind, relatorio)
  dir.create(dirname(arq_catalogo), recursive = TRUE, showWarnings = FALSE)
  write.csv2(resumo, file.path(dirname(arq_catalogo), "geracao_mapas.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  invisible(resumo)
}

referencia_campos_102 <- function() {
nomes_graficos <- c(
  "Carregamento de alimentos industrializados (CGC)", 
  "Carregamento de bebidas (CGC)", 
  "Carregamento de café, chá, mate e especiarias (CGC)",
  "Carregamento de carnes (CGC)", 
  "Carregamento de cimento (CGC)", 
  "Carregamento de eletrônicos (CGC)", 
  "Carregamento de embalagens plásticas (CGC)",
  "Carregamento de frutas e verduras (CGC)", 
  "Carregamento de Inseticidas, fungicidas e herbicidas (CGC)", 
  "Carregamento de laticínios (CGC)",
  "Carregamento de madeira e carvão (CGC)", 
  "Carregamento de máquinas, aparelhos e materiais elétricos (CGC)", 
  "Carregamento de medicamentos(CGC)",
  "Carregamento de obras de ferro fundido (CGC)", 
  "Carregamento de outras CGC (CGC)", 
  "Carregamento de papel e celulose (CGC)",
  "Carregamento de plásticos e suas obras (CGC)", 
  "Carregamento de pneus, componentes e acessórios de veículos (CGC)", 
  "Carregamento de produtos de higiene e limpeza (CGC)",
  "Carregamento de produtos químicos (CGC)", 
  "Carregamento de ração animal (CGC)", 
  "Carregamento de vestuário (CGC)", 
  "Carregamento de animais vivos (CGNC)",
  "Carregamento de cargas especiais (CGNC)", 
  "Carregamento de outras CGNC (CGNC)", 
  "Carregamento de produtos siderúrgicos (CGNC)", 
  "Carregamento de veículos automotivos (CGNC)",
  "Carregamento de biocombustíveis (GL)", 
  "Carregamento de combustíveis derivados do petróleo (GL)", 
  "Carregamento de GLP (GL)", 
  "Carregamento de óleo bruto (GL)",
  "Carregamento de açúcar (GSA)", 
  "Carregamento de arroz (GSA)", 
  "Carregamento de farelo de soja (GSA)", 
  "Carregamento de milho (GSA)", 
  "Carregamento de soja (GSA)",
  "Carregamento de trigo (GSA)", 
  "Carregamento de minério de ferro (GSM)", 
  "Carregamento de adubos e fertilizantes (OGSM)", 
  "Carregamento de outros granéis sólidos minerais (OGSM)",
  "Carregamento de petroquímicos sólidos (OGSM)", 
  "Carregamento de sal (OGSM)", 
  "Carregamento total de CGC (Carga Geral Conteinerizável)",
  "Carregamento total de CGNC (Carga Geral Não-Conteinerizável)", 
  "Carregamento total de GL (Granéis Líquidos)",
  "Carregamento total de GSA (Granéis Sólidos Agrícolas)", 
  "Carregamento total de GSM (Granéis Sólidos Minerais)",
  "Carregamento total de OGSM (Outros Granéis Sólidos Minerais)"
)

  codigos <- c(101:122, 201:205, 301:304, 401:406, 501, 601:604)
  data.frame(campo = c(paste0("P_", codigos),
    paste0("G_", c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM"))),
    rotulo = nomes_graficos, stringsAsFactors = FALSE)
}

# Liga a geometria original aos volumes preparados usando a chave direcional.
# Nunca associa por posicao nem usa a coluna original informada em um cache antigo.
alinhar_links_png_102 <- function(rede, preparados) {
  colunas <- c("NO", "FROMNODENO", "TONODENO")
  if (!all(colunas %in% names(rede)) || !"chave" %in% names(preparados))
    stop("Chaves dos links ausentes na geometria ou nos dados preparados.", call. = FALSE)
  for (coluna in colunas) if (any(is.na(rede[[coluna]]) | !nzchar(trimws(as.character(rede[[coluna]])))))
    stop("Chave vazia na coluna ", coluna, call. = FALSE)
  chave <- paste(as.character(rede$NO), as.character(rede$FROMNODENO), as.character(rede$TONODENO), sep = "|")
  if (anyDuplicated(chave) || anyDuplicated(preparados$chave))
    stop("Chave direcional duplicada na geometria ou nos dados preparados.", call. = FALSE)
  indice <- match(chave, preparados$chave)
  if (length(chave) != nrow(preparados) || anyNA(indice))
    stop("A geometria e os volumes preparados nao possuem os mesmos links. Execute a preparacao desta rede novamente.", call. = FALSE)
  indice
}

ler_volumes_png_102 <- function(manifesto, campo, indice, quantidade_links) {
  arquivo <- file.path(manifesto$diretorio, "volumes", paste0(campo, ".rds"))
  vetor <- ler_rds_carregamento(arquivo)
  if (!is.numeric(vetor) || !is.null(dim(vetor)) || length(vetor) != quantidade_links)
    stop("Vetor de volumes incompativel: ", campo, ". Confira os dados preparados.", call. = FALSE)
  vetor[indice]
}

# Geracao do 102, registrada no mesmo catalogo que o Shiny consulta.
# O GPKG original e lido uma vez por cenario, sem simplificar a geometria.
gerar_mapas_carregamento_102 <- function(pasta, cadastro, campos = NULL,
  modos = "Todos", coberturas = 95L, dpi = 600L, forcar = FALSE) {
  if (!identical(as.character(modos), "Todos") ||
      !identical(as.integer(coberturas), 95L) || dpi != 600L)
    stop("O padrao 102 usa modo Todos, cobertura 95 e resolucao 600 dpi.", call. = FALSE)
  if (!nrow(cadastro) || anyDuplicated(cadastro$cenario_id))
    stop("Confira os cenarios selecionados no cadastro.", call. = FALSE)
  referencias <- referencia_campos_102()
  if (!is.null(campos)) referencias <- referencias[referencias$campo %in% campos, , drop = FALSE]
  if (!nrow(referencias)) stop("Nenhum campo do 102 selecionado.", call. = FALSE)
  anterior <- ler_catalogo_mapas_carregamento(pasta)
  arquivos <- if (is.null(anterior)) data.frame() else anterior$arquivos
  fontes <- if (is.null(anterior)) list() else anterior$fontes
  arq_catalogo <- catalogo_mapas_carregamento(pasta)
  # Preserva as linhas de cenarios que nao fazem parte desta execucao.
  publicar <- function() gravar_rds_carregamento(list(versao = 1L,
    assinatura = digest::digest(list(template = "102_v1", fontes = fontes)),
    fontes = fontes, atualizado_em = Sys.time(), dpi = 600L, estilo = "102",
    arquivos = arquivos), arq_catalogo)
  r <- manifestos_carregamentos(pasta, cadastro$cenario_id)
  if (length(r$problemas)) stop(paste(names(r$problemas), r$problemas, collapse = "\n"), call. = FALSE)
  ms <- r$dados
  # Guarda o fundo uma vez para nao baixar Brasil e UFs a cada tentativa.
  arquivo_fundo <- file.path(pasta, "03_comparacoes", "mapas_carregamento", "fundo_102_2020.rds")
  cache_fundo <- if (file.exists(arquivo_fundo)) tryCatch(readRDS(arquivo_fundo), error = function(e) NULL) else NULL
  if (is.null(cache_fundo) || !all(c("brasil", "paises", "estados") %in% names(cache_fundo))) {
    message("Preparando o fundo do 102 (ano2020); sera reutilizado nas proximas execucoes.")
    cache_fundo <- list(brasil = geobr::read_country(year = 2020),
      paises = rnaturalearth::ne_countries(scale = "medium", returnclass = "sf"),
      estados = geobr::read_state(year = 2020))
    gravar_rds_carregamento(cache_fundo, arquivo_fundo)
  } else message("Reutilizando o fundo do 102 ja preparado.")
  shp_br <- cache_fundo$brasil
  shp_america_sul <- cache_fundo$paises
  shp_uf <- cache_fundo$estados
  assinatura_fundo <- digest::digest(list(shp_br, shp_america_sul, shp_uf))
CORES_MODO <- c(
  "Rodoviário"          = "#D37D0B",
  "Ferroviário"         = "#008000",
  "Hidroviário/Marítimo"= "#4F81BD",
  "Outro"               = "gray50"
)

gera_nome_arquivo <- function(texto) {
  texto <- tolower(texto)
  texto <- gsub("carregamento de ", "", texto)
  texto <- gsub("[áàâã]", "a", texto)
  texto <- gsub("[éê]", "e", texto)
  texto <- gsub("í", "i", texto)
  texto <- gsub("[óôõ]", "o", texto)
  texto <- gsub("ú", "u", texto)
  texto <- gsub("[ç]", "c", texto)
  texto <- gsub("[^a-z0-9 ]", "", texto)
  gsub(" +", "_", texto)
}

cria_mapa_variavel <- function(shp, var_nome, caminho_save, indices_95 = NULL) {
  
  if (is.null(indices_95)) {
    shp_especifico <- dplyr::arrange(shp, dplyr::desc(.data[[var_nome]]))
    shp_especifico <- dplyr::mutate(shp_especifico,
      cum_vol = cumsum(.data[[var_nome]]),
      prop_acum = cum_vol / sum(.data[[var_nome]], na.rm = TRUE),
      destacar = prop_acum <= 0.95)
    shp_mapa <- dplyr::filter(shp_especifico, destacar == TRUE)
  } else {
    # Usa a mesma selecao ja calculada, carregando somente os atributos desenhados.
    shp_mapa <- shp[indices_95, c(var_nome, "modo"), drop = FALSE]
  }

  arquivo      <- depara$nome_arquivo[depara$var_nome == var_nome]
  titulo_mapa  <- paste0(depara$nome_grafico[depara$var_nome == var_nome], 
                         " - ", versao)
  
  p <- ggplot2::ggplot() +
    # Fundo América do Sul e Brasil
    ggplot2::geom_sf(data = shp_america_sul, fill = "gray90", color = "gray60") +
    ggplot2::geom_sf(data = shp_br,          fill = "gray85", color = NA) +
    ggplot2::geom_sf(data = shp_uf,          fill = NA,       color = "black", linewidth = 0.2) +
    
    # Rede de interesse: espessura = volume; cor = modo
    ggplot2::geom_sf(
      data = shp_mapa,
      ggplot2::aes(
        linewidth = .data[[var_nome]] / 10^6,   # volume em milhões de t
        color     = modo                        # COR POR MODO
      )
    ) +
    ggplot2::scale_linewidth(
      range = c(0.05, 6),
      name  = "Volume (milhões de toneladas)"
    ) +
    ggplot2::scale_color_manual(
      name   = "Modo de transporte",
      values = CORES_MODO,
      drop   = FALSE
    ) +
    ggplot2::coord_sf(xlim = c(-76, -26), ylim = c(-38, 7), expand = FALSE) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.text     = ggplot2::element_text(size = 12),
      legend.title    = ggplot2::element_text(size = 14, face = "bold"),
      panel.background= ggplot2::element_rect(fill = "lightblue"),
      panel.grid      = ggplot2::element_blank(),
      axis.text       = ggplot2::element_blank(),
      axis.ticks      = ggplot2::element_blank(),
      plot.title      = ggplot2::element_text(size = 14, face = "bold")
    ) +
    ggplot2::ggtitle(titulo_mapa)
  
  # Pasta de saída (cria se não existir)
  if (!dir.exists(caminho_save)) dir.create(caminho_save, recursive = TRUE)
  
  ggplot2::ggsave(
    filename = arquivo_temporario, 
    plot     = p, 
    width    = 12, 
    height   = 8, 
    dpi      = 600
  )
  
  return(arquivo)
}


  relatorio <- list()
  for (i in seq_len(nrow(cadastro))) {
    id <- cadastro$cenario_id[i]; m <- ms[[id]]
    faltantes <- setdiff(referencias$campo, m$campos$campo)
    if (length(faltantes)) stop("Cenario ", id, ": campos do 102 ausentes: ",
      paste(faltantes, collapse = ", "), ". Confira a preparacao dos carregamentos.", call. = FALSE)
    origem <- m$origem
    if (is.null(origem$arquivo) || !file.exists(origem$arquivo))
      stop("A fonte da geometria preparada nao esta acessivel para ", id, call. = FALSE)
    message("[", id, "] Lendo uma vez a geometria original: ", origem$arquivo)
    shp <- sf::st_read(origem$arquivo, layer = origem$camada, quiet = TRUE, int64_as_string = TRUE)
    links_preparados <- ler_rds_carregamento(file.path(m$diretorio, "links.rds"))
    indice_volumes <- alinhar_links_png_102(shp, links_preparados)
    if (!"GTYPE" %in% names(shp)) stop("GTYPE ausente na geometria de ", id, call. = FALSE)
    # Evita ordenar e copiar dezenas de atributos em cada PNG.
    shp <- shp[, c("NO", "FROMNODENO", "TONODENO", "GTYPE"), drop = FALSE]
    shp <- dplyr::mutate(shp, modo = dplyr::case_when(
      GTYPE == 1 ~ "Rodoviário", GTYPE %in% c(2, 13) ~ "Ferroviário",
      GTYPE %in% c(4, 6, 7, 12, 15, 16, 17, 18) ~ "Hidroviário/Marítimo",
      TRUE ~ "Outro"))
    desenhaveis <- !sf::st_is_empty(shp)
    versao <- as.character(cadastro$nome[i])
    ano <- texto(cadastro$ano_matriz[i], "Ano a confirmar")
    # P_101, G_CGC etc. sao identificadores do volume RDS, nao nomes exigidos no GPKG.
    variaveis <- referencias$campo
    depara <- data.frame(var_nome = variaveis, nome_grafico = referencias$rotulo,
      nome_arquivo = sapply(referencias$rotulo, gera_nome_arquivo), stringsAsFactors = FALSE)
    if (anyDuplicated(depara$var_nome) || anyDuplicated(depara$nome_arquivo))
      stop("Associacao ambigua de campos do 102 em ", id, call. = FALSE)
    pasta_saida <- pasta_mapas_carregamento(pasta, id)
    dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
    fontes[[id]] <- list(assinatura = m$assinatura, geracao = m$geracao)
    message("CENARIO ", id, " | ", nrow(referencias), " mapas na mesma pasta: ", pasta_saida)
    campo_anterior <- NULL
    for (j in seq_len(nrow(referencias))) {
      campo <- referencias$campo[j]; var_nome <- variaveis[j]
      nome_arquivo <- paste0("carregamentos_nacional_", depara$nome_arquivo[j], "_95_modo.png")
      chave <- paste(id, campo, "Todos", 95L, sep = "|")
      assinatura_render <- digest::digest(list(template = "102_v2_volumes_preparados", fonte = fontes[[id]],
        campo = campo, rotulo = referencias$rotulo[j], nome = versao, ano = ano,
        dpi = 600L, fundo = assinatura_fundo))
      previo <- if (nrow(arquivos)) arquivos[arquivos$chave == chave, , drop = FALSE] else data.frame()
      pronto <- nrow(previo) == 1L && "assinatura_render" %in% names(previo) &&
        identical(previo$assinatura_render[1], assinatura_render) &&
        identical(previo$arquivo[1], nome_arquivo) &&
        !inherits(tryCatch(arquivo_mapa_carregamento(pasta, previo), error = function(e) e), "error")
      message("[", id, "] ", j, "/", nrow(referencias), " · ", referencias$rotulo[j])
      if (pronto && !forcar) {
        relatorio[[length(relatorio) + 1L]] <- data.frame(cenario_id = id, chave = chave,
          status = "Ja gerado", mensagem = "")
        next
      }
      if (!is.null(campo_anterior)) shp[[campo_anterior]] <- NULL
      v <- ler_volumes_png_102(m, campo, indice_volumes, nrow(links_preparados))
      shp[[var_nome]] <- v
      campo_anterior <- var_nome
      if (!is.numeric(v) || any(is.finite(v) & v < 0))
        stop("Volume nao numerico ou negativo em ", id, ": ", var_nome, call. = FALSE)
      # Exatamente o criterio do 102: acumulado <= 0.95 (sem acrescentar o link de cruzamento).
      ordem <- order(v, decreasing = TRUE, na.last = TRUE)
      acumulado <- cumsum(v[ordem]) / sum(v, na.rm = TRUE)
      indices <- ordem[which(!is.na(acumulado) & acumulado <= .95)]
      finitos <- is.finite(v)
      soma <- sum(v, na.rm = TRUE)
      maximo <- if (length(indices) && any(is.finite(v[indices]))) max(v[indices], na.rm = TRUE) else 0
      arquivo <- file.path(pasta_saida, nome_arquivo)
      arquivo_temporario <- tempfile(".mapa102_", tmpdir = pasta_saida, fileext = ".png")
      backup <- tempfile(".anterior_", tmpdir = pasta_saida, fileext = ".bak")
      publicado <- FALSE; arquivos_antes <- arquivos
      resultado <- tryCatch({
        inicio_png <- Sys.time()
        cria_mapa_variavel(shp, var_nome, paste0(pasta_saida, "/"), indices_95 = indices)
        cabecalho <- readBin(arquivo_temporario, "raw", n = 8L)
        if (!identical(as.integer(cabecalho), c(137L,80L,78L,71L,13L,10L,26L,10L)))
          stop("PNG incompleto.", call. = FALSE)
        if (file.exists(arquivo) && !file.rename(arquivo, backup)) stop("PNG anterior nao pode ser preservado.")
        if (!file.rename(arquivo_temporario, arquivo)) stop("Nao foi possivel publicar o PNG.")
        publicado <- TRUE
        linha <- data.frame(chave = chave, cenario_id = id, cenario_nome = versao, ano = ano,
          campo = campo, modo = "Todos", cobertura = 95L, escala_max = maximo,
          arquivo = nome_arquivo, bytes = file.info(arquivo)$size,
          assinatura_fonte = m$assinatura, geracao_fonte = m$geracao,
          assinatura_render = assinatura_render, links_exibidos = sum(desenhaveis[indices]),
          links_recorte = nrow(shp), sem_valor = sum(!finitos), sem_geometria = sum(!desenhaveis),
          cobertura_pct = if (soma > 0) 100 * sum(v[indices], na.rm = TRUE) / soma else NA_real_,
          stringsAsFactors = FALSE)
        arquivos <- if (nrow(arquivos)) rbind(arquivos[arquivos$chave != chave, , drop = FALSE], linha) else linha
        publicar()
        if (file.exists(backup)) unlink(backup)
        message("[", id, "] PNG concluido em ",
          round(as.numeric(difftime(Sys.time(), inicio_png, units = "secs")), 1), " s: ", nome_arquivo)
        data.frame(cenario_id = id, chave = chave, status = "Gerado", mensagem = "")
      }, error = function(e) {
        arquivos <<- arquivos_antes
        if (publicado && file.exists(arquivo)) unlink(arquivo)
        if (file.exists(backup) && !file.rename(backup, arquivo)) warning("Restaure o PNG anterior: ", backup)
        registrar_erro_carregamento(e, pasta, id, campo, "102")
        data.frame(cenario_id = id, chave = chave, status = "Erro", mensagem = conditionMessage(e))
      })
      if (file.exists(arquivo_temporario)) unlink(arquivo_temporario)
      relatorio[[length(relatorio) + 1L]] <- resultado
    }
    # Mantem o de/para para auditoria e evita confundir campos do cadastro.
    depara$campo <- referencias$campo
    depara$coluna_origem_informada <- m$campos$original[match(referencias$campo, m$campos$campo)]
    write.csv2(depara, file.path(pasta_saida, "campos_mapas_102.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    rm(shp, links_preparados); gc(FALSE)
  }
  resumo <- do.call(rbind, relatorio)
  dir.create(dirname(arq_catalogo), recursive = TRUE, showWarnings = FALSE)
  write.csv2(resumo, file.path(dirname(arq_catalogo), "geracao_mapas.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  invisible(resumo)
}

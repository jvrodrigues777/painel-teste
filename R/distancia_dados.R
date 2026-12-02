# ==============================================================================
# DISTÂNCIA MÉDIA - leitura dos resultados DISTMED exportados pelo VISUM
# ==============================================================================

distancia_criterio <- "distmed_visum_direto_v1"

distancia_grupos <- c(
  CGC  = "Carga geral conteinerizável",
  CGNC = "Carga geral não conteinerizável",
  GL   = "Granéis líquidos",
  GSA  = "Granéis sólidos agrícolas",
  GSM  = "Granéis sólidos minerais",
  OGSM = "Outros granéis sólidos minerais"
)

# Mantido por compatibilidade com módulos antigos; o novo DistMed não possui
# separação modal. A aba nova não expõe este filtro.
distancia_modos <- c(Todos = "Todos os modos")

distancia_caminho <- function(pasta, id) {
  file.path(
    pasta, "02_cenarios", id, "02_processados",
    "distancia_media", "resultado_distmed.rds"
  )
}

distancia_catalogo_produtos <- function(pasta) {
  arq <- file.path(pasta, "01_cadastros", "produtos_portuarios.csv")
  if (!file.exists(arq)) return(data.frame(
    produto_id = character(), produto = character(), perfil = character(),
    stringsAsFactors = FALSE
  ))

  d <- tryCatch(
    read.table(
      arq, header = TRUE, sep = ";", quote = "\"", comment.char = "",
      check.names = FALSE, stringsAsFactors = FALSE,
      fileEncoding = "UTF-8-BOM"
    ),
    error = function(e) data.frame()
  )

  if (!nrow(d) || !all(c("produto_id", "produto", "perfil") %in% names(d))) {
    return(data.frame(
      produto_id = character(), produto = character(), perfil = character(),
      stringsAsFactors = FALSE
    ))
  }

  d$produto_id <- as.character(d$produto_id)
  d$produto <- as.character(d$produto)
  d$perfil <- as.character(d$perfil)
  d[!duplicated(d$produto_id), c("produto_id", "produto", "perfil"), drop = FALSE]
}

distancia_ler_resultados <- function(pasta, cadastro, ids, ano_padrao = 2050L) {
  dados <- list()
  estados <- list()
  produtos <- list()

  catalogo <- distancia_catalogo_produtos(pasta)

  for (id in cadastro$cenario_id[cadastro$cenario_id %in% ids]) {
    nome_cenario <- cadastro$nome[match(id, cadastro$cenario_id)]

    estado <- tryCatch({
      arq <- distancia_caminho(pasta, id)
      if (!file.exists(arq)) {
        stop("Arquivo DistMed ainda não preparado para esta versão.", call. = FALSE)
      }

      r <- readRDS(arq)

      if (!is.list(r) ||
          !identical(r$criterio, distancia_criterio) ||
          !identical(r$cenario_id, id) ||
          !is.data.frame(r$dados)) {
        stop("resultado_distmed.rds inválido. Execute o script 24 novamente.", call. = FALSE)
      }

      exigidos <- c("nivel", "grupo", "produto_id", "distancia_km")
      faltam <- setdiff(exigidos, names(r$dados))
      if (length(faltam)) {
        stop(
          "Resultado DistMed sem as colunas: ",
          paste(faltam, collapse = ", "),
          call. = FALSE
        )
      }

      d <- r$dados
      d$cenario_id <- id
      d$cenario <- nome_cenario
      d$ano <- as.integer(ano_padrao)
      d$modo <- "Todos"
      d$produto_id <- ifelse(
        is.na(d$produto_id), "",
        as.character(d$produto_id)
      )

      # Nome do produto pelo cadastro oficial quando disponível.
      nome_prod <- catalogo$produto[
        match(d$produto_id, catalogo$produto_id)
      ]
      d$produto <- ifelse(
        d$nivel == "produto",
        ifelse(
          !is.na(nome_prod) & nzchar(nome_prod),
          nome_prod,
          paste("Produto", d$produto_id)
        ),
        d$grupo
      )

      # Campos legados preenchidos apenas para compatibilidade com funções
      # gráficas/tabelas antigas. Não participam do cálculo atual.
      d$links <- NA_real_
      d$comprimentos_invalidos_com_fluxo <- NA_real_
      d$tku <- NA_real_
      d$carregamento_links_t <- NA_real_
      d$carregamento_conhecido_t <- NA_real_
      d$pendentes_tku <- 0
      d$volumes_invalidos <- 0
      d$status <- ifelse(
        is.finite(d$distancia_km),
        "Disponível",
        "Sem valor"
      )

      # Chave usada pelos filtros do painel.
      d$produto_chave <- ifelse(
        d$nivel == "produto",
        paste(d$grupo, d$produto_id, sep = "|"),
        ""
      )

      dados[[id]] <- d

      p <- d[d$nivel == "produto", c(
        "nivel", "modo", "grupo", "produto_chave",
        "produto", "campo", "status"
      ), drop = FALSE]
      names(p)[names(p) == "produto_chave"] <- "produto_id"
      p$correspondencia <- "DISTMED nativo do VISUM"
      p$cobertura <- p$status
      produtos[[id]] <- p

      data.frame(
        cenario_id = id,
        cenario = nome_cenario,
        ano = as.integer(ano_padrao),
        status = "Disponível",
        preparado_em = if (!is.null(r$preparado_em)) r$preparado_em else "",
        arquivo_sqlite = if (!is.null(r$fonte)) as.character(r$fonte) else "",
        tabela = "NETWORK",
        comprimento = "DISTMED_* · km",
        observacao = "",
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      data.frame(
        cenario_id = id,
        cenario = nome_cenario,
        ano = as.integer(ano_padrao),
        status = "Indisponível",
        preparado_em = "",
        arquivo_sqlite = "",
        tabela = "NETWORK",
        comprimento = "",
        observacao = conditionMessage(e),
        stringsAsFactors = FALSE
      )
    })

    estados[[id]] <- estado
  }

  juntar <- function(x) {
    if (length(x)) do.call(rbind, x) else data.frame()
  }

  list(
    dados = juntar(dados),
    estados = juntar(estados),
    produtos = juntar(produtos),
    auditorias = data.frame()
  )
}

distancia_recortar <- function(
    dados, cadastro, ids, ano = NULL,
    grupo = "Todos", produto = "Todos",
    nivel = "principal", modo = "Todos") {

  if (!length(ids)) return(data.frame())

  # O arquivo DISTMED não possui total geral. Se nenhum produto foi escolhido,
  # o nível principal passa a ser grupo. Isso evita inventar uma média geral.
  nivel_dados <- if (nivel != "principal") {
    nivel
  } else if (produto != "Todos") {
    "produto"
  } else {
    "grupo"
  }

  if (nivel_dados == "grupo") {
    categorias <- if (grupo == "Todos") names(distancia_grupos) else grupo
  } else {
    z <- dados[
      dados$nivel == "produto" &
        (grupo == "Todos" | dados$grupo == grupo),
      ,
      drop = FALSE
    ]
    categorias <- if (produto != "Todos") produto else unique(z$produto_chave)
  }

  if (!length(categorias)) return(data.frame())

  saida <- list()
  k <- 0L

  for (id in ids) {
    for (cat in categorias) {
      k <- k + 1L
      if (nivel_dados == "grupo") {
        z <- dados[
          dados$cenario_id == id &
            dados$nivel == "grupo" &
            dados$grupo == cat,
          ,
          drop = FALSE
        ]
      } else {
        z <- dados[
          dados$cenario_id == id &
            dados$nivel == "produto" &
            dados$produto_chave == cat,
          ,
          drop = FALSE
        ]
      }

      if (!nrow(z)) {
        grupo_cat <- if (nivel_dados == "grupo") cat else sub("\\|.*$", "", cat)
        codigo <- if (nivel_dados == "produto") sub("^.*\\|", "", cat) else ""
        z <- data.frame(
          nivel = nivel_dados,
          grupo = grupo_cat,
          produto_id = if (nivel_dados == "produto") cat else "",
          produto_chave = if (nivel_dados == "produto") cat else "",
          produto = if (nivel_dados == "produto") paste("Produto", codigo) else grupo_cat,
          ano = if (is.null(ano)) 2050L else as.integer(ano[1]),
          modo = "Todos",
          links = NA_real_,
          comprimentos_invalidos_com_fluxo = NA_real_,
          tku = NA_real_,
          carregamento_links_t = NA_real_,
          carregamento_conhecido_t = NA_real_,
          distancia_km = NA_real_,
          pendentes_tku = 0,
          volumes_invalidos = 0,
          status = "Indisponível",
          cenario_id = id,
          cenario = cadastro$nome[match(id, cadastro$cenario_id)],
          campo = "",
          stringsAsFactors = FALSE
        )
      }

      z$categoria <- if (nivel_dados == "grupo") {
        z$grupo
      } else {
        paste(z$produto, z$grupo, sep = " · ")
      }

      saida[[k]] <- z
    }
  }

  do.call(rbind, saida)
}

distancia_comparar <- function(d, referencia) {
  if (!nrow(d)) return(d)

  r <- d[d$cenario_id == referencia, , drop = FALSE]

  chave <- function(z) {
    paste(z$nivel, z$grupo, z$produto_chave, sep = "|")
  }

  d$referencia_km <- r$distancia_km[match(chave(d), chave(r))]
  d$diferenca_km <- d$distancia_km - d$referencia_km
  d$variacao_pct <- ifelse(
    is.finite(d$referencia_km) & d$referencia_km > 0,
    100 * d$diferenca_km / d$referencia_km,
    NA_real_
  )
  d$leitura <- ifelse(
    !is.finite(d$diferenca_km),
    "Sem comparação completa",
    ifelse(
      d$diferenca_km == 0,
      "Sem alteração",
      ifelse(d$diferenca_km < 0, "Menor distância média", "Maior distância média")
    )
  )
  d
}

# ------------------------------------------------------------------------------
# Volume da matriz 2050 para complementar a leitura da distância.
# A matriz de demanda é a mesma matriz 2023/2050 usada na aba Matriz OD.
# Não cria comparação de volume entre cenários de rede.
# ------------------------------------------------------------------------------

distancia_volume_matriz_2050 <- function(
    pasta,
    grupo = "Todos",
    produto_chave = "Todos") {

  r <- tryCatch(
    matriz_carregar(pasta, "base_13a"),
    error = function(e) e
  )

  if (inherits(r, "error") || !length(r$dados) || is.null(r$dados[["base_13a"]])) {
    return(list(
      valor_t = NA_real_,
      rotulo = "Volume da matriz 2050 indisponível",
      problema = if (inherits(r, "error")) conditionMessage(r) else "Matriz 2050 não carregada"
    ))
  }

  m <- r$dados[["base_13a"]]
  od <- m$od
  produtos <- m$produtos

  if (!all(c("produto_id", "ton_2050") %in% names(od)) ||
      !all(c("produto_id", "grupo_carga") %in% names(produtos))) {
    return(list(
      valor_t = NA_real_,
      rotulo = "Volume da matriz 2050 indisponível",
      problema = "Estrutura da matriz incompatível"
    ))
  }

  ids <- as.character(produtos$produto_id)

  if (!is.null(grupo) && grupo != "Todos") {
    ids <- as.character(
      produtos$produto_id[as.character(produtos$grupo_carga) == grupo]
    )
  }

  if (!is.null(produto_chave) && produto_chave != "Todos") {
    codigo <- sub("^.*\\|", "", produto_chave)
    ids <- intersect(ids, codigo)
  }

  sel <- as.character(od$produto_id) %in% ids
  valores <- od$ton_2050[sel]
  valores <- valores[is.finite(valores)]

  total <- if (length(valores)) sum(valores) else NA_real_

  list(
    valor_t = total,
    rotulo = "Volume da matriz 2050",
    problema = ""
  )
}

distancia_formatar_volume <- function(x) {
  if (!length(x) || !is.finite(x)) return("Indisponível")

  if (abs(x) >= 1e6) {
    return(paste0(
      formatC(
        x / 1e6,
        format = "f", digits = 2,
        big.mark = ".", decimal.mark = ","
      ),
      " mi t"
    ))
  }

  if (abs(x) >= 1e3) {
    return(paste0(
      formatC(
        x / 1e3,
        format = "f", digits = 1,
        big.mark = ".", decimal.mark = ","
      ),
      " mil t"
    ))
  }

  paste0(
    formatC(
      x,
      format = "f", digits = 0,
      big.mark = ".", decimal.mark = ","
    ),
    " t"
  )
}

distancia_formatar_km <- function(x, sinal = FALSE) {
  if (!length(x) || !is.finite(x)) return("Indisponível")
  prefixo <- if (sinal && x > 0) "+" else ""
  paste0(
    prefixo,
    formatC(
      x,
      format = "f", digits = 1,
      big.mark = ".", decimal.mark = ","
    ),
    " km"
  )
}

distancia_formatar_pct <- function(x, sinal = FALSE) {
  if (!length(x) || !is.finite(x)) return("Indisponível")
  prefixo <- if (sinal && x > 0) "+" else ""
  paste0(
    prefixo,
    formatC(
      x,
      format = "f", digits = 1,
      big.mark = ".", decimal.mark = ","
    ),
    "%"
  )
}

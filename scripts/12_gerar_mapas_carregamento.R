# PNL2050 | Mapas principais em lote (versao otimizada)
# Executar com o painel parado.
# Gera um mapa colorido por modo para cada campo/cenario.
# Os mapas individuais por modo permanecem para uma futura exportacao sob demanda.
# O codigo 95 destaca os links que acumulam 95% das passagens.
# O recorte >0,1 t permanece disponivel no Shiny como opcao detalhada.

local({
  pasta_painel <- getOption(
    "pnl2050.pasta", "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  )

  # NULL: selecao fixa do 102 (42 produtos de carga + 6 grupos).
  campos_gerar <- NULL

  # Um mapa por produto/cenario; a cor continua identificando cada modo.
  modos_gerar <- "Todos"

  # Gera apenas o recorte principal de 95% das passagens.
  coberturas_gerar <- 95L

  resolucao_dpi <- 600L
  estilo_mapas <- "102"
  forcar_geracao <- TRUE

  if (!file.exists(file.path(pasta_painel, "app.R"))) {
    stop("Confira pasta_painel: app.R nao encontrado.", call. = FALSE)
  }
  pacotes <- c("ggplot2", "dplyr", "sf", "geobr", "rnaturalearth", "rnaturalearthdata", "digest", "shiny")
  faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes)) {
    stop("Instale os pacotes antes de gerar mapas: ",
         paste(faltantes, collapse = ", "), call. = FALSE)
  }

  modulos <- c(
    "dados.R", "graficos.R", "mapas_portos.R", "ferrovias_rede.R",
    "carregamentos_dados.R", "carregamentos_mapas.R",
    "carregamentos_arquivos.R"
  )
  for (f in modulos) {
    caminho <- file.path(pasta_painel, "R", f)
    if (!file.exists(caminho)) stop("Modulo ausente: ", caminho, call. = FALSE)
    source(caminho, local = TRUE, encoding = "UTF-8")
  }

  if (!exists("alinhar_links_png_102", mode = "function"))
    stop("Atualize R/carregamentos_arquivos.R na raiz do painel com o modulo deste pacote.", call. = FALSE)

  # Arquivo confirmado na pasta de meta_v03. Corrige apenas a resolucao usada
  # neste lote, sem renomear o GPKG nem alterar cadastros de outras abas.
  origem_carregamento_cadastro <- origem_carregamento
  origem_carregamento <- function(pasta, id) {
    if (identical(as.character(id), "meta_v03")) {
      confirmado <- file.path(pasta, "02_cenarios", "meta_v03", "01_brutos", "02_rede", "meta_v03_final.gpkg")
      if (file.exists(confirmado)) return(list(arquivo = normalizePath(confirmado, winslash = "/"), camada = "links"))
    }
    origem_carregamento_cadastro(pasta, id)
  }

  # Nao e necessario alterar app.R ou ui.R para executar a geracao em lote.
  cadastro <- ler_cenarios(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  cenario_alvo <- Sys.getenv("PNL_CENARIO_ID", unset = "")
  if (nzchar(cenario_alvo)) {
    if (!cenario_alvo %in% cadastro$cenario_id) {
      stop("Cenario ausente em cenarios.csv: ", cenario_alvo, call. = FALSE)
    }
    cadastro <- cadastro[cadastro$cenario_id == cenario_alvo, , drop = FALSE]
  }

  # Reusa os dados preparados quando as fontes e parametros continuam validos.
  # Mantem o parametro de simplificacao ja usado, sem alterar outras abas.
  for (id in cadastro$cenario_id) {
    arq <- file.path(carregamento_raiz(pasta_painel, id), "manifesto.rds")
    m <- if (file.exists(arq)) readRDS(arq) else NULL
    tolerancia <- if (!is.null(m$tolerancia_m)) m$tolerancia_m else 500
    preparar_carregamento(pasta_painel, id, tolerancia_m = tolerancia, forcar = FALSE)
  }
  campos_gerar <- referencia_campos_102()$campo
  cat("\n=================================================\n")
  cat(" PNL2050 - MAPAS DO 102 INTEGRADOS AO SHINY\n")
  cat("=================================================\n")
  cat("Versao: 102-48-links-v3\n")
  cat("Cenarios selecionados: ", nrow(cadastro), "\n", sep = "")
  cat("Por cenario: 48 mapas | Todos os modos juntos, com cores do 102\n")
  cat("Cobertura: 95% das passagens (codigo 95)\n")
  cat("Estilo: ", estilo_mapas, " | DPI: ", resolucao_dpi, "\n\n", sep = "")

  inicio <- Sys.time()
  resumo <- gerar_mapas_carregamento(
    pasta = pasta_painel,
    cadastro = cadastro,
    campos = campos_gerar,
    modos = modos_gerar,
    coberturas = coberturas_gerar,
    dpi = resolucao_dpi,
    estilo = estilo_mapas,
    forcar = forcar_geracao
  )

  cat("\nResumo:\n")
  print(as.data.frame(table(resumo$cenario_id, resumo$status)), row.names = FALSE)
  cat("Tempo total: ", round(as.numeric(difftime(Sys.time(), inicio, units = "mins")), 1), " min\n", sep = "")
  if (any(resumo$status == "Erro")) {
    warning("Houve falhas. Consulte 03_comparacoes/mapas_carregamento/geracao_mapas.csv")
  } else {
    message("Mapas principais preparados. Mapas antigos NAO foram apagados.")
  }
})

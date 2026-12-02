# Execute com o painel parado. Basta executar este script para preparar a aba.
local({
  pasta_painel <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
  baixar_geografia <- TRUE
  pasta_camadas_anteriores <- "" # Opcional: pasta 02_camadas_espaciais do script anterior.
  preparar_pontos_municipais <- FALSE # Regiões Imediatas são o padrão dos mapas.
  arquivo_shp_municipios <- "" # Opcional: caminho de BR_Municipios_2022.shp já baixado.
  forcar_reprocessamento <- FALSE

  if (!file.exists(file.path(pasta_painel, "app.R"))) stop("Confira pasta_painel no início deste script.", call. = FALSE)
  for (f in c("matrizes_dados.R", "matrizes_regioes.R", "matrizes_instalacao.R"))
    source(file.path(pasta_painel, "R", f), local = TRUE, encoding = "UTF-8")
  faltantes <- c("data.table", "sf", "jsonlite")[!vapply(c("data.table", "sf", "jsonlite"), requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes)) install.packages(faltantes, repos = "https://cloud.r-project.org")
  for (p in c("data.table", "sf")) matriz_exigir(p)

  # Os .modelo são instalados somente quando ainda não existe cadastro manual.
  for (n in c("produtos_matrizes", "zonas_externas_matrizes")) {
    destino <- file.path(pasta_painel, "01_cadastros", paste0(n, ".csv"))
    if (!file.exists(destino)) {
      modelo <- file.path(pasta_painel, "01_cadastros", paste0(n, ".modelo.csv"))
      if (!file.copy(modelo, destino)) stop("Não foi possível instalar o cadastro ", n, call. = FALSE)
    }
  }
  geo_dir <- file.path(pasta_painel,"01_cadastros","geografia","matrizes")
  tem_pontos <- file.exists(file.path(geo_dir,"pontos_regioes_imediatas.rds")) ||
    file.exists(file.path(pasta_camadas_anteriores,"pontos_regioes_imediatas.rds")) ||
    file.exists(file.path(pasta_camadas_anteriores,"regioes_imediatas_geobr.rds"))
  if (baixar_geografia && !tem_pontos && !requireNamespace("geobr",quietly=TRUE)) install.packages("geobr",repos="https://cloud.r-project.org")
  if (baixar_geografia && requireNamespace("geobr",quietly=TRUE) && as.character(utils::packageVersion("geobr"))=="2.0.0") install.packages("geobr",repos="https://cloud.r-project.org")
  geo <- tryCatch(matriz_preparar_regioes(pasta_painel,pasta_camadas_anteriores,ano=2020L,baixar=baixar_geografia),error=function(e)e)
  if (inherits(geo,"error")) message("Regiões Imediatas ainda indisponíveis: ",conditionMessage(geo))
  if (preparar_pontos_municipais) {
    mun <- tryCatch(matriz_preparar_geografia(pasta_painel,baixar_geografia,arquivo_shp_municipios),error=function(e)e)
    if (inherits(mun,"error")) message("Pontos municipais ainda indisponíveis: ",conditionMessage(mun))
  }
  gc()

  cad <- matriz_csv(file.path(pasta_painel, "01_cadastros", "cenarios.csv"))
  ids <- cad$cenario_id[toupper(trimws(cad$ativo)) %in% c("SIM", "TRUE", "1")]
  fontes <- matriz_fontes(pasta_painel, ids)
  resumos <- list(); prontos <- character()
  for (i in seq_len(nrow(fontes))) {
    f <- fontes[i, ]
    if (!file.exists(f$arquivo_rds)) {
      resumos[[i]] <- data.frame(cenario_id = f$cenario_id, status = "Ainda sem matriz.rds", arquivo = f$arquivo_rds)
      next
    }
    if (f$arquivo_processado %in% prontos) {
      resumos[[i]] <- data.frame(cenario_id = f$cenario_id, status = "Demanda compartilhada pelo cadastro", arquivo = f$arquivo_rds)
      next
    }
    r <- tryCatch(matriz_preparar_arquivo(pasta_painel, f$arquivo_rds, f$arquivo_processado, forcar_reprocessamento), error = function(e) e)
    status <- if (inherits(r, "error")) conditionMessage(r) else r$status
    if (!inherits(r, "error")) prontos <- c(prontos, f$arquivo_processado)
    resumos[[i]] <- data.frame(cenario_id = f$cenario_id, status = status, arquivo = f$arquivo_rds)
    gc()
  }
  resumo <- if (length(resumos)) do.call(rbind, resumos) else data.frame()
  matriz_gravar_csv(resumo, file.path(pasta_painel, "03_comparacoes", "importacao_matrizes.csv"))
  print(resumo, row.names = FALSE)
  matriz_integrar(pasta_painel)
  if (!length(prontos)) message("A aba foi integrada, mas nenhuma matriz foi preparada. Confira o resumo acima.") else
    message("Preparação concluída. Abra o painel e selecione Matrizes OD. Somente 2023 e 2050 serão apresentados.")
})

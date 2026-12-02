# =============================================================================
# PNL2050 - Restaurar/copiar arquivos processados de PORTOS para a pasta portátil
# Não altera a pasta original. Apenas COPIA para 11a_painel_PNL2050.
# =============================================================================

origem <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
destino <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"

cenarios <- c("base_13a", "meta_v01", "meta_v02", "meta_v03")
arquivos <- c("portos.csv", "portos_produtos.csv")

cat("\n============================================================\n")
cat("PORTOS - CÓPIA PARA O PAINEL PORTÁTIL\n")
cat("============================================================\n\n")

resultado <- list()

for (id in cenarios) {
  pasta_origem <- file.path(origem, "02_cenarios", id, "02_processados")
  pasta_destino <- file.path(destino, "02_cenarios", id, "02_processados")

  dir.create(pasta_destino, recursive = TRUE, showWarnings = FALSE)

  for (arq in arquivos) {
    de <- file.path(pasta_origem, arq)
    para <- file.path(pasta_destino, arq)

    existe_origem <- file.exists(de)
    existe_destino_antes <- file.exists(para)

    status <- if (!existe_origem) {
      "Não existe na pasta original"
    } else {
      ok <- file.copy(de, para, overwrite = TRUE)
      if (isTRUE(ok)) "Copiado/atualizado" else "Falha ao copiar"
    }

    resultado[[length(resultado) + 1L]] <- data.frame(
      cenario_id = id,
      arquivo = arq,
      origem_existe = existe_origem,
      destino_existia = existe_destino_antes,
      destino_existe_agora = file.exists(para),
      tamanho_mb = if (file.exists(para)) round(file.info(para)$size / 1024^2, 3) else NA_real_,
      status = status,
      stringsAsFactors = FALSE
    )
  }
}

resumo <- do.call(rbind, resultado)

print(resumo, row.names = FALSE)

cat("\n------------------------------------------------------------\n")
cat("CHECAGEM FINAL - arquivos que o painel espera\n")
cat("------------------------------------------------------------\n")

checagem <- do.call(rbind, lapply(cenarios, function(id) {
  caminho <- file.path(destino, "02_cenarios", id, "02_processados", "portos.csv")
  data.frame(
    cenario_id = id,
    caminho = caminho,
    existe = file.exists(caminho),
    linhas = if (file.exists(caminho)) {
      tryCatch(nrow(read.csv(caminho, check.names = FALSE, stringsAsFactors = FALSE,
                             fileEncoding = "UTF-8-BOM")),
               error = function(e) NA_integer_)
    } else NA_integer_,
    stringsAsFactors = FALSE
  )
}))

print(checagem, row.names = FALSE)

if (all(checagem$existe)) {
  cat("\nOK: os quatro cenários têm portos.csv na pasta portátil.\n")
} else {
  faltantes <- checagem$cenario_id[!checagem$existe]
  cat("\nATENÇÃO: ainda faltam portos.csv para: ",
      paste(faltantes, collapse = ", "), "\n", sep = "")
}

cat("\nAgora feche o painel se estiver aberto e rode novamente:\n")
cat('shiny::runApp("S:/CGIP/Atividades_modelo/11a_painel_PNL2050")\n')

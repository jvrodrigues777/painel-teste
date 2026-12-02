# Execute antes de abrir o painel para preparar as redes em lote.
# Os GeoPackages são lidos sem alterar os arquivos brutos.
local({
  APP_DIR <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
  source(file.path(APP_DIR, "00_config", "configuracao.R"), local = TRUE, encoding = "UTF-8")
  for (f in c("dados.R", "ferrovias_rede.R", "ferrovias_saff.R"))
    source(file.path(APP_DIR, "R", f), local = TRUE, encoding = "UTF-8")
  ids <- ler_cenarios(arquivo_cenarios)$cenario_id
  redes <- carregar_redes_ferro(APP_DIR, ids)
  resumo <- lapply(ids, function(id) {
    r <- redes$redes[[id]]
    data.frame(cenario_id = id, links_dirigidos = if (is.null(r)) NA_integer_ else nrow(r$links),
      links_fisicos = if (is.null(r)) NA_integer_ else length(unique(r$links$fisico)),
      produtos = if (is.null(r)) NA_integer_ else length(r$produtos_disponiveis),
      status = if (is.null(r)) unname(redes$problemas[id]) else "Importado", stringsAsFactors = FALSE)
  })
  resumo <- do.call(rbind, resumo)
  dir.create(pasta_comparacoes, recursive = TRUE, showWarnings = FALSE)
  write.table(resumo, file.path(pasta_comparacoes, "importacao_redes_ferroviarias.csv"), sep = ";", row.names = FALSE, fileEncoding = "UTF-8", na = "")
  print(resumo, row.names = FALSE)
  # SAFF é preparado mesmo quando não existe GeoPackage da Base 13A.
  saff <- tryCatch(carregar_saff_independente(APP_DIR, produtos_rede_ferro(APP_DIR)), error = function(e) e)
  if (inherits(saff, "error")) message("SAFF: ", conditionMessage(saff)) else {
    z <- saff$fluxos
    print(aggregate(cbind(tu, tku) ~ status_rota, z, sum), row.names = FALSE)
    message("Malha SAFF independente: ", sum(saff$tem_geometria), " trechos com desenho no SHP.")
  }
  message("Importação concluída. Abra o painel e confira Ferrovias. Redes indisponíveis estão identificadas no resumo acima.")
})

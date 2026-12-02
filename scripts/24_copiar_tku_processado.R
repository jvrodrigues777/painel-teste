ANTIGA <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
NOVA   <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"

cenarios <- c("base_13a", "meta_v01", "meta_v02", "meta_v03")

for (id in cenarios) {
  origem <- file.path(ANTIGA, "02_cenarios", id, "02_processados", "tku.csv")
  destino <- file.path(NOVA, "02_cenarios", id, "02_processados", "tku.csv")

  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)

  if (!file.exists(origem)) {
    cat(id, "-> NÃO ENCONTRADO\n")
    next
  }

  ok <- file.copy(origem, destino, overwrite = TRUE)
  cat(id, if (ok) "-> copiado\n" else "-> ERRO AO COPIAR\n")
}

cat("\nArquivos TKU na pasta nova:\n")
print(list.files(NOVA, pattern = "^tku\\.csv$", recursive = TRUE,
                 full.names = TRUE, ignore.case = TRUE))

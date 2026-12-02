# Executar no Console após parar o Shiny. Apenas lê a instalação; não altera dados.
pasta_verificacao <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
if (!dir.exists(pasta_verificacao)) {
  origem_script <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  pasta_verificacao <- if (!is.null(origem_script)) dirname(dirname(normalizePath(origem_script, winslash = "/"))) else getwd()
}
cat("Pasta verificada: ", pasta_verificacao, "\n", sep = "")
cat("Diretório atual do R: ", getwd(), "\n", sep = "")
pacotes_verificacao <- c("shiny", "ggplot2", "DT", "plotly")
for (p in pacotes_verificacao)
  cat("Pacote ", p, ": ", if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "NÃO INSTALADO", "\n", sep = "")
arquivos_verificacao <- c("app.R", "00_config/configuracao.R", "R/dados.R", "R/ui.R", "R/mapas_portos.R", "R/produtos_portos.R",
  "01_cadastros/cenarios.csv", "01_cadastros/associacao_pontos_complexos.csv", "01_cadastros/produtos_portuarios.csv",
  "01_cadastros/localizacao_complexos.csv", "www/dados/america_sul.csv", "www/mapas_portos.js",
  "06_observados/antaq/02_processados/portos_complexos_2023.csv")
for (a in arquivos_verificacao)
  cat(if (file.exists(file.path(pasta_verificacao, a))) "OK      " else "AUSENTE ", a, "\n", sep = "")
arquivo_cadastro_verificacao <- file.path(pasta_verificacao, "01_cadastros/cenarios.csv")
if (file.exists(arquivo_cadastro_verificacao)) {
  cadastro_verificacao <- tryCatch(read.table(arquivo_cadastro_verificacao, header = TRUE, sep = ";", quote = "\"", comment.char = "",
    colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM"), error = function(e) e)
  if (inherits(cadastro_verificacao, "error")) cat("ERRO no cadastro: ", conditionMessage(cadastro_verificacao), "\n", sep = "") else
    if (!all(c("cenario_id", "ativo") %in% names(cadastro_verificacao))) cat("ERRO: cabeçalhos do cadastro diferentes do esperado.\n") else {
      ids_verificacao <- cadastro_verificacao$cenario_id[toupper(trimws(cadastro_verificacao$ativo)) %in% c("SIM", "TRUE", "1")]
      cat("Cenários ativos: ", paste(ids_verificacao, collapse = ", "), "\n", sep = "")
      for (id in ids_verificacao) for (tipo in c("tku", "portos", "ferrovias")) {
        a <- file.path("02_cenarios", id, "02_processados", paste0(tipo, ".csv"))
        cat(if (file.exists(file.path(pasta_verificacao, a))) "OK      " else "AUSENTE ", a, "\n", sep = "")
      }
    }
}
cat("Fim da verificação. Se os gráficos continuarem vazios, copie esta saída e a mensagem de erro do Shiny.\n")

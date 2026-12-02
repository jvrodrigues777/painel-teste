# Reprocessamento opcional: os resultados entregues já estão preparados.
# Defina os caminhos nas linhas abaixo. Não depende de projeto RStudio.
pasta_painel <- "S:/CGIP/Atividades_modelo/11_painel_PNL2050"
arquivo_planilha <- file.path(pasta_painel, "06_observados", "saff", "01_brutos", "dados_saff_completo.xlsx")
arquivo_malha <- file.path(pasta_painel, "06_observados", "saff", "01_brutos", "ShapeFile mar-2026.zip")
arquivo_script <- file.path(pasta_painel, "scripts", "preparar_saff.py")
ano_observado <- 2023L

for (caminho in c(arquivo_planilha, arquivo_malha, arquivo_script)) {
  if (!file.exists(caminho)) stop("Arquivo não encontrado: ", caminho, call. = FALSE)
}

# A preparação usa somente a biblioteca padrão do Python 3.10 ou superior.
# O painel lê os arquivos prontos e não precisa de Python para abrir.
comando_python <- ""
argumentos_python <- character()
for (nome in c("py", "python", "python3")) {
  executavel <- unname(Sys.which(nome))
  if (!nzchar(executavel)) next
  prefixo <- if (nome == "py") "-3" else character()
  versao <- tryCatch(suppressWarnings(system2(executavel, c(prefixo, "--version"),
    stdout = TRUE, stderr = TRUE)), error = function(e) character())
  linha <- versao[grepl("^Python 3\\.", versao)]
  if (!length(linha)) next
  numero <- sub("^Python ([0-9.]+).*", "\\1", linha[1])
  if (utils::compareVersion(numero, "3.10") < 0L) next
  comando_python <- executavel
  argumentos_python <- prefixo
  break
}
if (!nzchar(comando_python)) stop(
  "Não foi encontrado Python 3.10 ou superior. Os CSVs e a conferência entregues continuam disponíveis; ",
  "Python é necessário somente para gerar uma nova preparação.", call. = FALSE)

citar <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")
argumentos <- c(argumentos_python, citar(arquivo_script), "--planilha", citar(arquivo_planilha),
  "--malha", citar(arquivo_malha), "--saida", citar(pasta_painel), "--ano", as.character(ano_observado))
status <- system2(comando_python, argumentos)
if (status != 0L) stop("Preparação SAFF não concluída. Confira a mensagem acima.", call. = FALSE)
message("Preparação concluída. Abra 06_observados/saff/CONFERIR_SAFF.html para conferir os resultados.")

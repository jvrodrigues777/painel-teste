# Executar uma vez por computador. O app não instala pacotes durante o uso.
pacotes <- c(
  "shiny", "ggplot2", "DT", "plotly", "sf", "igraph",
  "data.table", "readxl", "jsonlite", "htmltools", "htmlwidgets"
)
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes, repos = "https://cloud.r-project.org")
app_dir <- Sys.getenv("PNL2050_APP_DIR", unset = "S:/CGIP/Atividades_modelo/11a_painel_PNL2050")
if (!dir.exists(app_dir) && file.exists("app.R")) app_dir <- getwd()
shiny::runApp(app_dir)

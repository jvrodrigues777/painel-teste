# Execute este script no lugar da antiga validacao de Empreendimentos.
RAIZ_PAINEL <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
CENARIO_ID <- "meta_v01"
ARQUIVO_SQLITE <- file.path(RAIZ_PAINEL, "02_cenarios", CENARIO_ID,
                            "01_brutos", "03_carregamentos", "links_export.sqlite3")
if (!file.exists(ARQUIVO_SQLITE)) ARQUIVO_SQLITE <- file.choose()
env_emp <- new.env(parent = globalenv())
for (arq in c("dados.R", "produtos_portos.R", "ferrovias_rede.R",
              "carregamentos_dados.R", "emissoes_dados.R", "empreendimentos_dados.R")) {
  source(file.path(RAIZ_PAINEL, "R", arq), local = env_emp, encoding = "UTF-8")
}
resultado_validacao <- env_emp$emp_preparar_sqlite(
  pasta = RAIZ_PAINEL, id = CENARIO_ID, sqlite = ARQUIVO_SQLITE
)

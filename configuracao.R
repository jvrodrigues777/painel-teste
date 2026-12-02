# PASTA COMPARTILHADA: S:/CGIP/Atividades_modelo/11_painel_PNL2050
# Abrir pelo ABRIR_PAINEL.R ou com shiny::runApp() apontando para essa pasta.
# APP_DIR é a pasta do aplicativo aberto; os dados acompanham essa pasta.
pasta_painel <- APP_DIR
pasta_cadastro <- file.path(pasta_painel, "01_cadastros")
pasta_cenarios <- file.path(pasta_painel, "02_cenarios")
pasta_comparacoes <- file.path(pasta_painel, "03_comparacoes")
pasta_exportacoes <- file.path(pasta_painel, "04_exportacoes")
arquivo_cenarios <- file.path(pasta_cadastro, "cenarios.csv")

# A referência observada é compartilhada por todas as versões.
pasta_antaq <- file.path(pasta_painel, "06_observados", "antaq")
arquivo_antaq <- file.path(pasta_antaq, "02_processados", "portos_complexos_2023.csv")
arquivo_pontos_antaq <- file.path(pasta_cadastro, "pontos_complexos_antaq.csv")
arquivo_auditoria_antaq <- file.path(pasta_antaq, "03_auditoria", "cobertura_complexos_2023.csv")
arquivo_associacao_complexos <- file.path(pasta_cadastro, "associacao_pontos_complexos.csv")
arquivo_localizacao_complexos <- file.path(pasta_cadastro, "localizacao_complexos.csv")
arquivo_complexos <- file.path(pasta_cadastro, "complexos_portuarios.csv")
arquivo_produtos_portuarios <- file.path(pasta_cadastro, "produtos_portuarios.csv")
arquivo_antaq_produtos <- file.path(pasta_antaq, "02_processados", "portos_produtos_complexos_2023.csv")
arquivo_fundo_mapa <- file.path(pasta_painel, "www", "dados", "america_sul.csv")

# Recorte inicial. Novos cenários são encontrados no cadastro, sem mudar o app.
cenario_referencia_padrao <- "base_13a"
ano_observado_padrao <- "2023"
cenarios_iniciais <- c(cenario_referencia_padrao, "meta_v01")
numero_categorias_grafico <- 12L

# Caminhos opcionais de malha UF local (sem acesso externo em tempo de execução).
caminhos_ufs_locais <- function(pasta = pasta_painel) {
  origem <- Sys.getenv("PNL2050_UFS", unset = "")
  legado <- Sys.getenv("PNL2050_UFS_LEGADO", unset = "S:/CGIP/Atividades_modelo/01_cadastros/BR_UF_2022.shp")
  unique(c(
    if (nzchar(origem)) origem else character(),
    file.path(pasta, "01_cadastros", c(
      "estados.geojson", "BR_UF_2022.gpkg", "BR_UF_2022.shp",
      "estados.gpkg", "limites_estaduais.gpkg"
    )),
    if (nzchar(legado)) legado else character()
  ))
}

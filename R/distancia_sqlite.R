# ==============================================================================
# COMPATIBILIDADE - DISTÂNCIA MÉDIA
# A metodologia antiga baseada em LINK/TKU foi desativada.
# A aba usa resultado_distmed.rds gerado pelo script 24.
# ==============================================================================

# Este arquivo é mantido porque app.R já o carrega.
# As funções operacionais estão em distancia_dados.R.

distancia_caminho_sqlite <- function(pasta, id) {
  distancia_caminho(pasta, id)
}

preparar_distancia <- function(pasta, cadastro, ano_padrao = 2050L, forcar = FALSE) {
  r <- distancia_ler_resultados(
    pasta = pasta,
    cadastro = cadastro,
    ids = cadastro$cenario_id,
    ano_padrao = ano_padrao
  )

  data.frame(
    cenario_id = r$estados$cenario_id,
    ano = r$estados$ano,
    status = ifelse(r$estados$status == "Disponível", "Preparado", "Erro"),
    cobertura = r$estados$status,
    distancia_km = NA_real_,
    tku = NA_real_,
    carregamento_links_t = NA_real_,
    observacao = r$estados$observacao,
    stringsAsFactors = FALSE
  )
}

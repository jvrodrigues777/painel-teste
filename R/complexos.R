# Associação explícita dos links aos complexos; valores do modelo são preservados.
campos_associacao_complexos <- c("no", "fromno", "tono", "perfil", "sentido", "complexo_id", "complexo_nome", "uf_complexo", "municipio_modelo", "status_associacao", "fonte_associacao")

carregar_associacao_complexos <- function(arquivo) {
  vazio <- as.data.frame(setNames(rep(list(character()), length(campos_associacao_complexos)), campos_associacao_complexos), stringsAsFactors = FALSE)
  d <- tryCatch({
    if (!file.exists(arquivo)) stop("Cadastro de associação dos pontos aos complexos ainda não disponível.", call. = FALSE)
    z <- ler_csv(arquivo, ";")
    checar_colunas(z, campos_associacao_complexos, "Complexos portuários")
    z <- z[campos_associacao_complexos]
    if (anyDuplicated(z[c("no", "fromno", "tono", "perfil", "sentido")])) stop("Complexos: link/perfil/sentido associado mais de uma vez.", call. = FALSE)
    z$complexo_id <- texto(z$complexo_id, "")
    i <- nzchar(z$complexo_id)
    if (any(!nzchar(trimws(texto(z$complexo_nome[i], ""))))) stop("Complexos: nome ausente para associação preenchida.", call. = FALSE)
    z
  }, error = function(e) e)
  if (inherits(d, "error")) list(dados = vazio, problemas = conditionMessage(d)) else list(dados = d, problemas = character())
}

associar_modelo_complexos <- function(d, mapa) {
  d$tu <- as.numeric(d$tu)
  campos <- c("no", "fromno", "tono", "perfil", "sentido")
  j <- match(chave_antaq(d, campos), chave_antaq(mapa, campos))
  d$complexo_id <- texto(mapa$complexo_id[j], "")
  d$complexo_nome <- texto(mapa$complexo_nome[j], "Sem associação a complexo")
  d$municipio_modelo <- texto(mapa$municipio_modelo[j], "Não identificado")
  d$status_associacao <- texto(mapa$status_associacao[j], "Ponto ainda sem cadastro")
  d$fonte_associacao <- texto(mapa$fonte_associacao[j], "")
  d$uf_original <- d$uf
  uf <- texto(mapa$uf_complexo[j], "")
  i <- nzchar(d$complexo_id) & nzchar(uf)
  d$uf[i] <- uf[i]
  d
}

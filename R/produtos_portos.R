# Produtos são uma desagregação independente; nunca são somados aos totais por perfil.
carregar_produtos_portuarios <- function(arquivo) {
  if (!file.exists(arquivo)) stop("Cadastro de produtos ausente: 01_cadastros/produtos_portuarios.csv. Extraia todas as pastas da atualização.", call. = FALSE)
  z <- ler_csv(arquivo, ";")
  checar_colunas(z, c("produto_id", "produto", "perfil"), "Cadastro de produtos portuários")
  if (anyDuplicated(z$produto_id) || any(!nzchar(texto(z$produto_id, ""))))
    stop("Cada produto portuário deve possuir um código único.", call. = FALSE)
  z
}

carregar_cadastro_produtos_portuarios <- function(arquivo) {
  vazio <- data.frame(produto_id = character(), produto = character(), perfil = character())
  d <- tryCatch(carregar_produtos_portuarios(arquivo), error = function(e) e)
  if (inherits(d, "error")) list(dados = vazio, problemas = conditionMessage(d)) else list(dados = d, problemas = character())
}

carregar_antaq_produtos <- function(arquivo) {
  campos <- c(campos_antaq[campos_antaq != "tu"], "produto_id", "produto", "tu")
  vazio <- as.data.frame(setNames(rep(list(character()), length(campos)), campos), stringsAsFactors = FALSE)
  r <- tryCatch({
    if (!file.exists(arquivo)) stop("Arquivo ANTAQ por produto ainda não disponível.", call. = FALSE)
    z <- ler_csv(arquivo)
    checar_colunas(z, campos, "ANTAQ por produto")
    z <- z[campos]
    z$tu <- numero_seguro(z$tu, "ANTAQ por produto")
    if (any(z$ano != "2023") || any(!z$perfil %in% c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM")) ||
        any(!z$sentido %in% c("Embarcando", "Desembarcando")))
      stop("ANTAQ por produto: ano, perfil ou sentido inválido.", call. = FALSE)
    if (anyDuplicated(z[c("complexo_id", "municipio_id", "perfil", "sentido", "produto_id")]))
      stop("ANTAQ por produto: componente duplicado.", call. = FALSE)
    for (campo in campos[campos != "tu"])
      if (any(!nzchar(texto(z[[campo]], "")))) stop("ANTAQ por produto: campo ausente ", campo, call. = FALSE)
    z
  }, error = function(e) e)
  if (inherits(r, "error")) list(dados = vazio, problemas = conditionMessage(r)) else list(dados = r, problemas = character())
}

carregar_portos_produtos <- function(ids, pasta, produtos, totais) {
  r <- carregar_resultados(ids, "portos_produtos", pasta)
  chaves <- c("no", "fromno", "tono", "perfil", "sentido")

  # Produtos são indicadores independentes do modelo.
  # Portanto NÃO se exige que a soma dos produtos seja menor ou igual ao
  # total do grupo no mesmo ponto. A validação correta aqui é estrutural:
  #   1) produto existe no cadastro e pertence ao perfil informado;
  #   2) o ponto do produto existe no portos.csv do mesmo cenário;
  #   3) não há duplicidade da chave de totais por perfil.
  for (id in ids) {
    d <- r$dados[r$dados$cenario_id == id, , drop = FALSE]
    if (!nrow(d)) next

    problema <- tryCatch({
      ids_d <- as.character(d$produto_id)
      ids_cad <- as.character(produtos$produto_id)

      j <- match(ids_d, ids_cad)

      if (anyNA(j) || any(as.character(d$perfil) != as.character(produtos$perfil[j])))
        stop("Código de produto ou grupo diferente do cadastro de produtos portuários.", call. = FALSE)

      grupos <- totais[totais$cenario_id == id, , drop = FALSE]

      if (anyDuplicated(grupos[chaves]))
        stop("Totais por perfil têm ponto duplicado; confira a exportação.", call. = FALSE)

      chave_prod <- chave_antaq(d, chaves)
      chave_grupo <- chave_antaq(grupos, chaves)
      k <- match(chave_prod, chave_grupo)

      if (anyNA(k))
        stop("Há pontos/produtos sem o total por perfil correspondente.", call. = FALSE)

      NULL
    }, error = function(e) conditionMessage(e))

    if (!is.null(problema)) {
      r$problemas[id] <- problema
      r$dados <- r$dados[r$dados$cenario_id != id, , drop = FALSE]
    }
  }

  r
}

# Exclusao exata dos transbordos informados no Excel de 25/11/2026.
emp_filtrar_transbordos <- function(a, pasta) {
  arquivo <- file.path(pasta, "01_cadastros", "links_transbordo_excluir_empreendimentos.csv")
  if (!file.exists(arquivo)) stop("Lista de exclusao de transbordos nao encontrada: ", arquivo)
  excl <- read.csv2(arquivo, colClasses = "character", fileEncoding = "UTF-8-BOM", check.names = FALSE)
  if (!"fisico" %in% names(excl) || !"fisico" %in% names(a)) stop("Coluna fisico ausente na exclusao de transbordos.")
  chaves <- trimws(excl$fisico)
  if (anyNA(chaves) || any(!nzchar(chaves))) stop("Lista de transbordos contem chaves vazias.")
  a[!trimws(a$fisico) %in% unique(chaves), , drop = FALSE]
}

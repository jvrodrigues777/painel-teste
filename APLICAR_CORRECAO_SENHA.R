# ==============================================================================
# RESTAURAR COMPORTAMENTO DA SENHA - PNL2050 11A
#
# Em produção:
#   usa PNL2050_PASSWORD se estiver definida.
#
# Em ambiente local:
#   usa "PNL2050" como padrão.
#
# Cria backup do app.R antes de alterar.
# ==============================================================================

RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
APP <- file.path(RAIZ, "app.R")

if (!file.exists(APP)) {
  stop("Não encontrei app.R em: ", APP, call. = FALSE)
}

x <- readLines(APP, warn = FALSE, encoding = "UTF-8")
original <- x

# Backup
backup <- paste0(
  APP,
  ".backup_senha_",
  format(Sys.time(), "%Y%m%d_%H%M%S")
)

if (!file.copy(APP, backup, overwrite = FALSE)) {
  stop("Não consegui criar backup do app.R.", call. = FALSE)
}

# ---------------------------------------------------------------------------
# Localizar o início da configuração da senha.
# ---------------------------------------------------------------------------
i_senha <- grep(
  'senha_painel[[:space:]]*<-[[:space:]]*Sys.getenv\\("PNL2050_PASSWORD"',
  x
)

if (!length(i_senha)) {
  stop(
    "Não encontrei a linha de configuração PNL2050_PASSWORD no app.R. ",
    "Nada foi alterado.",
    call. = FALSE
  )
}

if (length(i_senha) > 1L) {
  stop(
    "Encontrei mais de uma configuração de senha no app.R. ",
    "Nada foi alterado.",
    call. = FALSE
  )
}

i <- i_senha[[1]]

# Substitui a linha independentemente de usar unset="" ou sem unset.
x[i] <- 'senha_painel <- Sys.getenv("PNL2050_PASSWORD", unset = "PNL2050")'

# ---------------------------------------------------------------------------
# Remover apenas o bloco que interrompe o app quando senha_painel está vazia:
#
# if (!nzchar(senha_painel)) {
#   stop(...)
# }
#
# O bloco pode ocupar várias linhas.
# ---------------------------------------------------------------------------
inicio_stop <- which(
  seq_along(x) > i &
  grepl("^\\s*if\\s*\\(\\s*!nzchar\\(senha_painel\\)\\s*\\)\\s*\\{\\s*$", x)
)

if (length(inicio_stop)) {
  j <- inicio_stop[[1]]

  # Encontrar o fechamento do bloco contando chaves.
  nivel <- 0L
  fim <- NA_integer_

  for (k in j:length(x)) {
    linha <- x[k]
    abre <- lengths(regmatches(linha, gregexpr("\\{", linha)))
    fecha <- lengths(regmatches(linha, gregexpr("\\}", linha)))

    # gregexpr retorna -1 quando não encontra; ajustar.
    if (grepl("\\{", linha)) nivel <- nivel + abre
    if (grepl("\\}", linha)) nivel <- nivel - fecha

    if (k > j && nivel <= 0L) {
      fim <- k
      break
    }
  }

  if (is.na(fim)) {
    stop(
      "Encontrei o bloco de validação da senha, mas não consegui determinar o fim. ",
      "O backup foi criado e o app.R não será salvo.",
      call. = FALSE
    )
  }

  x <- x[-seq.int(j, fim)]
}

# Garantir comentário claro antes da linha.
comentarios <- c(
  "# ------------------------------------------------------------------------------",
  "# ACESSO AO PAINEL",
  "# ------------------------------------------------------------------------------",
  "# Em produção, PNL2050_PASSWORD pode sobrescrever a senha padrão.",
  "# Em execução local, a senha padrão permanece PNL2050."
)

# Não duplicar cabeçalho se ele já existe logo antes.
faixa <- max(1L, i - 6L):max(1L, i - 1L)
if (!any(grepl("Em produção.*PNL2050_PASSWORD", x[faixa]))) {
  # Só adiciona duas linhas úteis imediatamente antes da configuração.
  pos <- match('senha_painel <- Sys.getenv("PNL2050_PASSWORD", unset = "PNL2050")', x)
  x <- append(
    x,
    c(
      "# Em produção, PNL2050_PASSWORD pode sobrescrever a senha padrão.",
      "# Em execução local, a senha padrão permanece PNL2050."
    ),
    after = pos - 1L
  )
}

# Verificações antes de salvar.
if (!any(x == 'senha_painel <- Sys.getenv("PNL2050_PASSWORD", unset = "PNL2050")')) {
  stop("A linha final da senha não ficou como esperado. Nada será salvo.", call. = FALSE)
}

if (any(grepl("!nzchar\\(senha_painel\\)", x))) {
  stop(
    "Ainda existe uma trava !nzchar(senha_painel) no app.R. ",
    "Nada será salvo.",
    call. = FALSE
  )
}

writeLines(x, APP, useBytes = TRUE)

cat("\n============================================================\n")
cat("CORREÇÃO DA SENHA APLICADA COM SUCESSO\n")
cat("============================================================\n")
cat("app.R:", APP, "\n")
cat("backup:", backup, "\n\n")
cat("Comportamento restaurado:\n")
cat("- servidor: usa PNL2050_PASSWORD, se configurada;\n")
cat("- local: usa senha padrão PNL2050.\n\n")
cat("Agora feche a sessão do painel e rode shiny::runApp() novamente.\n")

# Helpers compartilhados de filtros reativos sem dependência de abas específicas.

selecao_multipla <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x) & x != "Todos"]
  unique(x)
}

filtrar_porto_multi <- function(d, campo, escolha) {
  escolha <- selecao_multipla(escolha)
  if (!length(escolha)) return(d)
  d[!is.na(d[[campo]]) & as.character(d[[campo]]) %in% escolha, , drop = FALSE]
}

#' Cria atualizadores de selectInput/selectizeInput com proteção anti-eco e freezeReactiveValue.
criar_atualizador_filtros <- function(session, input) {
  memoria <- new.env(parent = emptyenv())

  mudou <- function(id, escolhas, selecionado, extra = NULL) {
    estado <- list(escolhas = escolhas, selecionado = as.character(selecionado), extra = extra)
    if (exists(id, memoria, inherits = FALSE) && identical(memoria[[id]], estado)) return(FALSE)
    memoria[[id]] <- estado
    TRUE
  }

  simples <- function(id, valores, todos = "Todos") {
    valores <- sort(unique(texto(valores, "Não informado")))
    escolhas <- c(todos, valores)
    atual <- shiny::isolate(input[[id]])
    if (is.null(atual) || !atual %in% escolhas) atual <- todos
    if (!mudou(id, escolhas, atual)) return(invisible(FALSE))
    if (!identical(as.character(shiny::isolate(input[[id]])), as.character(atual))) {
      shiny::freezeReactiveValue(input, id)
    }
    shiny::updateSelectInput(session, id, choices = escolhas, selected = atual)
    invisible(TRUE)
  }

  multiplo <- function(id, valores, rotulos = valores, label = NULL) {
    valores <- as.character(valores)
    rotulos <- as.character(rotulos)
    ok <- !is.na(valores) & nzchar(valores)
    valores <- valores[ok]
    rotulos <- rotulos[ok]
    keep <- !duplicated(valores)
    valores <- valores[keep]
    rotulos <- rotulos[keep]

    ord <- order(rotulos)
    valores <- valores[ord]
    rotulos <- rotulos[ord]

    atual <- selecao_multipla(shiny::isolate(input[[id]]))
    atual <- intersect(atual, valores)
    escolhas <- setNames(valores, rotulos)

    if (!mudou(id, escolhas, atual, extra = label)) return(invisible(FALSE))
    atual_bruto <- selecao_multipla(shiny::isolate(input[[id]]))
    if (!identical(sort(atual_bruto), sort(atual))) {
      shiny::freezeReactiveValue(input, id)
    }
    shiny::updateSelectizeInput(
      session, id,
      label = label,
      choices = escolhas,
      selected = atual,
      server = TRUE
    )
    invisible(TRUE)
  }

  list(simples = simples, multiplo = multiplo)
}

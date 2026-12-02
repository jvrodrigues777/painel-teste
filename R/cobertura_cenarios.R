# Caracteristicas declaradas na aba Cenarios do Excel fornecido.
# Disponibilidade de arquivos continua vindo do processamento real do painel.
cobertura_normalizar <- function(x) {
  z <- tolower(as.character(x))
  z <- chartr("áàâãäéèêëíìîïóòôõöúùûüç", "aaaaaeeeeiiiiooooouuuuc", z)
  z <- iconv(z, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  z[is.na(z)] <- ""
  tolower(gsub("[^A-Za-z0-9]", "", z))
}

cobertura_id <- function(x) {
  z <- tolower(trimws(as.character(x)))
  z <- gsub("[[:space:]-]+", "_", z)
  z <- sub("^base_v13a($|_)", "base_13a\\1", z)
  z
}

cobertura_da_grade <- function(grade) {
  grade <- as.matrix(grade)
  if (!nrow(grade) || !ncol(grade)) stop("A aba Cenarios esta vazia.", call. = FALSE)
  cab <- which(apply(grade, 1L, function(v) any(cobertura_normalizar(v) == "caracteristica")))
  if (length(cab) != 1L) stop("Cabecalho Caracteristica nao encontrado de forma unica na aba Cenarios.", call. = FALSE)
  linha <- cab[1]; col_car <- which(cobertura_normalizar(grade[linha, ]) == "caracteristica")
  if (length(col_car) != 1L || linha == nrow(grade)) stop("Estrutura invalida da aba Cenarios.", call. = FALSE)
  colunas <- which(seq_len(ncol(grade)) > col_car & !is.na(grade[linha, ]) & nzchar(trimws(grade[linha, ])))
  linhas <- seq.int(linha + 1L, nrow(grade))
  linhas <- linhas[!is.na(grade[linhas, col_car]) & nzchar(trimws(grade[linhas, col_car]))]
  caracteristicas <- trimws(grade[linhas, col_car])
  if (!length(colunas) || !length(linhas) || anyDuplicated(caracteristicas))
    stop("Confira os cenarios e as caracteristicas da planilha.", call. = FALSE)
  d <- data.frame(cenario_id = cobertura_id(grade[linha, colunas]),
    cenario_planilha = as.character(grade[linha, colunas]), stringsAsFactors = FALSE)
  for (i in seq_along(linhas)) d[[caracteristicas[i]]] <- as.character(grade[linhas[i], colunas])
  d
}

ler_caracteristicas_cenarios <- function(pasta) {
  excel <- file.path(pasta, "01_cadastros", "FatoresEmpreendimentos.xlsx")
  csv <- file.path(pasta, "01_cadastros", "caracteristicas_cenarios.csv")
  if (file.exists(excel) && requireNamespace("readxl", quietly = TRUE)) {
    abas <- readxl::excel_sheets(excel)
    j <- which(cobertura_normalizar(abas) == "cenarios")
    if (length(j) != 1L) stop("A aba Cenarios nao foi encontrada no Excel.", call. = FALSE)
    grade <- readxl::read_excel(excel, sheet = abas[j], col_names = FALSE,
      col_types = "text", .name_repair = "minimal")
    d <- cobertura_da_grade(grade)
  } else {
    if (!file.exists(csv)) stop("Copie os arquivos de caracteristicas para 01_cadastros.", call. = FALSE)
    d <- read.csv(csv, sep = ";", colClasses = "character", check.names = FALSE,
      fileEncoding = "UTF-8-BOM", na.strings = c("", "NA"), stringsAsFactors = FALSE)
  }
  if (!all(c("cenario_id", "cenario_planilha", "Matriz") %in% names(d)))
    stop("A fonte precisa conter cenario_id, cenario_planilha e Matriz.", call. = FALSE)
  d$cenario_id <- cobertura_id(d$cenario_id)
  if (anyNA(d$cenario_id) || any(!nzchar(d$cenario_id)) || anyDuplicated(d$cenario_id))
    stop("IDs de cenario vazios ou duplicados na fonte de caracteristicas.", call. = FALSE)
  d
}

cobertura_formatar_fator <- function(x) {
  x <- trimws(as.character(x))
  vazio <- is.na(x) | !nzchar(x)
  numero <- !vazio & grepl("^[+-]?[0-9]+([.,][0-9]+)?$", x)
  x[numero] <- formatC(as.numeric(sub(",", ".", x[numero], fixed = TRUE)),
    format = "f", digits = 2L, decimal.mark = ",")
  x[vazio] <- "Não informado"
  x
}

compor_cobertura_cenarios <- function(disponibilidade, cadastro, pasta, caracteristicas = NULL) {
  campos_status <- c("cenario_id", "nome", "tku", "portos", "ferrovias")
  if (!all(campos_status %in% names(disponibilidade)))
    stop("Estrutura de disponibilidade dos cenarios incompativel.", call. = FALSE)
  fonte <- if (is.null(caracteristicas)) ler_caracteristicas_cenarios(pasta) else caracteristicas
  ids_fonte <- cobertura_id(fonte$cenario_id)
  if (anyDuplicated(ids_fonte)) stop("Cenarios duplicados na fonte.", call. = FALSE)
  ids <- cobertura_id(disponibilidade$cenario_id)
  j <- match(ids, ids_fonte)
  # AON herda somente quando nao existe uma coluna especifica na planilha.
  herdado <- is.na(j) & grepl("_aon$", ids)
  j[herdado] <- match(sub("_aon$", "", ids[herdado]), ids_fonte)
  herdado <- herdado & !is.na(j)
  ano <- as.character(fonte$Matriz[j]); ano[is.na(ano) | !nzchar(trimws(ano))] <- "Não informado"
  d <- data.frame(ID = disponibilidade$cenario_id, Cenário = disponibilidade$nome,
    Matriz = ano, TKU = disponibilidade$tku, Portos = disponibilidade$portos,
    Ferrovias = disponibilidade$ferrovias, check.names = FALSE, stringsAsFactors = FALSE)
  fatores <- setdiff(names(fonte), c("cenario_id", "cenario_planilha", "Matriz"))
  for (campo in fatores) d[[campo]] <- cobertura_formatar_fator(fonte[[campo]][j])
  origem <- as.character(fonte$cenario_planilha[j])
  origem[herdado] <- paste0(origem[herdado], " (variante AON)")
  origem[is.na(j)] <- "Não consta na aba Cenários"
  d[["Referência na planilha"]] <- origem
  if ("descricao" %in% names(cadastro)) {
    desc <- as.character(cadastro$descricao[match(disponibilidade$cenario_id, cadastro$cenario_id)])
    desc[is.na(desc)] <- ""
    d[["Descrição"]] <- desc
  }
  d
}

tabela_cobertura_cenarios <- function(d) {
  fatores <- grep("^(Ferr_|Hidr_|Port_|Rodo_)", names(d), value = TRUE)
  z <- DT::datatable(d, rownames = FALSE, filter = "top", escape = TRUE,
    caption = htmltools::tags$caption(style = "caption-side:top;text-align:left;padding:8px 0;color:#667085;",
      "Ano da matriz e fatores da aba Cenários · variantes AON associadas ao cenário correspondente."),
    extensions = c("Buttons", "FixedColumns"),
    options = list(pageLength = 25L, lengthMenu = list(c(10L,25L,50L,-1L),c("10","25","50","Todos")),
      scrollX = TRUE, autoWidth = TRUE, deferRender = TRUE, fixedColumns = list(leftColumns = 2L),
      dom = "Blftip", buttons = c("copy", "csv", "excel"),
      columnDefs = list(list(targets = which(names(d) %in% c("Matriz", fatores)) - 1L, className = "dt-center")),
      language = list(search = "Pesquisar:", lengthMenu = "Mostrar _MENU_ cenários",
        info = "_START_ a _END_ de _TOTAL_ cenários", infoEmpty = "Sem cenários",
        zeroRecords = "Nenhum cenário neste recorte.",
        paginate = list(previous = "Anterior", "next" = "Próxima"))))
  if (length(fatores)) z <- DT::formatStyle(z, fatores,
    backgroundColor = DT::styleEqual(c("0,75","0,85","0,95","1,00","1,20","Por ferrovia"),
      c("#FFF0E6","#E7F7F4","#FFF5DD","#F1EFFB","#FCEAEC","#EAF0FF")),
    fontWeight = "500")
  htmlwidgets::prependContent(z, htmltools::tags$style(htmltools::HTML("
    .inicio-bottom-grid > .panel-card:has(#cadastro_tabela) {grid-column:1/-1;min-width:0;}
    #cadastro_tabela table.dataTable {font-size:12px;}
    #cadastro_tabela table.dataTable td {vertical-align:middle;}
    #cadastro_tabela table.dataTable td.dt-center {font-variant-numeric:tabular-nums;min-width:72px;}
  ")))
}

local({
  base <- "S:/CGIP/Atividades_modelo"
  origem <- file.path(base, "11a_painel_PNL2050")
  atual <- file.path(base, "11c_painel_PNL2050_publicacao")
  
  ler_cadastro <- function(pasta) {
    read.csv2(file.path(pasta, "01_cadastros", "cenarios.csv"),
              colClasses = "character", fileEncoding = "UTF-8-BOM",
              check.names = FALSE)
  }
  
  cadastro <- ler_cadastro(origem)
  stopifnot(all(c("cenario_id", "ativo") %in% names(cadastro)))
  ativos <- tolower(trimws(cadastro$ativo)) %in%
    c("sim", "s", "true", "t", "1", "yes", "y")
  ids <- trimws(cadastro$cenario_id[ativos])
  
  pastas <- basename(list.dirs(file.path(origem, "02_cenarios"),
                               recursive = FALSE, full.names = TRUE))
  tem_processados <- dir.exists(file.path(origem, "02_cenarios", ids,
                                          "02_processados"))
  na_11c <- dir.exists(file.path(atual, "02_cenarios", ids))
  
  cat("\nCenários ativos na 11a:", length(ids), "\n")
  print(data.frame(cenario = ids, processados_na_11a = tem_processados,
                   pasta_na_11c_atual = na_11c), row.names = FALSE)
  
  sem_cadastro <- setdiff(pastas, trimws(cadastro$cenario_id))
  if (length(sem_cadastro)) {
    cat("\nPastas da 11a sem cadastro:", paste(sem_cadastro, collapse = ", "), "\n")
  }
  if (!length(ids) || any(!tem_processados)) {
    stop("Confira os cenários ativos sem a pasta 02_processados antes de montar.")
  }
  
  montador <- file.path(origem, "01_montar_11c_enxuta (3).R")
  codigo <- readLines(montador, encoding = "UTF-8", warn = FALSE)
  esperado <- c(
    'incluir(modulo_cobertura, obrigatorio = TRUE)',
    'startsWith(f$assinatura, "6 ")'
  )
  if (!all(vapply(esperado, function(x) any(grepl(x, codigo, fixed = TRUE)),
                  logical(1)))) {
    stop("Selecione o montador corrigido que inclui a cobertura e valida Ferrovias na versão 6.")
  }
  
  linha_destino <- which(trimws(codigo) ==
                           'destino <- file.path(base, "11c_painel_PNL2050_publicacao")')
  if (length(linha_destino) != 1L) {
    stop("O montador selecionado usa outro formato para o destino.")
  }
  
  candidata <- tempfile("11c_candidata_", tmpdir = base)
  codigo[linha_destino] <- "  destino <- destino_candidato"
  ambiente <- new.env()
  ambiente$destino_candidato <- candidata
  eval(parse(text = codigo, encoding = "UTF-8"), envir = ambiente)
  
  cadastro_novo <- ler_cadastro(candidata)
  stopifnot(identical(trimws(cadastro_novo$cenario_id), ids))
  stopifnot(all(dir.exists(file.path(candidata, "02_cenarios", ids))))
  
  scripts <- c(
    "app.R", "R/ferrovias_ui.R", "R/ferrovias_server.R",
    "R/matrizes_ui.R", "R/carregamentos_server.R", "R/cobertura_cenarios.R"
  )
  hashes_origem <- tools::md5sum(file.path(origem, scripts))
  hashes_novos <- tools::md5sum(file.path(candidata, scripts))
  stopifnot(!anyNA(hashes_origem), identical(unname(hashes_origem),
                                             unname(hashes_novos)))
  
  cat("\n11c candidata conferida:", candidata, "\n")
  cat("Cenários conferidos:", length(ids), "\n")
})
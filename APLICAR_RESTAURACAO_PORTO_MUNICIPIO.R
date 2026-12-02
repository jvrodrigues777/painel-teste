# ==============================================================================
# RESTAURAR "PORTO MUNICÍPIO" NA ABA VERSÕES DO MODELO - PNL2050 11A
#
# Objetivo:
#   - Versões do modelo: todos os portos do modelo, agregados por porto_nome;
#   - ANTAQ 2023: permanece agregada por complexo portuário;
#   - mapas do modelo continuam usando localização dos complexos associados,
#     porque o cadastro geográfico atual é por complexo;
#   - gráficos, métricas e tabelas da aba modelo incluem TODOS os portos.
# ==============================================================================

RAIZ <- "S:/CGIP/Atividades_modelo/11a_painel_PNL2050"
if (!dir.exists(RAIZ)) stop("Raiz não encontrada: ", RAIZ, call. = FALSE)

arquivos <- unique(c(
  file.path(RAIZ, "app.R"),
  list.files(file.path(RAIZ, "R"), pattern = "\\.R$", full.names = TRUE, recursive = FALSE)
))
arquivos <- arquivos[file.exists(arquivos)]

ler <- function(a) paste(readLines(a, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
salvar <- function(txt, a) writeLines(strsplit(txt, "\n", fixed = TRUE)[[1]], a, useBytes = TRUE)

# ------------------------------------------------------------------------------
# 1. LOCALIZAR ARQUIVO DO SERVIDOR
# ------------------------------------------------------------------------------
servidor <- arquivos[vapply(arquivos, function(a) {
  x <- ler(a)
  grepl("porto_recorte <- reactive", x, fixed = TRUE) &&
    grepl("porto_comparacao <- reactive", x, fixed = TRUE) &&
    grepl("output$porto_metricas", x, fixed = TRUE)
}, logical(1))]

if (length(servidor) != 1L) {
  stop(
    "Esperava encontrar exatamente um arquivo com a lógica de portos; encontrei: ",
    paste(servidor, collapse = ", "),
    call. = FALSE
  )
}
servidor <- servidor[[1]]

backup_servidor <- paste0(servidor, ".backup_porto_municipio_", format(Sys.time(), "%Y%m%d_%H%M%S"))
if (!file.copy(servidor, backup_servidor, overwrite = FALSE)) stop("Falha ao criar backup do servidor.")

x <- ler(servidor)

# ------------------------------------------------------------------------------
# 2. FILTRO DO MODELO: PORTO MUNICÍPIO, NÃO COMPLEXO
# ------------------------------------------------------------------------------
old <- paste0(
'  porto_recorte <- reactive({\n',
'    d <- portos_associados()\n',
'    d <- d[toupper(d$perfil) != "TOTAL", , drop = FALSE]\n',
'    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("complexo_nome", "porto_complexo")))\n',
'      d <- filtrar_igual(d, par[1], input[[par[2]]])\n',
'    d <- filtrar_porto_multi(d, "perfil", input$porto_perfil)\n',
'    d\n',
'  })\n',
'  porto_filtrado <- reactive({\n',
'    d <- porto_recorte()\n',
'    d[nzchar(d$complexo_id), , drop = FALSE]\n',
'  })'
)

new <- paste0(
'  # Versões do modelo = TODOS os portos disponíveis no modelo, por Porto Município.\n',
'  # A associação a complexo é usada apenas onde ela é necessária (mapa/ANTAQ).\n',
'  porto_recorte <- reactive({\n',
'    d <- portos_associados()\n',
'    d <- d[toupper(d$perfil) != "TOTAL", , drop = FALSE]\n',
'    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("porto_nome", "porto_complexo")))\n',
'      d <- filtrar_igual(d, par[1], input[[par[2]]])\n',
'    d <- filtrar_porto_multi(d, "perfil", input$porto_perfil)\n',
'    d\n',
'  })\n',
'  porto_filtrado <- reactive(porto_recorte())'
)

if (!grepl(old, x, fixed = TRUE)) stop("Bloco porto_recorte esperado não encontrado. Nada foi salvo.")
x <- sub(old, new, x, fixed = TRUE)

# ------------------------------------------------------------------------------
# 3. COMPARAÇÃO DO MODELO POR PORTO_NOME
# ------------------------------------------------------------------------------
old <- '  porto_comparacao <- reactive(comparar(somar_categorias(porto_filtrado(), "complexo_nome", "tu")))'
new <- paste0(
'  porto_comparacao <- reactive(comparar(somar_categorias(porto_filtrado(), "porto_nome", "tu")))\n',
'\n',
'  # O cadastro de coordenadas atual é por complexo. Por isso, somente os mapas\n',
'  # continuam agregando os portos que possuem associação a complexo.\n',
'  porto_mapa_comparacao <- reactive({\n',
'    d <- porto_filtrado()\n',
'    d <- d[nzchar(d$complexo_id), , drop = FALSE]\n',
'    comparar(somar_categorias(d, "complexo_nome", "tu"))\n',
'  })'
)
if (!grepl(old, x, fixed = TRUE)) stop("Linha porto_comparacao esperada não encontrada. Nada foi salvo.")
x <- sub(old, new, x, fixed = TRUE)

# ------------------------------------------------------------------------------
# 4. SEPARAR VISUAL DO GRÁFICO (PORTO) DO VISUAL DO MAPA (COMPLEXO)
# ------------------------------------------------------------------------------
old <- paste0(
'  porto_visual <- reactive(preparar_portos_visuais(porto_comparacao(), localizacao_complexos()$dados,\n',
'    cadastro(), referencia(), porto_contexto(), "Movimentação nos pontos associados ao complexo"))'
)
new <- paste0(
'  # Mapa: usa os complexos associados, pois são eles que possuem coordenadas cadastradas.\n',
'  porto_visual <- reactive(preparar_portos_visuais(porto_mapa_comparacao(), localizacao_complexos()$dados,\n',
'    cadastro(), referencia(), porto_contexto(), "Portos associados exibidos no ponto de referência do complexo"))\n',
'\n',
'  # Gráfico: todos os portos do modelo, por Porto Município.\n',
'  porto_grafico_visual <- reactive({\n',
'    d <- porto_comparacao()\n',
'    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))\n',
'    d$tooltip <- vapply(seq_len(nrow(d)), function(i) {\n',
'      valor <- if (is.finite(d$valor[i])) paste0(num(d$valor[i], 2), " t · ", num(d$valor[i] / 1e6, 2), " mi t") else "Sem dado"\n',
'      paste0("<b>", esc(d$categoria[i]), "</b><br>", esc(d$cenario[i]), "<br><b>Volume: ", valor, "</b>")\n',
'    }, character(1))\n',
'    d\n',
'  })'
)
if (!grepl(old, x, fixed = TRUE)) stop("Bloco porto_visual esperado não encontrado. Nada foi salvo.")
x <- sub(old, new, x, fixed = TRUE)

# ------------------------------------------------------------------------------
# 5. MÉTRICAS / GRÁFICO / TABELA DO MODELO
# ------------------------------------------------------------------------------
x <- sub(
  'output$porto_metricas <- renderUI(metricas_pontos(porto_filtrado(), "complexo_id", "complexos"))',
  'output$porto_metricas <- renderUI(metricas_pontos(porto_filtrado(), "porto_nome", "portos"))',
  x, fixed = TRUE
)
x <- sub('      porto_visual(),\n      cadastro(),\n      selecionados(),\n      altura_ranking_portos(),',
         '      porto_grafico_visual(),\n      cadastro(),\n      selecionados(),\n      altura_ranking_portos(),',
         x, fixed = TRUE)
x <- sub('    names(d)[1] <- "Complexo portuário"', '    names(d)[1] <- "Porto município"', x, fixed = TRUE)

# ------------------------------------------------------------------------------
# 6. FILTRO LATERAL MUDA CONFORME A SUBABA
# ------------------------------------------------------------------------------
old <- paste0(
'  observeEvent(list(portos_resultados(), antaq_resultados()), {\n',
'    d <- associar_modelo_complexos(portos_resultados()$dados, associacao_complexos()$dados)\n',
'    a <- antaq_resultados()$dados\n',
'    atualizar_filtro("porto_uf", c(d$uf, a$uf)); atualizar_filtro("porto_sentido", c(d$sentido, a$sentido))\n',
'    atualizar_filtro_multiplo("porto_perfil", c(d$perfil, a$perfil))\n',
'    atualizar_filtro("porto_complexo", c(d$complexo_nome[nzchar(d$complexo_id)], a$complexo_nome))\n',
'  })'
)
new <- paste0(
'  observeEvent(list(portos_resultados(), antaq_resultados(), input$porto_analise), {\n',
'    d <- associar_modelo_complexos(portos_resultados()$dados, associacao_complexos()$dados)\n',
'    a <- antaq_resultados()$dados\n',
'    atualizar_filtro("porto_uf", c(d$uf, a$uf)); atualizar_filtro("porto_sentido", c(d$sentido, a$sentido))\n',
'    atualizar_filtro_multiplo("porto_perfil", c(d$perfil, a$perfil))\n',
'\n',
'    if (identical(input$porto_analise, "antaq")) {\n',
'      atualizar_filtro("porto_complexo", a$complexo_nome)\n',
'      updateSelectInput(session, "porto_complexo", label = "Complexo portuário")\n',
'    } else {\n',
'      atualizar_filtro("porto_complexo", d$porto_nome)\n',
'      updateSelectInput(session, "porto_complexo", label = "Porto município")\n',
'    }\n',
'  }, ignoreInit = FALSE)'
)
if (!grepl(old, x, fixed = TRUE)) stop("Observer do filtro de portos não encontrado. Nada foi salvo.")
x <- sub(old, new, x, fixed = TRUE)

# ------------------------------------------------------------------------------
# 7. RANKING: MODELO USA PORTOS; ANTAQ USA COMPLEXOS
# ------------------------------------------------------------------------------
x <- sub(
  'qtd <- if (is.null(n) || identical(n, "Todos")) "Todos os complexos" else paste0("Top ", n, " complexos")',
  'qtd <- if (is.null(n) || identical(n, "Todos")) {\n      if (identical(input$porto_analise, "antaq")) "Todos os complexos" else "Todos os portos"\n    } else {\n      paste0("Top ", n, if (identical(input$porto_analise, "antaq")) " complexos" else " portos")\n    }',
  x, fixed = TRUE
)

# Salvar servidor somente ao final das validações principais.
salvar(x, servidor)

# ------------------------------------------------------------------------------
# 8. UI: TEXTO GERAL E TEXTOS DA SUBABA MODELO
# ------------------------------------------------------------------------------
UI <- file.path(RAIZ, "R", "ui.R")
if (!file.exists(UI)) stop("R/ui.R não encontrado. O servidor já foi corrigido; restaure o backup se necessário.")
backup_ui <- paste0(UI, ".backup_porto_municipio_", format(Sys.time(), "%Y%m%d_%H%M%S"))
if (!file.copy(UI, backup_ui, overwrite = FALSE)) stop("Falha ao criar backup de R/ui.R.")

u <- ler(UI)

u <- sub(
  'hero("MOVIMENTAÇÃO PORTUÁRIA", "Complexos portuários", "Compare os volumes por complexo nas rodadas selecionadas e na referência ANTAQ 2023.")',
  'hero("MOVIMENTAÇÃO PORTUÁRIA", "Portos", "Nas versões do modelo, explore todos os portos por município. Na aba ANTAQ 2023, a comparação é agregada por complexo portuário.")',
  u, fixed = TRUE
)
u <- sub('sidebarPanel(width = 3, h3("Explorar complexos"),', 'sidebarPanel(width = 3, h3("Explorar portos"),', u, fixed = TRUE)
u <- sub('selectInput("porto_complexo", "Complexo portuário", "Todos")', 'selectInput("porto_complexo", "Porto município", "Todos")', u, fixed = TRUE)
u <- sub('panel("Localização e volume por complexo",', 'panel("Localização dos portos associados",', u, fixed = TRUE)
u <- sub(
  'p(class = "map-source", "Cada bolinha representa todo o complexo, em um porto/terminal de referência. Fundo e coordenadas estão incluídos no painel.")',
  'p(class = "map-source", "Os gráficos e tabelas incluem todos os portos do modelo por município. No mapa, somente portos associados a complexo usam o ponto de referência geográfico do complexo.")',
  u, fixed = TRUE
)
u <- sub(
  'panel("Volume por complexo portuário", "Milhões de toneladas. Passe o mouse sobre as barras para consultar os valores. Pontos associados ao mesmo complexo são somados uma única vez.",',
  'panel("Volume por porto município", "Milhões de toneladas. Todos os portos disponíveis no modelo são considerados neste gráfico.",',
  u, fixed = TRUE
)
u <- sub('panel("Diferenças por complexo", "Valores de cada complexo comparados com a referência inicial.",',
         'panel("Diferenças por porto", "Valores de cada porto município comparados com a referência inicial.",', u, fixed = TRUE)
u <- sub('panel("Pontos e associações", "Detalhamento dos volumes de origem, complexos e associações pendentes.",',
         'panel("Portos do modelo", "Detalhamento por porto município, perfil, sentido e associação quando disponível.",', u, fixed = TRUE)

salvar(u, UI)

cat("\n============================================================\n")
cat("PORTO MUNICÍPIO RESTAURADO NA ABA VERSÕES DO MODELO\n")
cat("============================================================\n")
cat("Servidor alterado:", servidor, "\n")
cat("Backup servidor:", backup_servidor, "\n")
cat("UI alterada:", UI, "\n")
cat("Backup UI:", backup_ui, "\n\n")
cat("Agora:\n")
cat("- Versões do modelo = todos os portos, por Porto Município;\n")
cat("- ANTAQ 2023 = complexos portuários;\n")
cat("- mapa do modelo = somente portos com associação geográfica a complexo;\n")
cat("- gráficos, métricas e tabelas = todos os portos do modelo.\n")
cat("\nFeche e abra novamente o painel.\n")

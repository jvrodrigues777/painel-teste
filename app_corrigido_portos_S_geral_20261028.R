# PNL 2050 | múltiplas rodadas | etapa 1
# Abrir: shiny::runApp("S:/CGIP/Atividades_modelo/11_painel_PNL2050")
pacotes <- c("shiny", "ggplot2", "DT")
faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltam)) stop("Instale os pacotes: ", paste(faltam, collapse = ", "),
                        ". Execute scripts/03_instalar_pacotes.R uma vez.", call. = FALSE)
library(shiny)
plotly_disponivel <- requireNamespace("plotly", quietly = TRUE)

# Localiza a pasta real do aplicativo sem depender do diretório de trabalho do RStudio.
# Isso evita falha quando shiny::runApp() é chamado a partir de outra pasta.
localizar_app_dir <- function() {
  candidatos <- unique(c(
    getwd(),
    "S:/CGIP/Atividades_modelo/11b_painel_PNL2050_publicacao"
  ))

  ok <- vapply(
    candidatos,
    function(p) file.exists(file.path(p, "00_config", "configuracao.R")),
    logical(1)
  )

  if (!any(ok)) {
    stop(
      "Não foi possível localizar a pasta do Painel PNL2050. ",
      "Confira se a pasta de publicação do Painel PNL2050 está acessível.",
      call. = FALSE
    )
  }

  normalizePath(candidatos[which(ok)[1]], winslash = "/", mustWork = TRUE)
}

APP_DIR <- localizar_app_dir()
source(file.path(APP_DIR, "00_config", "configuracao.R"), local = TRUE, encoding = "UTF-8")
for (arq in c("dados.R", "antaq.R", "complexos.R", "produtos_portos.R", "graficos.R", "mapas_portos.R", "ferrovias_rede.R", "ferrovias_saff.R", "mapas_ferrovias.R", "ferrovias_ui.R", "ferrovias_server.R", "matrizes_dados.R", "matrizes_regioes.R", "matrizes_ui.R", "matrizes_server.R", "carregamentos_dados.R", "carregamentos_mapas.R", "carregamentos_arquivos.R", "carregamentos_ui.R", "carregamentos_server.R", "emissoes_dados.R", "emissoes_graficos.R", "emissoes_ui.R", "emissoes_server.R", "distancia_dados.R", "distancia_sqlite.R", "distancia_graficos.R", "distancia_ui.R", "distancia_server.R", "custos_dados.R", "custos_graficos.R", "custos_server.R", "ui.R")) source(file.path(APP_DIR, "R", arq), local = TRUE, encoding = "UTF-8")

cadastro_inicial <- ler_cenarios(arquivo_cenarios)
selecionados_iniciais <- cadastro_inicial$cenario_id[cadastro_inicial$cenario_id %in% cenarios_iniciais]
if (!length(selecionados_iniciais)) selecionados_iniciais <- head(cadastro_inicial$cenario_id, 2)
# ------------------------------------------------------------------------------
# ACESSO AO PAINEL
# ------------------------------------------------------------------------------
# A senha deve ser definida fora do código pela variável de ambiente PNL2050_PASSWORD.
# Não mantenha senha padrão no repositório.
# Em produção, PNL2050_PASSWORD pode sobrescrever a senha padrão.
# Em execução local, a senha padrão permanece PNL2050.
senha_painel <- Sys.getenv("PNL2050_PASSWORD", unset = "PNL2050")


ui_painel <- construir_ui(cadastro_inicial, selecionados_iniciais)

ui_login <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body {
        height: 100%;
        margin: 0;
        background: #f4f6fb;
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Arial, sans-serif;
      }
      .pnl-login-page {
        min-height: 100vh;
        display: flex;
        align-items: center;
        justify-content: center;
        padding: 28px;
        background: linear-gradient(135deg, #f7f8fc 0%, #eef2f7 100%);
      }
      .pnl-login-card {
        width: min(460px, 94vw);
        background: #ffffff;
        border: 1px solid #e3e7ef;
        border-radius: 20px;
        box-shadow: 0 18px 55px rgba(38, 52, 74, 0.12);
        padding: 36px 38px 32px;
      }
      .pnl-login-kicker {
        font-size: 12px;
        font-weight: 700;
        letter-spacing: 0.12em;
        color: #6d7890;
        margin-bottom: 8px;
      }
      .pnl-login-title {
        font-size: 30px;
        line-height: 1.15;
        font-weight: 700;
        color: #26344a;
        margin: 0 0 8px;
      }
      .pnl-login-subtitle {
        color: #68758a;
        font-size: 15px;
        line-height: 1.5;
        margin-bottom: 26px;
      }
      .pnl-login-card .form-group { margin-bottom: 18px; }
      .pnl-login-card .form-control {
        height: 46px;
        border-radius: 10px;
        border-color: #cfd6e2;
        font-size: 16px;
      }
      .pnl-login-card .btn {
        width: 100%;
        height: 46px;
        border-radius: 10px;
        font-weight: 700;
        border: 0;
        background: #354466;
        color: #ffffff;
      }
      .pnl-login-card .btn:hover,
      .pnl-login-card .btn:focus {
        background: #26344a;
        color: #ffffff;
      }
      .pnl-login-error {
        margin-top: 14px;
        padding: 10px 12px;
        border-radius: 9px;
        background: #fff2f2;
        color: #a52a2a;
        font-size: 14px;
      }
      .pnl-login-footer {
        margin-top: 22px;
        padding-top: 18px;
        border-top: 1px solid #edf0f5;
        color: #8a94a6;
        font-size: 12px;
        line-height: 1.45;
      }
    "))
  ),
  div(
    class = "pnl-login-page",
    div(
      class = "pnl-login-card",
      div(class = "pnl-login-kicker", "PNL 2050"),
      h1(class = "pnl-login-title", "Painel de Resultados"),
      p(class = "pnl-login-subtitle",
        "Acesso restrito. Informe a senha para consultar os resultados do modelo."),
      passwordInput("senha_acesso", "Senha", placeholder = "Digite a senha"),
      actionButton("entrar_painel", "Acessar painel"),
      uiOutput("mensagem_login"),
      div(class = "pnl-login-footer",
        "Painel PNL 2050 · Ministério dos Transportes")
    )
  )
)

ui <- uiOutput("pagina_aplicacao")

server <- function(input, output, session) {
  autenticado <- reactiveVal(FALSE)
  erro_login <- reactiveVal(FALSE)

  output$pagina_aplicacao <- renderUI({
    if (isTRUE(autenticado())) ui_painel else ui_login
  })

  output$mensagem_login <- renderUI({
    if (!isTRUE(erro_login())) return(NULL)
    div(class = "pnl-login-error", "Senha incorreta. Tente novamente.")
  })

  observeEvent(input$entrar_painel, {
    senha_digitada <- if (is.null(input$senha_acesso)) "" else as.character(input$senha_acesso)
    if (identical(senha_digitada, senha_painel)) {
      erro_login(FALSE)
      autenticado(TRUE)
    } else {
      erro_login(TRUE)
      updateTextInput(session, "senha_acesso", value = "")
    }
  }, ignoreInit = TRUE)

  # Seleção e atualização independentes para cada pessoa que abrir o painel.
  cadastro <- reactiveVal(cadastro_inicial)
  revisao <- reactiveVal(0L)
  selecionados <- reactive({
    d <- cadastro()
    d$cenario_id[d$cenario_id %in% input$cenarios]
  })
  referencia <- reactive({
    ids <- selecionados()
    req(length(ids))
    if (!is.null(input$referencia) && input$referencia %in% ids) input$referencia else ids[1]
  })
  nome_cenario <- function(id) cadastro()$nome[match(id, cadastro()$cenario_id)]

  observeEvent(input$recarregar, {
    novo <- tryCatch(ler_cenarios(arquivo_cenarios), error = function(e) e)
    if (inherits(novo, "error")) {
      showNotification(conditionMessage(novo), type = "error", duration = 12)
      return()
    }
    atuais <- isolate(selecionados())
    atuais <- novo$cenario_id[novo$cenario_id %in% atuais]
    if (!length(atuais)) atuais <- head(novo$cenario_id, 2)
    cadastro(novo)
    revisao(isolate(revisao()) + 1L)
    updateSelectizeInput(session, "cenarios", choices = setNames(novo$cenario_id, novo$nome), selected = atuais)
    showNotification("Cadastro e resultados atualizados.", type = "message", duration = 4)
  })
  observeEvent(selecionados(), {
    ids <- selecionados()
    ref <- isolate(input$referencia)
    if (is.null(ref) || !ref %in% ids) ref <- if (length(ids)) ids[1] else character()
    updateSelectInput(session, "referencia", choices = setNames(ids, nome_cenario(ids)), selected = ref)
  }, ignoreInit = FALSE)

  output$recorte_global <- renderUI({
    ids <- selecionados()
    if (!length(ids)) return(div("Selecione ao menos um cenário na página inicial."))
    tagList(span(class = "global-label", "CENÁRIOS EM ANÁLISE"),
      lapply(ids, function(id) span(class = "cenario-chip",
        span(class = "chip-dot", style = paste0("background:", cadastro()$cor[match(id, cadastro()$cenario_id)])),
        nome_cenario(id))),
      span(class = "reference-label", paste("Referência:", nome_cenario(referencia()))))
  })
  disponibilidade <- reactive({ revisao(); status_cenarios(cadastro(), pasta_cenarios) })
  output$cadastro_tabela <- DT::renderDT({
    z <- disponibilidade()
    d <- cadastro()
    z$descricao <- d$descricao[match(z$cenario_id, d$cenario_id)]
    names(z) <- c("ID", "Cenário", "TKU", "Portos", "Ferrovias", "Descrição")
    dt_pnl(z)
  })
  output$resumo_inicio <- renderUI({
    ids <- selecionados()
    div(class = "inicio-stats",
      div(strong(nrow(cadastro())), span("cenários cadastrados")),
      div(strong(length(ids)), span("versões selecionadas")),
      div(strong(if (length(ids)) nome_cenario(referencia()) else "—"), span("referência das diferenças")))
  })

  output$inicio_referencia <- renderUI({
    ids <- selecionados()
    valor <- if (length(ids)) nome_cenario(referencia()) else "—"
    div(class = "ref-value", valor)
  })

  output$descritivos <- renderUI({
    ids <- selecionados()
    if (!length(ids)) return(p("Selecione uma ou mais versões para visualizar seus perfis."))

    limpar_home <- function(x) {
      x <- texto(x, "")
      ruim <- !nzchar(trimws(x)) |
        grepl("a completar|detalhamento a completar|hipóteses de custos|descrição a completar",
          x, ignore.case = TRUE)
      x[ruim] <- ""
      x
    }

    atributo_home <- function(rotulo, valor, icone) {
      valor <- limpar_home(valor)
      if (!nzchar(valor)) return(NULL)
      div(class = "home-version-attribute",
        span(class = "home-version-attribute-icon", icon(icone)),
        div(
          span(class = "home-version-attribute-label", rotulo),
          span(class = "home-version-attribute-value", valor)
        )
      )
    }

    div(class = "home-version-grid", lapply(ids, function(id) {
      d <- cadastro()[cadastro()$cenario_id == id, , drop = FALSE]
      desc <- limpar_home(d$descricao)

      atributos <- if (id == "base_13a") {
        tagList(
          atributo_home("Papel", "Referência das comparações", "bullseye"),
          atributo_home("Uso", "Indicadores e rede de referência", "layer-group")
        )
      } else {
        tagList(
          if ("empreendimentos" %in% names(d)) atributo_home("Empreendimentos", d$empreendimentos, "route"),
          if ("ajustes_rede" %in% names(d)) atributo_home("Rede", d$ajustes_rede, "project-diagram"),
          if ("matriz" %in% names(d)) atributo_home("Matriz", d$matriz, "table"),
          if ("custos" %in% names(d)) atributo_home("Custos", d$custos, "coins")
        )
      }

      div(class = "home-version-card",
        style = paste0("--scenario-color:", d$cor, ";"),
        div(class = "home-version-accent"),
        div(class = "home-version-head",
          div(
            div(class = "home-version-kicker",
              if (id == referencia()) "CENÁRIO DE REFERÊNCIA" else "CENÁRIO COMPARATIVO"),
            h4(d$nome)
          ),
          span(class = "home-version-status",
            if (id == referencia()) "Referência" else "Comparação")
        ),
        if (nzchar(desc)) p(class = "home-version-desc", desc),
        div(class = "home-version-attributes", atributos),
        if ("ano_matriz" %in% names(d) && nzchar(limpar_home(d$ano_matriz)))
          div(class = "home-version-footer", icon("calendar-alt"),
            paste("Matriz", limpar_home(d$ano_matriz)))
      )
    }))
  })

  # Carrega somente os cenários escolhidos; filtros da aba recortam esses dados.
  obter <- function(tipo) reactive({ revisao(); carregar_resultados(selecionados(), tipo, pasta_cenarios) })
  tku_resultados <- obter("tku")
  portos_resultados <- obter("portos")
  ferro_resultados <- obter("ferrovias")
  auditoria_resultados <- obter("auditoria_tku")
  pendencias_resultados <- obter("ferrovias_pendencias")
  antaq_resultados <- reactive({
    revisao()
    carregar_antaq(arquivo_antaq, arquivo_pontos_antaq, arquivo_auditoria_antaq)
  })
  produtos_portuarios_resultado <- reactive({ revisao(); carregar_cadastro_produtos_portuarios(arquivo_produtos_portuarios) })
  produtos_portuarios <- reactive(produtos_portuarios_resultado()$dados)
  antaq_produtos_resultados <- reactive({ revisao(); carregar_antaq_produtos(arquivo_antaq_produtos) })
  portos_produtos_resultados <- reactive({
    revisao()
    carregar_portos_produtos(selecionados(), pasta_cenarios, produtos_portuarios(), portos_resultados()$dados)
  })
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

  produto_selecionado <- reactive(length(selecao_multipla(input$porto_produto)) > 0L)
  portos_atuais <- reactive({
    if (!produto_selecionado()) return(portos_resultados()$dados)
    filtrar_porto_multi(portos_produtos_resultados()$dados, "produto_id", input$porto_produto)
  })
  localizacao_complexos <- reactive({ revisao(); carregar_localizacao_complexos(arquivo_localizacao_complexos, arquivo_complexos) })
  fundo_mapa_resultado <- reactive({ revisao(); carregar_fundo_mapa(arquivo_fundo_mapa) })
  fundo_mapa <- reactive(fundo_mapa_resultado()$dados)
  rede_ferro_estado <- registrar_ferrovias_rede(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  matrizes_estado <- registrar_matrizes(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  carregamentos_estado <- registrar_carregamentos(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  emissoes_estado <- registrar_emissoes(input, output, session, selecionados, referencia, cadastro, revisao, APP_DIR)
  distancia_estado <- registrar_distancia(input, output, session, selecionados, referencia, cadastro, revisao, APP_DIR)

  # ---------------------------------------------------------------------------
  # CUSTOS · múltiplos cenários
  # ---------------------------------------------------------------------------
  custos_estado <- registrar_custos(
    input, output, session,
    selecionados = selecionados,
    referencia = referencia,
    cadastro = cadastro,
    revisao = revisao,
    pasta = APP_DIR
  )

  associacao_complexos <- reactive({ revisao(); carregar_associacao_complexos(arquivo_associacao_complexos) })

  # Corrige nomes de portos/municípios que chegam dos arquivos processados
  # com perda do "S" inicial.
  #
  # A correção NÃO é feita por uma lista manual de cidades. O próprio cadastro
  # de associação é usado como referência: só acrescentamos "S" quando
  # "S" + nome_atual existe de fato em municipio_modelo.
  #
  # Exemplos:
  #   alvador  -> Salvador
  #   antana   -> Santana
  #   antarém  -> Santarém
  #   antos    -> Santos
  #   ão Luís  -> São Luís
  #   erra     -> Serra
  corrigir_nome_porto <- function(x, nomes_referencia) {
    x <- trimws(as.character(x))

    referencia <- unique(trimws(as.character(nomes_referencia)))
    referencia <- referencia[
      !is.na(referencia) &
      nzchar(referencia) &
      referencia != "Não identificado"
    ]

    candidato <- paste0("S", x)

    corrigir <- !is.na(x) &
      nzchar(x) &
      candidato %in% referencia

    x[corrigir] <- candidato[corrigir]
    x
  }

  portos_associados <- reactive({
    mapa <- associacao_complexos()$dados
    d <- associar_modelo_complexos(portos_atuais(), mapa)

    d$porto_nome <- corrigir_nome_porto(
      d$porto_nome,
      mapa$municipio_modelo
    )

    d
  })

  aviso_dados <- function(resultado) {
    if (!length(selecionados())) return(div(class = "insight", "Escolha ao menos um cenário no início."))
    p <- resultado$problemas
    if (!length(p)) return(NULL)
    div(class = "insight", strong("Disponibilidade neste recorte  "),
      paste(paste(nome_cenario(names(p)), p, sep = ": "), collapse = " · "))
  }
  output$tku_disponibilidade <- renderUI(aviso_dados(tku_resultados()))
  output$porto_disponibilidade <- renderUI(aviso_dados(portos_resultados()))
  output$ferro_disponibilidade <- renderUI(aviso_dados(ferro_resultados()))

  atualizar_filtro <- function(id, valores) {
    valores <- sort(unique(texto(valores, "Não informado")))
    escolhas <- c("Todos", valores)
    atual <- isolate(input[[id]])
    if (is.null(atual) || !atual %in% escolhas) atual <- "Todos"
    updateSelectInput(session, id, choices = escolhas, selected = atual)
  }

  atualizar_filtro_multiplo <- function(id, valores, rotulos = valores) {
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

    atual <- selecao_multipla(isolate(input[[id]]))
    atual <- intersect(atual, valores)

    updateSelectizeInput(
      session, id,
      choices = setNames(valores, rotulos),
      selected = atual,
      server = TRUE
    )
  }
  observeEvent(tku_resultados(), {
    d <- tku_resultados()$dados
    atualizar_filtro("tku_modo", d$modo[nzchar(d$modo)])
    atualizar_filtro("tku_grupo", d$grupo_carga[nzchar(d$grupo_carga)])
  })
  observeEvent(list(portos_resultados(), antaq_resultados(), input$porto_analise), {
    d <- associar_modelo_complexos(portos_resultados()$dados, associacao_complexos()$dados)
    a <- antaq_resultados()$dados
    atualizar_filtro("porto_uf", c(d$uf, a$uf)); atualizar_filtro("porto_sentido", c(d$sentido, a$sentido))
    atualizar_filtro_multiplo("porto_perfil", c(d$perfil, a$perfil))

    if (identical(input$porto_analise, "antaq")) {
      atualizar_filtro("porto_complexo", a$complexo_nome)
      updateSelectInput(session, "porto_complexo", label = "Complexo portuário")
    } else {
      atualizar_filtro("porto_complexo", d$porto_nome)
      updateSelectInput(session, "porto_complexo", label = "Porto município")
    }
  }, ignoreInit = FALSE)
  observeEvent(list(produtos_portuarios(), input$porto_perfil), {
    grupos <- selecao_multipla(input$porto_perfil)
    d <- produtos_portuarios()

    if (length(grupos)) {
      d <- d[d$perfil %in% grupos, , drop = FALSE]
    }

    # Mantém produtos já selecionados mesmo quando pertencem a outro grupo:
    # isso permite comparar, por exemplo, soja + minério simultaneamente.
    atuais <- selecao_multipla(isolate(input$porto_produto))
    if (length(atuais)) {
      extras <- produtos_portuarios()[produtos_portuarios()$produto_id %in% atuais, , drop = FALSE]
      d <- unique(rbind(d, extras))
    }

    atualizar_filtro_multiplo(
      "porto_produto",
      d$produto_id,
      paste0(d$produto, " · ", d$perfil)
    )
  }, ignoreInit = FALSE)
  observeEvent(input$porto_limpar, {
    for (id in c("porto_complexo", "porto_uf", "porto_sentido"))
      updateSelectInput(session, id, selected = "Todos")
    updateSelectizeInput(session, "porto_perfil", selected = character(0))
    updateSelectizeInput(session, "porto_produto", selected = character(0))
    updateSelectInput(session, "porto_ranking_n", selected = "12")
    updateSelectInput(session, "porto_ranking_base", selected = "antaq_observado")
    session$sendCustomMessage("pnlMapasBrasil", list())
  })

  # ---------------------------------------------------------------------------
  # Ranking dos complexos portuários
  # ---------------------------------------------------------------------------
  observeEvent(list(selecionados(), referencia(), cadastro()), {
    ids <- selecionados()
    ref <- if (length(ids)) referencia() else ""

    rotulos <- if (length(ids)) nome_cenario(ids) else character()
    if (length(ids) && nzchar(ref)) {
      rotulos[ids == ref] <- paste0(rotulos[ids == ref], " (referência)")
    }

    escolhas_ranking <- c(
      "Movimentação ANTAQ 2023" = "antaq_observado",
      if (length(ids)) setNames(ids, rotulos) else character(),
      "Maior diferença absoluta" = "diferenca_referencia"
    )

    atual <- isolate(input$porto_ranking_base)
    if (is.null(atual) || !atual %in% unname(escolhas_ranking)) {
      atual <- "antaq_observado"
    }

    updateSelectInput(
      session, "porto_ranking_base",
      choices = escolhas_ranking,
      selected = atual
    )
  }, ignoreInit = FALSE)

  porto_ranking_limite <- reactive({
    x <- input$porto_ranking_n
    if (is.null(x) || identical(x, "Todos")) return(Inf)
    n <- suppressWarnings(as.integer(x))
    if (!is.finite(n) || n < 1L) 12L else n
  })

  porto_ranking_nome_base <- reactive({
    base <- input$porto_ranking_base
    if (is.null(base) || identical(base, "antaq_observado")) {
      return("movimentação observada na ANTAQ 2023")
    }
    if (identical(base, "diferenca_referencia")) {
      if (identical(input$porto_analise, "antaq")) {
        return("maior diferença absoluta em relação à ANTAQ 2023")
      }
      return(paste0("maior diferença absoluta em relação a ", nome_cenario(referencia())))
    }
    nome <- nome_cenario(base)
    if (!length(nome) || is.na(nome) || !nzchar(nome)) nome <- base
    paste0("movimentação em ", nome)
  })
  par_mapas <- reactive({
    ids <- selecionados()
    if (!length(ids)) return(c("", ""))
    a <- input$porto_mapa_a
    if (is.null(a) || !a %in% ids) a <- referencia()
    outros <- setdiff(ids, a)
    b <- input$porto_mapa_b
    if (is.null(b) || !b %in% outros) b <- if (length(outros)) outros[1] else ""
    c(a, b)
  })
  observeEvent(list(selecionados(), cadastro(), input$referencia), {
    par <- par_mapas(); ids <- selecionados()
    updateSelectInput(session, "porto_mapa_a", choices = setNames(ids, nome_cenario(ids)), selected = par[1])
    outros <- setdiff(ids, par[1])
    updateSelectInput(session, "porto_mapa_b", choices = if (length(outros)) setNames(outros, nome_cenario(outros)) else c("Sem outra versão selecionada" = ""), selected = par[2])
  }, ignoreInit = FALSE)
  observeEvent(input$porto_mapa_a, {
    par <- par_mapas(); outros <- setdiff(selecionados(), par[1])
    updateSelectInput(session, "porto_mapa_b", choices = if (length(outros)) setNames(outros, nome_cenario(outros)) else c("Sem outra versão selecionada" = ""), selected = par[2])
  })
  porto_contexto <- reactive({
    grupos <- selecao_multipla(input$porto_perfil)
    produtos_ids <- selecao_multipla(input$porto_produto)

    grupo <- if (!length(grupos)) {
      "Todos os grupos"
    } else {
      paste(grupos, collapse = ", ")
    }

    produto <- if (!length(produtos_ids)) {
      "Todos os produtos"
    } else {
      nomes_prod <- produtos_portuarios()$produto[
        match(produtos_ids, produtos_portuarios()$produto_id)
      ]
      nomes_prod[is.na(nomes_prod) | !nzchar(nomes_prod)] <- produtos_ids[
        is.na(nomes_prod) | !nzchar(nomes_prod)
      ]
      paste(nomes_prod, collapse = ", ")
    }

    sentido <- if (is.null(input$porto_sentido) || input$porto_sentido == "Todos") {
      "Todos os sentidos"
    } else input$porto_sentido

    paste(grupo, produto, sentido, sep = " · ")
  })
  output$porto_produto_status <- renderUI({
    cadastro_erros <- produtos_portuarios_resultado()$problemas
    if (!produto_selecionado()) {
      if (!length(cadastro_erros)) return(NULL)
      return(div(class = "insight", strong("Produto indisponível neste momento. "),
        "Os gráficos por grupo de carga continuam disponíveis. ", paste(cadastro_erros, collapse = " · ")))
    }
    problemas <- portos_produtos_resultados()$problemas
    detalhes <- if (length(problemas)) lapply(names(problemas), function(id)
      p(strong(nome_cenario(id)), if (problemas[id] == "Ainda sem arquivo") "· volume por produto ainda não fornecido." else paste("·", problemas[id])))
    div(class = "insight", strong(porto_contexto()),
      "O filtro de produto usa o detalhamento ANTAQ recebido. Versões sem volume por produto ficam indisponíveis nesse recorte.", detalhes,
      lapply(c(cadastro_erros, antaq_produtos_resultados()$problemas), p))
  })
  output$porto_recursos_status <- renderUI({
    if (plotly_disponivel) return(NULL)
    div(class = "insight", strong("Mapas e informações interativas indisponíveis neste computador. "),
      "Os gráficos e tabelas continuam disponíveis. Execute o instalador de pacotes da atualização e reabra o painel para habilitar os mapas.")
  })
  observeEvent(ferro_resultados(), {
    d <- ferro_resultados()$dados
    atualizar_filtro("ferro_uf", d$uf); atualizar_filtro("ferro_grupo", d$ferrovia)
    atualizar_filtro("ferro_sentido", d$sentido); atualizar_filtro("ferro_perfil", d$perfil)
    atualizar_filtro("ferro_nome", d$estacao)
  })

  comparar <- function(d) {
    req(length(selecionados()))
    comparar_resultados(d, selecionados(), referencia(), cadastro())
  }
  tku_geral <- reactive({
    d <- tku_resultados()$dados
    d <- d[d$nivel == "geral", , drop = FALSE]
    d$categoria <- rep("Rede total", nrow(d))
    comparar(somar_categorias(d, "categoria", "tku"))
  })

  output$inicio_resultados <- renderUI({
    ids <- selecionados()
    if (!length(ids)) return(NULL)

    tku <- tryCatch(tku_geral(), error = function(e) data.frame())
    custo <- tryCatch(custos_estado$resultados()$geral, error = function(e) data.frame())

    nome <- function(id) nome_cenario(id)
    cor <- function(id) cadastro()$cor[match(id, cadastro()$cenario_id)]

    valores_tku <- setNames(rep(NA_real_, length(ids)), ids)
    valores_custo <- setNames(rep(NA_real_, length(ids)), ids)
    valores_unit <- setNames(rep(NA_real_, length(ids)), ids)

    for (id in ids) {
      zt <- tku[tku$cenario_id == id, , drop = FALSE]
      if (nrow(zt) && is.finite(zt$valor[1])) valores_tku[id] <- zt$valor[1]

      zc <- custo[custo$cenario_id == id, , drop = FALSE]
      if (nrow(zc)) {
        if (is.finite(zc$custo[1])) valores_custo[id] <- zc$custo[1]
        if (is.finite(zc$custo_por_tku[1])) valores_unit[id] <- zc$custo_por_tku[1]
      }
    }

    ref <- referencia()
    ref_tku <- valores_tku[ref]
    ref_custo <- valores_custo[ref]
    ref_unit <- valores_unit[ref]

    pct <- function(v, base) {
      if (!is.finite(v) || !is.finite(base) || base == 0) return("—")
      x <- 100 * (v / base - 1)
      paste0(if (x > 0) "+" else "", num(x, 1), "%")
    }

    fmt_tku <- function(x) if (is.finite(x)) paste0(num(x / 1e12, 3), " tri") else "—"
    fmt_custo <- function(x) if (is.finite(x)) paste0("R$ ", num(x / 1e9, 1), " bi") else "—"
    fmt_unit <- function(x) if (is.finite(x)) paste0("R$ ", num(x, 4), "/TKU") else "—"

    linha <- function(id, principal, variacao) {
      div(class = paste("home-ranking-row", if (id == ref) "reference" else ""),
        div(class = "home-ranking-name",
          span(class = "home-ranking-dot", style = paste0("background:", cor(id))),
          span(nome(id))
        ),
        div(class = "home-ranking-numbers",
          strong(principal),
          tags$small(if (id == ref) "Referência" else variacao)
        )
      )
    }

    ids_tku <- ids[is.finite(valores_tku[ids])]
    ids_custo <- ids[is.finite(valores_custo[ids])]
    ids_unit <- ids[is.finite(valores_unit[ids])]

    maior_tku <- if (length(ids_tku)) ids_tku[which.max(valores_tku[ids_tku])] else NA_character_
    menor_custo <- if (length(ids_custo)) ids_custo[which.min(valores_custo[ids_custo])] else NA_character_
    menor_unit <- if (length(ids_unit)) ids_unit[which.min(valores_unit[ids_unit])] else NA_character_

    card <- function(classe, icone, titulo, destaque, linhas) {
      div(class = paste("home-comparison-card", classe),
        div(class = "home-comparison-card-head",
          span(class = "home-comparison-icon", icon(icone)),
          div(
            div(class = "home-comparison-label", titulo),
            div(class = "home-comparison-highlight", destaque)
          )
        ),
        div(class = "home-ranking-list", linhas)
      )
    }

    div(class = "home-executive-results",
      div(class = "home-section-head split",
        div(
          h3("Indicadores comparativos"),
          p("Resultados das versões selecionadas em uma única leitura.")
        ),
        span(class = "home-reference-chip", icon("bullseye"),
          paste("Referência:", nome(ref)))
      ),
      div(class = "home-comparison-grid",
        card("tku", "chart-line", "Trabalho de transporte",
          if (!is.na(maior_tku)) paste("Maior TKU ·", nome(maior_tku)) else "TKU total",
          lapply(ids, function(id)
            linha(id, fmt_tku(valores_tku[id]), pct(valores_tku[id], ref_tku)))),
        card("cost", "coins", "Custo total",
          if (!is.na(menor_custo)) paste("Menor custo ·", nome(menor_custo)) else "Custo total",
          lapply(ids, function(id)
            linha(id, fmt_custo(valores_custo[id]), pct(valores_custo[id], ref_custo)))),
        card("unit", "tachometer-alt", "Custo unitário",
          if (!is.na(menor_unit)) paste("Menor R$/TKU ·", nome(menor_unit)) else "Custo por TKU",
          lapply(ids, function(id)
            linha(id, fmt_unit(valores_unit[id]), pct(valores_unit[id], ref_unit))))
      )
    )
  })

  output$inicio_leitura <- renderUI({
    ids <- selecionados()
    if (!length(ids)) return(p("Selecione ao menos um cenário."))

    tku <- tryCatch(tku_geral(), error = function(e) data.frame())
    custo <- tryCatch(custos_estado$resultados()$geral, error = function(e) data.frame())

    item <- function(icone, titulo, texto) {
      div(class = "home-insight-item",
        span(class = "home-insight-icon", icon(icone)),
        div(strong(titulo), span(texto))
      )
    }

    itens <- list(
      item("bullseye", "Referência da comparação", nome_cenario(referencia()))
    )

    zt <- tku[tku$cenario_id %in% ids & is.finite(tku$valor), , drop = FALSE]
    if (nrow(zt)) {
      id <- zt$cenario_id[which.max(zt$valor)]
      itens[[length(itens) + 1L]] <- item("chart-line", "Maior trabalho de transporte",
        paste0(nome_cenario(id), " · ", num(max(zt$valor) / 1e12, 3), " tri TKU"))
    }

    if (nrow(custo) && all(c("cenario_id", "custo_por_tku") %in% names(custo))) {
      zc <- custo[custo$cenario_id %in% ids & is.finite(custo$custo_por_tku), , drop = FALSE]
      if (nrow(zc)) {
        id <- zc$cenario_id[which.min(zc$custo_por_tku)]
        itens[[length(itens) + 1L]] <- item("tachometer-alt", "Menor custo unitário",
          paste0(nome_cenario(id), " · R$ ", num(min(zc$custo_por_tku), 4), "/TKU"))
      }
    }

    div(class = "home-insight-grid", itens)
  })

  tku_modal <- reactive({
    d <- tku_resultados()$dados
    d <- d[d$nivel == "modo", , drop = FALSE]
    comparar(somar_categorias(d, "modo", "tku"))
  })
  tku_carga <- reactive({
    req(input$tku_visao)
    d <- tku_resultados()$dados
    d <- d[d$nivel == input$tku_visao, , drop = FALSE]
    if (input$tku_visao == "modo_grupo") d <- filtrar_igual(d, "modo", input$tku_modo)
    d <- filtrar_igual(d, "grupo_carga", input$tku_grupo)
    d$categoria <- switch(input$tku_visao, grupo = texto(d$nome_grupo, "Não informado"),
      produto = d$produto, modo_grupo = paste(d$nome_grupo, d$modo, sep = " · "))
    comparar(somar_categorias(d, "categoria", "tku"))
  })
  output$tku_metricas <- renderUI({
    d <- tku_geral()
    div(class = "metric-grid", lapply(selecionados(), function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      valor <- if (nrow(z) && is.finite(z$valor[1])) paste(num(z$valor[1] / 1e9, 2), "bi TKU") else "Sem dados"
      sub <- if (id == referencia()) "Referência selecionada" else if (nrow(z) && is.finite(z$variacao_pct[1]))
        paste0(if (z$variacao_pct[1] > 0) "+" else "", num(z$variacao_pct[1]), "% em relação à referência") else "Sem variação percentual comparável"
      div(class = paste("metric", if (id == "base_13a") "blue" else "primary"),
        div(class = "label-text", nome_cenario(id)), div(class = "value", valor), div(class = "detail", sub))
    }))
  })
  output$modos_plot <- renderPlot(grafico_comparativo(tku_modal(), cadastro(), selecionados()))
  output$participacao_plot <- renderPlot(grafico_participacao(tku_modal(), cadastro(), selecionados()))
  output$tku_plot <- renderPlot(grafico_comparativo(tku_carga(), cadastro(), selecionados(), maximo = numero_categorias_grafico))
  output$tku_tabela <- DT::renderDT(dt_pnl(tabela_comparativa(tku_carga(), 1e9, "bi TKU", 3)))

  # Versões do modelo = TODOS os portos disponíveis no modelo, por Porto Município.
  # A associação a complexo é usada apenas onde ela é necessária (mapa/ANTAQ).
  porto_recorte <- reactive({
    d <- portos_associados()
    d <- d[toupper(d$perfil) != "TOTAL", , drop = FALSE]
    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("porto_nome", "porto_complexo")))
      d <- filtrar_igual(d, par[1], input[[par[2]]])
    d <- filtrar_porto_multi(d, "perfil", input$porto_perfil)
    d
  })
  porto_filtrado <- reactive(porto_recorte())
  output$complexos_cobertura <- renderUI({
    if (!length(selecionados())) return(NULL)
    d <- porto_recorte()
    linhas <- lapply(selecionados(), function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      if (!nrow(z)) return(p(paste(nome_cenario(id), "· sem registros neste recorte.")))
      total <- sum(z$tu)
      pendente <- sum(z$tu[!nzchar(z$complexo_id)])
      p(strong(nome_cenario(id)), paste0(" · ", if (total > 0) paste0(num(100 * (total - pendente) / total, 1), "% do volume associado; ") else "",
        num(pendente / 1e6, 2), " mi t aguardando associação a complexo."))
    })
    div(class = "insight", lapply(associacao_complexos()$problemas, p), linhas,
      "Os gráficos por complexo usam os pontos associados. O detalhamento mantém todos os pontos do recorte e identifica as pendências.")
  })
  ferro_filtrado <- reactive({
    d <- ferro_resultados()$dados
    for (par in list(c("uf", "ferro_uf"), c("ferrovia", "ferro_grupo"), c("sentido", "ferro_sentido"),
                    c("perfil", "ferro_perfil"), c("estacao", "ferro_nome"))) d <- filtrar_igual(d, par[1], input[[par[2]]])
    d
  })
  porto_comparacao <- reactive(comparar(somar_categorias(porto_filtrado(), "porto_nome", "tu")))

  # O cadastro de coordenadas atual é por complexo. Por isso, somente os mapas
  # continuam agregando os portos que possuem associação a complexo.
  porto_mapa_comparacao <- reactive({
    d <- porto_filtrado()
    d <- d[nzchar(d$complexo_id), , drop = FALSE]
    comparar(somar_categorias(d, "complexo_nome", "tu"))
  })
  antaq_recorte <- reactive({
    d <- if (produto_selecionado()) filtrar_porto_multi(antaq_produtos_resultados()$dados, "produto_id", input$porto_produto) else antaq_resultados()$dados
    for (par in list(c("uf", "porto_uf"), c("sentido", "porto_sentido"), c("complexo_nome", "porto_complexo")))
      d <- filtrar_igual(d, par[1], input[[par[2]]])
    d <- filtrar_porto_multi(d, "perfil", input$porto_perfil)
    d
  })
  antaq_comparacao <- reactive({
    a <- antaq_resultados()
    comparar_portos_antaq(antaq_recorte(), a$pontos, portos_associados(), selecionados(), cadastro())
  })
  antaq_resumo <- reactive(resumir_portos_antaq(antaq_comparacao(), selecionados(), cadastro()))
  antaq_exibicao <- reactive({
    r <- antaq_resumo()
    r$sem_comparacao <- !r$n_comuns && length(selecionados()) > 0 && nrow(antaq_recorte()) > 0
    if (r$sem_comparacao) {
      observado <- antaq_recorte()
      observado$cenario_id <- rep("antaq_observado", nrow(observado))
      r$grafico <- comparar_resultados(somar_categorias(observado, "complexo_nome", "tu"),
        c("antaq_observado", selecionados()), "antaq_observado", r$cadastro)
    }
    r
  })
  ranking_complexos_portos <- reactive({
    base <- input$porto_ranking_base
    if (is.null(base) || !nzchar(base)) base <- "antaq_observado"

    # ANTAQ usa o observado agregado por complexo.
    if (identical(base, "antaq_observado")) {
      d <- antaq_exibicao()$grafico
      d <- d[d$cenario_id == "antaq_observado", c("categoria", "valor"), drop = FALSE]
      criterio <- "valor"
    } else {
      # Cenários e diferenças usam a comparação entre as versões do modelo.
      d <- porto_comparacao()

      if (identical(base, "diferenca_referencia")) {
        if (identical(input$porto_analise, "antaq")) {
          a <- antaq_exibicao()$grafico
          a <- a[a$cenario_id != "antaq_observado",
                 c("categoria", "diferenca"), drop = FALSE]

          if (nrow(a)) {
            a$valor <- abs(a$diferenca)
            d <- aggregate(valor ~ categoria, a, function(x) {
              x <- x[is.finite(x)]
              if (length(x)) max(x) else NA_real_
            })
          } else {
            d <- data.frame(categoria = character(), valor = numeric())
          }
        } else {
          d <- d[d$cenario_id != referencia(),
                 c("categoria", "diferenca"), drop = FALSE]
          if (!nrow(d)) {
            d <- porto_comparacao()[, c("categoria", "diferenca"), drop = FALSE]
          }

          if (nrow(d)) {
            d$valor <- abs(d$diferenca)
            d <- aggregate(valor ~ categoria, d, function(x) {
              x <- x[is.finite(x)]
              if (length(x)) max(x) else NA_real_
            })
          } else {
            d <- data.frame(categoria = character(), valor = numeric())
          }
        }

        criterio <- "valor"
      } else {
        d <- d[d$cenario_id == base, c("categoria", "valor"), drop = FALSE]
        criterio <- "valor"
      }
    }

    if (!nrow(d)) return(character())

    categorias_todas <- unique(as.character(d$categoria))
    valores <- tapply(d[[criterio]], as.character(d$categoria), function(x) {
      x <- x[is.finite(x)]
      if (length(x)) max(x) else -Inf
    })

    ordem <- names(sort(valores, decreasing = TRUE))
    ordem <- c(ordem, setdiff(categorias_todas, ordem))
    ordem <- unique(ordem)

    limite <- porto_ranking_limite()
    if (is.finite(limite)) ordem <- head(ordem, limite)
    ordem
  })

  porto_ranking_texto <- reactive({
    n <- input$porto_ranking_n
    qtd <- if (is.null(n) || identical(n, "Todos")) {
      if (identical(input$porto_analise, "antaq")) "Todos os complexos" else "Todos os portos"
    } else {
      paste0("Top ", n, if (identical(input$porto_analise, "antaq")) " complexos" else " portos")
    }
    paste0(qtd, " por ", porto_ranking_nome_base(), ".")
  })

  output$portos_ranking_leitura <- renderUI({
    div(class = "insight",
      strong("Leitura do ranking: "),
      porto_ranking_texto(),
      " Os volumes exibidos continuam sendo os valores de cada versão selecionada.")
  })

  output$antaq_ranking_leitura <- renderUI({
    complemento <- if (identical(input$porto_ranking_base, "diferenca_referencia")) {
      " Os complexos são selecionados pela maior diferença absoluta entre os cenários escolhidos e a ANTAQ 2023. As barras continuam mostrando os volumes de cada versão."
    } else {
      " ANTAQ 2023 e os cenários do modelo são comparados nos mesmos complexos."
    }

    div(class = "insight",
      strong("Leitura do ranking: "),
      porto_ranking_texto(),
      complemento)
  })

  altura_ranking_portos <- reactive({
    n <- length(ranking_complexos_portos())
    max(560L, min(1600L, 150L + 34L * max(1L, n)))
  })

  output$portos_plot_container <- renderUI(
    saida_grafico_portos("portos_plot", height = paste0(altura_ranking_portos(), "px"))
  )
  output$antaq_plot_container <- renderUI(
    saida_grafico_portos("antaq_plot", height = paste0(max(620L, altura_ranking_portos()), "px"))
  )
  output$antaq_diferenca_plot_container <- renderUI(
    saida_grafico_portos("antaq_diferenca_plot", height = paste0(max(620L, altura_ranking_portos()), "px"))
  )

  grafico_portos_ranking <- function(d, cadastro_grafico, ids, altura, interativo = TRUE) {
    categorias <- ranking_complexos_portos()

    shiny::validate(
      shiny::need(length(categorias) > 0, "Nenhum complexo disponível para este ranking."),
      shiny::need(any(is.finite(d$valor)), "Nenhum dado disponível neste recorte.")
    )

    d <- d[d$categoria %in% categorias & is.finite(d$valor), , drop = FALSE]
    categorias <- categorias[categorias %in% as.character(d$categoria)]

    shiny::validate(
      shiny::need(length(categorias) > 0 && nrow(d) > 0,
                  "Os complexos do ranking não têm dados disponíveis neste recorte.")
    )

    d$categoria <- factor(as.character(d$categoria), levels = rev(categorias))
    d$cenario_id <- factor(as.character(d$cenario_id), levels = rev(ids))

    paleta <- setNames(cadastro_grafico$cor, cadastro_grafico$cenario_id)
    rotulos <- setNames(cadastro_grafico$nome, cadastro_grafico$cenario_id)

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = categoria,
        y = valor / 1e6,
        fill = cenario_id,
        text = tooltip
      )
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        width = .65
      ) +
      ggplot2::scale_fill_manual(
        values = paleta,
        breaks = ids,
        labels = rotulos[ids]
      ) +
      ggplot2::coord_flip() +
      ggplot2::scale_x_discrete(labels = function(x)
        vapply(x, function(y) paste(strwrap(y, 34), collapse = "\n"), character(1))) +
      ggplot2::labs(x = NULL, y = "Milhões de toneladas") +
      tema_pnl()

    if (!interativo) return(p)

    w <- plotly::ggplotly(p, tooltip = "text", height = altura)

    for (i in seq_along(w$x$data)) {
      nome <- w$x$data[[i]]$name
      if (!is.null(nome) && nome %in% names(rotulos)) {
        w$x$data[[i]]$name <- unname(rotulos[nome])
      }
    }

    w <- plotly::layout(
      w,
      hoverlabel = list(
        bgcolor = "#ffffff",
        font = list(color = "#252c49", size = 12)
      ),
      legend = list(
        orientation = "h",
        x = 0,
        y = -.12,
        traceorder = "reversed"
      )
    )

    plotly::config(
      w,
      displaylogo = FALSE,
      modeBarButtonsToRemove = c(
        "select2d", "lasso2d", "zoomIn2d",
        "zoomOut2d", "autoScale2d"
      ),
      toImageButtonOptions = list(
        format = "png",
        filename = "ranking_complexos_portuarios"
      )
    )
  }

  # Mapa: usa os complexos associados, pois são eles que possuem coordenadas cadastradas.
  porto_visual <- reactive(preparar_portos_visuais(porto_mapa_comparacao(), localizacao_complexos()$dados,
    cadastro(), referencia(), porto_contexto(), "Portos associados exibidos no ponto de referência do complexo"))

  # Gráfico: todos os portos do modelo, por Porto Município.
  porto_grafico_visual <- reactive({
    d <- porto_comparacao()
    esc <- function(z) as.character(htmltools::htmlEscape(as.character(z)))
    d$tooltip <- vapply(seq_len(nrow(d)), function(i) {
      valor <- if (is.finite(d$valor[i])) paste0(num(d$valor[i], 2), " t · ", num(d$valor[i] / 1e6, 2), " mi t") else "Sem dado"
      paste0("<b>", esc(d$categoria[i]), "</b><br>", esc(d$cenario[i]), "<br><b>Volume: ", valor, "</b>")
    }, character(1))
    d
  })
  antaq_visual <- reactive({
    r <- antaq_exibicao()
    escopo <- if (r$sem_comparacao) "Total observado filtrado · comparação com o modelo indisponível" else "Movimentação na cobertura comum das versões selecionadas"
    preparar_portos_visuais(r$grafico, localizacao_complexos()$dados, r$cadastro,
      "antaq_observado", porto_contexto(), escopo, if (r$sem_comparacao) NULL else r$tabela)
  })
  output$porto_localizacao_status <- renderUI({
    problemas <- c(localizacao_complexos()$problemas, fundo_mapa_resultado()$problemas)
    nomes <- unique(c(porto_filtrado()$complexo_nome, antaq_recorte()$complexo_nome))
    faltam <- setdiff(nomes, localizacao_complexos()$dados$complexo_nome)
    if (!length(problemas) && !length(faltam)) return(NULL)
    div(class = "insight", lapply(problemas, p), if (length(faltam)) paste("Complexos sem localização no mapa:", paste(faltam, collapse = ", "), ". Os volumes continuam nas tabelas."))
  })
  titulo_mapa <- function(id) {
    if (!nzchar(id)) return(div(class = "map-title", "Selecione outra versão no início"))
    nome <- if (id == "antaq_observado") "ANTAQ 2023" else nome_cenario(id)
    cor <- if (id == "antaq_observado") "#475569" else cadastro()$cor[match(id, cadastro()$cenario_id)]
    div(class = "map-title", span(class = "chip-dot", style = paste0("background:", cor)), strong(nome))
  }
  output$porto_titulo_1 <- renderUI(titulo_mapa(par_mapas()[1]))
  output$porto_titulo_2 <- renderUI(titulo_mapa(par_mapas()[2]))
  output$antaq_titulo_1 <- renderUI(titulo_mapa("antaq_observado"))
  output$antaq_titulo_2 <- renderUI(titulo_mapa(par_mapas()[1]))
  output$antaq_titulo_3 <- renderUI(titulo_mapa(par_mapas()[2]))
  output$porto_mapa_legenda <- renderUI(legenda_bolinhas(maximo_mapa_portos(porto_visual(), par_mapas())))
  output$antaq_mapa_legenda <- renderUI(legenda_bolinhas(maximo_mapa_portos(antaq_visual(), c("antaq_observado", par_mapas()))))
  desenhar_mapa <- function(antaq, posicao) {
    estado <- fundo_mapa_resultado()
    validate(need(!length(estado$problemas), paste(estado$problemas, collapse = " · ")))
    ids <- if (antaq) c("antaq_observado", par_mapas()) else par_mapas()
    id <- ids[posicao]
    if (!length(selecionados())) return(mapa_portuario(data.frame(cenario_id=character(),latitude=numeric(),longitude=numeric()), "", "#929BD3", 0, fundo_mapa(), if (antaq) "antaq" else "modelo", "Selecione cenários na página inicial"))
    d <- if (antaq) antaq_visual() else porto_visual()
    mensagem <- if (!nzchar(id)) "Selecione outra versão na página inicial" else NULL
    if (nzchar(id) && id != "antaq_observado" && !any(is.finite(d$valor[d$cenario_id == id])))
      mensagem <- if (produto_selecionado() && id %in% names(portos_produtos_resultados()$problemas)) "Sem volume por produto nesta versão" else "Sem volume disponível neste recorte"
    cor <- if (id == "antaq_observado") "#475569" else texto(cadastro()$cor[match(id, cadastro()$cenario_id)], "#929BD3")
    mapa_portuario(d, id, cor, maximo_mapa_portos(d, ids), fundo_mapa(), if (antaq) "antaq" else "modelo", mensagem)
  }
  if (plotly_disponivel) {
    output$porto_mapa_1 <- plotly::renderPlotly(desenhar_mapa(FALSE, 1))
    output$porto_mapa_2 <- plotly::renderPlotly(desenhar_mapa(FALSE, 2))
    output$antaq_mapa_1 <- plotly::renderPlotly(desenhar_mapa(TRUE, 1))
    output$antaq_mapa_2 <- plotly::renderPlotly(desenhar_mapa(TRUE, 2))
    output$antaq_mapa_3 <- plotly::renderPlotly(desenhar_mapa(TRUE, 3))
  }
  output$antaq_disponibilidade <- renderUI({
    p <- antaq_resultados()$problemas
    if (length(p)) div(class = "insight", paste(p, collapse = " · ")) else NULL
  })
  output$antaq_cobertura <- renderUI({
    ids <- selecionados()
    if (!length(ids)) return(div(class = "insight", "Selecione ao menos um cenário no início."))
    r <- antaq_exibicao()
    anos <- texto(cadastro()$ano_matriz[match(ids, cadastro()$cenario_id)], "Não informado")
    periodo <- if (any(anos == "Não informado"))
      "Informe o ano da matriz no cadastro dos cenários para interpretar a comparação temporal." else
      paste("Anos das matrizes:", paste(paste(nome_cenario(ids), anos, sep = " · "), collapse = "; "))
    div(class = "insight",
      strong(paste0(r$n_comuns, " de ", r$n_total, " combinações de origem, perfil e sentido presentes em todas as versões selecionadas. ")),
      if (r$sem_comparacao) "Mapa e gráfico mostram somente o total observado filtrado da ANTAQ. Os volumes e as diferenças do modelo ficam indisponíveis. " else "Mapas, gráfico e cartões somam essas combinações por complexo. A tabela mostra também o total observado e a cobertura comparável de cada complexo. ",
      periodo, " A referência observada é ANTAQ 2023.")
  })
  output$antaq_metricas <- renderUI({
    if (!length(selecionados())) return(NULL)
    r <- antaq_exibicao()
    ids <- c("antaq_observado", selecionados())
    volume_observado <- if (r$sem_comparacao) sum(antaq_recorte()$tu) else sum(r$observado$observado)
    div(class = "metric-grid", lapply(ids, function(id) {
      volume <- if (id == "antaq_observado") volume_observado else sum(r$comum$simulado[r$comum$cenario_id == id])
      div(class = paste("metric", if (id == "base_13a") "blue" else if (id == "antaq_observado") "observado" else "primary"),
        div(class = "label-text", if (id == "antaq_observado") "ANTAQ 2023" else nome_cenario(id)),
        div(class = "value", if (r$n_comuns || (r$sem_comparacao && id == "antaq_observado")) paste(num(volume / 1e6, 2), "mi t") else "Sem pares comparáveis"),
        div(class = "detail", if (r$sem_comparacao) "Total observado · modelo indisponível" else "Soma dos complexos na cobertura comum"))
    }))
  })
  desenhar_antaq_grafico <- function(interativo) {
    r <- antaq_exibicao()
    validate(need(r$n_comuns > 0 || r$sem_comparacao, "Não há pares presentes em todas as versões neste recorte. Confira a tabela de correspondências."))
    grafico_portos_ranking(
      antaq_visual(),
      r$cadastro,
      c("antaq_observado", selecionados()),
      max(620L, altura_ranking_portos()),
      interativo = interativo
    )
  }
  output$antaq_plot <- if (plotly_disponivel) plotly::renderPlotly(desenhar_antaq_grafico(TRUE)) else renderPlot(desenhar_antaq_grafico(FALSE))

  # ---------------------------------------------------------------------------
  # Diferença percentual dos cenários em relação à ANTAQ 2023
  # Mantém exatamente os mesmos complexos e a mesma ordem do ranking acima.
  # ---------------------------------------------------------------------------
  antaq_diferencas_visual <- reactive({
    r <- antaq_exibicao()

    validate(
      need(!isTRUE(r$sem_comparacao),
        "A diferença percentual exige pares comparáveis entre a ANTAQ 2023 e os cenários selecionados.")
    )

    categorias <- ranking_complexos_portos()
    ids <- selecionados()
    d <- r$grafico

    validate(
      need(length(ids) > 0, "Selecione ao menos um cenário no início."),
      need("variacao_pct" %in% names(d), "A variação percentual não está disponível para este recorte.")
    )

    d <- d[
      as.character(d$cenario_id) %in% ids &
        as.character(d$categoria) %in% categorias &
        is.finite(d$variacao_pct),
      , drop = FALSE
    ]

    validate(
      need(nrow(d) > 0, "Não há diferenças percentuais calculáveis neste recorte.")
    )

    categorias <- categorias[categorias %in% as.character(d$categoria)]
    d$categoria <- factor(as.character(d$categoria), levels = rev(categorias))
    d$cenario_id <- factor(as.character(d$cenario_id), levels = rev(ids))

    nomes_ids <- nome_cenario(ids)
    nomes_cenarios <- setNames(nomes_ids, ids)
    d$cenario_rotulo <- unname(nomes_cenarios[as.character(d$cenario_id)])
    d$cenario_rotulo[is.na(d$cenario_rotulo) | !nzchar(d$cenario_rotulo)] <- as.character(d$cenario_id)[is.na(d$cenario_rotulo) | !nzchar(d$cenario_rotulo)]

    d$rotulo_pct <- paste0(
      ifelse(d$variacao_pct > 0, "+", ""),
      format(round(d$variacao_pct, 1), decimal.mark = ",", trim = TRUE, nsmall = 1),
      "%"
    )

    sinal_mt <- ifelse(d$diferenca > 0, "+", "")
    d$tooltip_diferenca <- paste0(
      "<b>", as.character(d$categoria), "</b>",
      "<br>Cenário: ", d$cenario_rotulo,
      "<br>ANTAQ 2023: ", num(d$valor_referencia / 1e6, 2), " mi t",
      "<br>Modelo: ", num(d$valor / 1e6, 2), " mi t",
      "<br>Diferença: ", sinal_mt, num(d$diferenca / 1e6, 2), " mi t",
      "<br>Diferença relativa: ", d$rotulo_pct
    )

    d
  })

  grafico_antaq_diferencas <- function(interativo = TRUE) {
    d <- antaq_diferencas_visual()
    ids <- selecionados()
    cad <- cadastro()

    paleta <- setNames(cad$cor, cad$cenario_id)
    rotulos <- setNames(cad$nome, cad$cenario_id)

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = categoria,
        y = variacao_pct,
        fill = cenario_id,
        text = tooltip_diferenca
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = .55,
        colour = "#64748B"
      ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        width = .65
      ) +
      ggplot2::geom_text(
        ggplot2::aes(
          label = rotulo_pct,
          hjust = ifelse(variacao_pct >= 0, -0.12, 1.12)
        ),
        position = ggplot2::position_dodge(width = .78, preserve = "single"),
        size = 3.2,
        show.legend = FALSE
      ) +
      ggplot2::scale_fill_manual(
        values = paleta,
        breaks = ids,
        labels = rotulos[ids]
      ) +
      ggplot2::scale_y_continuous(
        labels = function(x) paste0(format(x, decimal.mark = ",", trim = TRUE), "%"),
        expand = ggplot2::expansion(mult = c(.18, .18))
      ) +
      ggplot2::coord_flip(clip = "off") +
      ggplot2::scale_x_discrete(labels = function(x)
        vapply(x, function(y) paste(strwrap(y, 34), collapse = "\n"), character(1))) +
      ggplot2::labs(x = NULL, y = "Diferença em relação à ANTAQ 2023 (%)") +
      tema_pnl() +
      ggplot2::theme(plot.margin = ggplot2::margin(8, 38, 8, 38))

    if (!interativo) return(p)

    w <- plotly::ggplotly(
      p,
      tooltip = "text",
      height = max(620L, altura_ranking_portos())
    )

    for (i in seq_along(w$x$data)) {
      nome <- w$x$data[[i]]$name
      if (!is.null(nome) && nome %in% names(rotulos)) {
        w$x$data[[i]]$name <- unname(rotulos[nome])
      }
    }

    w <- plotly::layout(
      w,
      hoverlabel = list(
        bgcolor = "#ffffff",
        font = list(color = "#252c49", size = 12)
      ),
      legend = list(
        orientation = "h",
        x = 0,
        y = -.12,
        traceorder = "reversed"
      )
    )

    plotly::config(
      w,
      displaylogo = FALSE,
      modeBarButtonsToRemove = c(
        "select2d", "lasso2d", "zoomIn2d",
        "zoomOut2d", "autoScale2d"
      ),
      toImageButtonOptions = list(
        format = "png",
        filename = "diferenca_percentual_antaq"
      )
    )
  }

  output$antaq_diferenca_plot <- if (plotly_disponivel) {
    plotly::renderPlotly(grafico_antaq_diferencas(TRUE))
  } else {
    renderPlot(grafico_antaq_diferencas(FALSE))
  }

  output$antaq_tabela <- DT::renderDT(dt_pnl(antaq_resumo()$tabela))
  output$antaq_pontos_tabela <- DT::renderDT(dt_pnl(tabela_portos_antaq(antaq_comparacao())))
  output$antaq_auditoria <- DT::renderDT({
    d <- antaq_resultados()$auditoria
    dt_pnl(data.frame(Cobertura = d$motivo, `Registros de origem` = d$linhas,
      `Volume (t)` = round(as.numeric(d$tu), 2), check.names = FALSE))
  })
  ferro_comparacao <- reactive({
    req(input$ferro_visao)
    comparar(somar_categorias(ferro_filtrado(), input$ferro_visao, "tu"))
  })
  metricas_pontos <- function(d, campo, rotulo = "pontos") {
    ids <- selecionados()
    if (!length(ids)) return(NULL)
    div(class = "metric-grid", lapply(ids, function(id) {
      z <- d[d$cenario_id == id, , drop = FALSE]
      div(class = paste("metric", if (id == "base_13a") "blue" else "primary"),
        div(class = "label-text", nome_cenario(id)),
        div(class = "value", if (nrow(z)) paste(num(sum(z$tu) / 1e6, 2), "mi t") else "Sem registros"),
        div(class = "detail", if (nrow(z)) paste(length(unique(z[[campo]][z$tu > 0])), rotulo, "com fluxo no recorte") else "Neste recorte"))
    }))
  }
  output$porto_metricas <- renderUI(metricas_pontos(porto_filtrado(), "porto_nome", "portos"))
  output$ferro_metricas <- renderUI(metricas_pontos(ferro_filtrado(), "estacao"))
  desenhar_portos_grafico <- function(interativo) {
    validate(need(nrow(porto_filtrado()) > 0, if (produto_selecionado()) "As versões selecionadas ainda não têm volume portuário por este produto." else "Nenhum dado disponível neste recorte."))
    grafico_portos_ranking(
      porto_grafico_visual(),
      cadastro(),
      selecionados(),
      altura_ranking_portos(),
      interativo = interativo
    )
  }
  output$portos_plot <- if (plotly_disponivel) plotly::renderPlotly(desenhar_portos_grafico(TRUE)) else renderPlot(desenhar_portos_grafico(FALSE))
  output$ferro_plot <- renderPlot(grafico_comparativo(ferro_comparacao(), cadastro(), selecionados(), 1e6, "Milhões de toneladas", numero_categorias_grafico, estilo = "pontos"))
  output$portos_comparacao <- DT::renderDT({
    d <- tabela_comparativa(porto_comparacao())
    names(d)[1] <- "Porto município"
    dt_pnl(d)
  })
  output$ferro_comparacao <- DT::renderDT(dt_pnl(tabela_comparativa(ferro_comparacao())))
  detalhes_pontos <- function(d, tipo) {
    d$cenario <- nome_cenario(d$cenario_id)
    ordem <- order(match(d$cenario_id, selecionados()), -d$tu)
    d <- d[ordem, , drop = FALSE]
    if (tipo == "porto") data.frame(Cenário = d$cenario, Complexo = d$complexo_nome, `Porto no modelo` = d$porto_nome, UF = d$uf,
      `UF na prévia` = d$uf_original, `Município na origem` = d$municipio_modelo, Perfil = d$perfil, Sentido = d$sentido,
      Produto = if ("produto" %in% names(d)) d$produto else rep("Todos (total por grupo)", nrow(d)),
      `Volume (t)` = round(as.numeric(d$tu), 2), Associação = d$status_associacao, Fonte = d$fonte_associacao,
      NO = d$no, FROMNODENO = d$fromno, TONODENO = d$tono, check.names = FALSE)
    else data.frame(Cenário = d$cenario, Estação = d$estacao, UF = d$uf, Ferrovia = d$ferrovia,
      `Descrição na origem` = d$descricao_ferrovia, Perfil = d$perfil, Sentido = d$sentido,
      `Volume (t)` = round(d$tu, 2), `Origem UF` = d$origem_uf, `Apoio SAFF` = d$apoio_saff,
      NO = d$no, FROMNODENO = d$fromno, TONODENO = d$tono, check.names = FALSE)
  }
  output$portos_tabela <- DT::renderDT(dt_pnl(detalhes_pontos(porto_recorte(), "porto")))
  output$ferro_tabela <- DT::renderDT(dt_pnl(detalhes_pontos(ferro_filtrado(), "ferro")))
  output$auditoria_tabela <- DT::renderDT({
    d <- auditoria_resultados()$dados
    d <- d[order(match(d$cenario_id, selecionados())), , drop = FALSE]
    r <- data.frame(Cenário = nome_cenario(d$cenario_id), `Links no arquivo` = d$n_links_arquivo,
      `Links considerados` = d$n_links_considerados, `Links descartados` = d$n_links_descartados,
      `TKU total` = d$tku_total, `Soma por produto` = d$soma_tku_produtos, `Soma por grupo` = d$soma_tku_grupos, check.names = FALSE)
    dt_pnl(r)
  })
  output$pendencias_tabela <- DT::renderDT({
    res <- pendencias_resultados()
    d <- res$dados
    ids <- selecionados()
    r <- data.frame(Cenário = nome_cenario(ids),
      `Registros com fluxo` = vapply(ids, function(id) {
        if (id %in% names(res$problemas)) return(NA_integer_)
        sum(d$cenario_id == id & d$tu > 0)
      }, integer(1)), check.names = FALSE)
    dt_pnl(r)
  })
}

shinyApp(ui, server)

# PNL 2050 | múltiplas rodadas | etapa 1
# Abrir: shiny::runApp("D:/11a_painel_PNL2050")
pacotes <- c("shiny", "ggplot2", "DT")
# Verifica instalação sem carregar ggplot2/DT antes da tela de login.
faltam <- pacotes[!vapply(pacotes, function(p) nzchar(system.file(package = p)), logical(1))]
if (length(faltam)) {
  stop(
    "Instale os pacotes: ", paste(faltam, collapse = ", "),
    ". Execute scripts/03_instalar_pacotes.R uma vez.",
    call. = FALSE
  )
}
library(shiny)
plotly_disponivel <- nzchar(system.file(package = "plotly"))

# Localiza a pasta real do aplicativo sem depender do diretório de trabalho do RStudio.
localizar_app_dir <- function() {
  env_dir <- Sys.getenv("PNL2050_APP_DIR", unset = "")
  candidatos <- unique(c(
    if (nzchar(env_dir)) env_dir else character(),
    getwd(),
    "S:/CGIP/Atividades_modelo/11A_painel_PNL2050_publicacao"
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

modulos_r <- c(
  "dados.R", "filtros_helpers.R", "antaq.R", "complexos.R", "produtos_portos.R",
  "graficos.R", "mapas_portos.R",
  "ferrovias_rede.R", "ferrovias_saff.R", "mapas_ferrovias.R", "ferrovias_ui.R", "ferrovias_server.R",
  "matrizes_dados.R", "matrizes_regioes.R", "matrizes_ui.R", "matrizes_server.R",
  "carregamentos_dados.R", "carregamentos_mapas.R", "carregamentos_arquivos.R", "carregamentos_ui.R", "carregamentos_server.R",
  "emissoes_dados.R", "emissoes_graficos.R", "emissoes_ui.R", "emissoes_server.R",
  "distancia_dados.R", "distancia_graficos.R", "distancia_ui.R", "distancia_server.R",
  "custos_dados.R", "custos_graficos.R", "custos_ui.R", "custos_server.R",
  "empreendimentos_dados.R", "empreendimentos_ui.R", "empreendimentos_server.R",
  "cobertura_cenarios.R",
  "inicio_ui.R", "inicio_server.R",
  "tku_ui.R", "tku_server.R",
  "portos_ui.R", "portos_server.R",
  "metodo_ui.R", "metodo_server.R",
  "ui.R"
)
for (arq in modulos_r) {
  source(file.path(APP_DIR, "R", arq), local = TRUE, encoding = "UTF-8")
}

cadastro_inicial <- ler_cenarios(arquivo_cenarios)

# ------------------------------------------------------------------------------
# ACESSO AO PAINEL
# ------------------------------------------------------------------------------
# Em produção (PNL2050_ENV=producao), exige PNL2050_PASSWORD definida no ambiente.
# Em execução local, mantém fallback "PNL2050" quando PNL2050_PASSWORD não existir.
obter_senha_painel <- function() {
  senha_env <- Sys.getenv("PNL2050_PASSWORD", unset = "")
  if (nzchar(senha_env)) return(senha_env)
  if (identical(tolower(Sys.getenv("PNL2050_ENV", unset = "local")), "producao")) {
    stop("Defina a variável de ambiente PNL2050_PASSWORD para executar em produção.", call. = FALSE)
  }
  "PNL2050"
}
senha_painel <- obter_senha_painel()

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
  cadastro <- reactiveVal(cadastro_inicial)
  revisao <- reactiveVal(0L)

  output$pagina_aplicacao <- renderUI({
    if (!isTRUE(autenticado())) return(ui_login)
    # Lê o cadastro vigente no disco ao abrir o painel na sessão (sem cache obsoleto global).
    cad_atual <- tryCatch(ler_cenarios(arquivo_cenarios), error = function(e) isolate(cadastro()))
    cadastro(cad_atual)
    sel_atual <- cad_atual$cenario_id[cad_atual$cenario_id %in% cenarios_iniciais]
    if (!length(sel_atual)) sel_atual <- head(cad_atual$cenario_id, 2)
    construir_ui(cad_atual, sel_atual)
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

  selecionados <- reactive({
    req(isTRUE(autenticado()))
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
    tagList(
      span(class = "global-label", "CENÁRIOS EM ANÁLISE"),
      lapply(ids, function(id) {
        span(class = "cenario-chip",
          span(class = "chip-dot", style = paste0("background:", cadastro()$cor[match(id, cadastro()$cenario_id)])),
          nome_cenario(id))
      }),
      span(class = "reference-label", paste("Referência:", nome_cenario(referencia())))
    )
  })

  aviso_dados <- function(resultado) {
    if (!length(selecionados())) return(div(class = "insight", "Escolha ao menos um cenário no início."))
    p <- resultado$problemas
    if (!length(p)) return(NULL)
    div(class = "insight", strong("Disponibilidade neste recorte  "),
      paste(paste(nome_cenario(names(p)), p, sep = ": "), collapse = " · "))
  }

  comparar <- function(d) {
    req(length(selecionados()))
    comparar_resultados(d, selecionados(), referencia(), cadastro())
  }

  fundo_mapa_resultado <- reactive({
    req(isTRUE(autenticado()))
    revisao()
    carregar_fundo_mapa(arquivo_fundo_mapa)
  })
  fundo_mapa <- reactive(fundo_mapa_resultado()$dados)

  tku_estado <- registrar_tku(
    input, output, session,
    autenticado = autenticado,
    selecionados = selecionados,
    referencia = referencia,
    cadastro = cadastro,
    revisao = revisao,
    nome_cenario = nome_cenario,
    aviso_dados = aviso_dados,
    comparar = comparar,
    pasta_cenarios = pasta_cenarios
  )

  custos_estado <- registrar_custos(
    input, output, session,
    selecionados = selecionados,
    referencia = referencia,
    cadastro = cadastro,
    revisao = revisao,
    pasta = APP_DIR
  )

  registrar_inicio(
    input, output, session,
    autenticado = autenticado,
    selecionados = selecionados,
    referencia = referencia,
    cadastro = cadastro,
    revisao = revisao,
    tku_geral = tku_estado$tku_geral,
    custos_estado = custos_estado,
    nome_cenario = nome_cenario,
    pasta = APP_DIR,
    pasta_cenarios = pasta_cenarios
  )

  registrar_portos(
    input, output, session,
    autenticado = autenticado,
    selecionados = selecionados,
    referencia = referencia,
    cadastro = cadastro,
    revisao = revisao,
    fundo_mapa_resultado = fundo_mapa_resultado,
    fundo_mapa = fundo_mapa,
    nome_cenario = nome_cenario,
    aviso_dados = aviso_dados,
    comparar = comparar,
    pasta_cenarios = pasta_cenarios
  )

  registrar_metodo(
    input, output, session,
    autenticado = autenticado,
    selecionados = selecionados,
    revisao = revisao,
    nome_cenario = nome_cenario,
    pasta_cenarios = pasta_cenarios
  )

  rede_ferro_estado <- registrar_ferrovias_rede(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  empreendimentos_estado <- registrar_empreendimentos(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  matrizes_estado <- registrar_matrizes(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  carregamentos_estado <- registrar_carregamentos(input, output, session, selecionados, referencia, cadastro, revisao, fundo_mapa, APP_DIR)
  emissoes_estado <- registrar_emissoes(input, output, session, selecionados, referencia, cadastro, revisao, APP_DIR)
  distancia_estado <- registrar_distancia(input, output, session, selecionados, referencia, cadastro, revisao, APP_DIR)
}

shinyApp(ui, server)

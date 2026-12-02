hero <- function(tag, titulo, subtitulo) {
  div(class = "hero", div(class = "eyebrow", tag), h1(titulo), p(subtitulo))
}
panel <- function(titulo, descricao, ...) {
  div(class = "panel-card", h3(titulo), p(class = "sub", descricao), ...)
}
aba_futura <- function(nome, icone, titulo, descricao, itens) {
  tabPanel(nome, icon = icon(icone),
    hero("PRÓXIMAS ETAPAS", titulo, descricao),
    panel("Análise planejada", "Esta aba será desenvolvida em uma próxima etapa.",
      tags$ul(lapply(itens, tags$li))),
    div(class = "insight", "Os cenários escolhidos no início também serão usados nesta análise."))
}

saida_grafico_portos <- function(id, height) {
  if (plotly_disponivel) plotly::plotlyOutput(id, height = height) else plotOutput(id, height = height)
}
saida_mapa_portos <- function(id, height) {
  if (plotly_disponivel) plotly::plotlyOutput(id, height = height) else
    div(class = "insight", "Mapa indisponível. Instale os pacotes da atualização para habilitá-lo.")
}

construir_ui <- function(cadastro, selecionados) {
  escolhas <- setNames(cadastro$cenario_id, cadastro$nome)
  referencia <- cadastro$cenario_id[cadastro$referencia_padrao][1]
  if (is.na(referencia) || !referencia %in% selecionados) referencia <- selecionados[1]
  navbarPage(
    title = tagList(div(class = "brand-symbol", icon("project-diagram")), span("PNL", strong("2050"))),
    id = "pagina",
    header = tagList(tags$head(
      includeCSS(file.path(APP_DIR, "www", "styles.css")),
      tags$script(src = "mapas_portos.js?v=20261001-2"),
      tags$script(src = "mapas_ferrovias.js?v=20261002-1"),
      tags$link(rel = "stylesheet", href = "styles_ferrovias.css?v=20261002-1"),
      tags$style(HTML("
        .inicio-shell { display:flex; flex-direction:column; gap:18px; }
        .inicio-intro {
          display:grid; grid-template-columns:minmax(0,1.6fr) minmax(300px,.8fr);
          gap:18px; align-items:stretch;
        }
        .inicio-intro-main {
          background:linear-gradient(135deg,#ffffff 0%,#f7f7ff 55%,#f0f6ff 100%);
          border:1px solid #e8eaf7; border-radius:20px; padding:24px 26px;
          box-shadow:0 8px 28px rgba(44,52,100,.06);
        }
        .inicio-intro-main .eyebrow-home {
          font-size:11px; font-weight:800; letter-spacing:.18em; color:#8279df;
          margin-bottom:8px; text-transform:uppercase;
        }
        .inicio-intro-main h2 {
          margin:0 0 8px; font-size:28px; font-weight:800; color:#202844;
        }
        .inicio-intro-main p {
          margin:0; color:#76809d; font-size:14px; line-height:1.55;
        }
        .inicio-reference-card {
          background:#ffffff; border:1px solid #e8eaf7; border-radius:20px;
          padding:22px 24px; display:flex; flex-direction:column; justify-content:center;
          box-shadow:0 8px 28px rgba(44,52,100,.05);
        }
        .inicio-reference-card .mini-label {
          font-size:10px; text-transform:uppercase; letter-spacing:.14em; font-weight:800;
          color:#9aa1b8; margin-bottom:8px;
        }
        .inicio-reference-card .ref-value {
          font-size:22px; font-weight:800; color:#5751a8; margin-bottom:4px;
        }
        .inicio-reference-card .ref-detail { color:#8b92aa; font-size:12px; }
        .inicio-controls {
          background:#fff; border:1px solid #e8eaf7; border-radius:18px;
          padding:13px 20px 5px; box-shadow:0 6px 22px rgba(44,52,100,.04);
        }
        .inicio-controls-title {
          display:flex; justify-content:space-between; align-items:flex-start;
          gap:12px; margin-bottom:3px;
        }
        .inicio-controls-title h3 { margin:0; font-size:15px; color:#202844; }
        .inicio-controls-title p { margin:2px 0 0; font-size:11px; color:#9299ad; }
        .inicio-controls .form-group { margin-bottom:8px; }
        .inicio-update-wrap {
          height:100%; min-height:58px; display:flex; align-items:flex-end;
          padding-bottom:8px;
        }
        .inicio-update-wrap .btn {
          min-width:108px; height:35px; border-radius:9px;
        }
        .inicio-kpi-grid {
          display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:14px;
          margin:0;
        }
        .inicio-kpi {
          background:#fff; border:1px solid #e8eaf7; border-radius:16px;
          padding:17px 18px; min-height:112px; position:relative; overflow:hidden;
        }
        .inicio-kpi:before {
          content:''; position:absolute; left:0; top:0; bottom:0; width:4px;
          background:#7a73dc;
        }
        .inicio-kpi.green:before { background:#16b39c; }
        .inicio-kpi.violet:before { background:#a177d3; }
        .inicio-kpi.blue:before { background:#5e8bd8; }
        .inicio-kpi .kpi-label {
          font-size:10px; letter-spacing:.1em; text-transform:uppercase;
          font-weight:800; color:#969db2; margin-bottom:7px;
        }
        .inicio-kpi .kpi-value { font-size:22px; line-height:1.1; font-weight:800; color:#363d66; }
        .inicio-kpi .kpi-detail { font-size:11px; color:#8f96ab; margin-top:7px; line-height:1.35; }
        .inicio-section-title { margin:4px 0 -4px; }
        .inicio-section-title h3 { margin:0; color:#252d4b; font-size:18px; }
        .inicio-section-title p { margin:4px 0 0; color:#9097ab; font-size:12px; }
        .scenario-grid-home {
          display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:16px;
        }
        .scenario-home-card {
          background:#fff; border:1px solid #e7e9f5; border-radius:18px;
          padding:17px 18px 15px; border-top:4px solid #7b75dc;
          box-shadow:0 6px 20px rgba(44,52,100,.04);
        }
        .scenario-home-head {
          display:flex; justify-content:space-between; align-items:flex-start;
          gap:12px; padding-bottom:12px; border-bottom:1px solid #f0f1f7;
        }
        .scenario-home-head h4 { margin:0; font-size:17px; color:#252d4b; }
        .scenario-home-tag {
          font-size:10px; font-weight:700; padding:4px 8px; border-radius:99px;
          background:#f4f2ff; color:#7168d3; white-space:nowrap;
        }
        .scenario-home-desc { color:#737d9b; font-size:12px; line-height:1.45; margin:10px 0 11px; }
        .scenario-home-chips { display:flex; flex-wrap:wrap; gap:7px; }
        .scenario-home-chip {
          background:#f7f8fc; color:#5d6684; border:1px solid #eceef6;
          border-radius:99px; padding:5px 9px; font-size:10px; line-height:1.2;
        }
        .scenario-home-chip strong { color:#3e4767; }
        .inicio-bottom-grid {
          display:grid; grid-template-columns:minmax(0,1.25fr) minmax(320px,.75fr); gap:14px;
        }
        .inicio-bottom-grid .panel-card {
          padding:16px 18px;
        }
        .inicio-bottom-grid .panel-card h3 {
          margin-bottom:2px;
        }
        .inicio-bottom-grid .panel-card .sub {
          margin-bottom:10px;
        }
        .inicio-bottom-grid table.dataTable {
          font-size:11px;
        }
        @media (max-width:1100px) {
          .inicio-intro,.inicio-bottom-grid { grid-template-columns:1fr; }
          .inicio-kpi-grid { grid-template-columns:repeat(2,minmax(0,1fr)); }
        }
        @media (max-width:720px) {
          .inicio-kpi-grid,.scenario-grid-home { grid-template-columns:1fr; }
        }
      "))
    ),
      div(class = "global-selection", uiOutput("recorte_global"))),
    tabPanel("Início", value = "inicio", icon = icon("th-large"),
      div(class = "inicio-shell",

        div(class = "inicio-intro",
          div(class = "inicio-intro-main",
            div(class = "eyebrow-home", "PAINEL COMPARATIVO · PNL 2050"),
            h2("Visão geral dos cenários"),
            p("Compare as rodadas do modelo, acompanhe as principais alterações de rede e consulte rapidamente os efeitos nos indicadores já integrados ao painel.")
          ),
          div(class = "inicio-reference-card",
            div(class = "mini-label", "REFERÊNCIA ATUAL"),
            uiOutput("inicio_referencia"),
            div(class = "ref-detail", "As diferenças das demais abas usam esta versão como base.")
          )
        ),

        div(class = "inicio-controls",
          div(class = "inicio-controls-title",
            div(
              h3("Cenários em análise"),
              p("A seleção acompanha todas as demais abas do painel.")
            )
          ),
          fluidRow(
            column(7,
              selectizeInput("cenarios", "Versões para analisar", escolhas,
                selected = selecionados, multiple = TRUE,
                options = list(plugins = list("remove_button"),
                  placeholder = "Selecione uma ou mais versões"))
            ),
            column(3,
              selectInput("referencia", "Referência para as diferenças",
                choices = escolhas[cadastro$cenario_id %in% selecionados],
                selected = referencia)
            ),
            column(2,
              div(class = "inicio-update-wrap",
                actionButton("recarregar", "Atualizar", icon = icon("refresh"),
                  class = "btn btn-default")
              )
            )
          )
        ),

        uiOutput("inicio_resultados"),

        div(class = "inicio-section-title",
          h3("O que caracteriza cada versão"),
          p("Resumo das alterações cadastradas para as rodadas selecionadas.")
        ),
        uiOutput("descritivos"),

        div(class = "inicio-bottom-grid",
          panel("Leitura rápida",
            "Como interpretar a comparação atual.",
            uiOutput("inicio_leitura")
          ),
          panel("Cenários cadastrados",
            "Situação dos resultados já integrados ao painel.",
            DT::DTOutput("cadastro_tabela")
          )
        )
      )
    ),
    construir_aba_matrizes(),
    tabPanel("TKU", value = "tku", icon = icon("chart-bar"),
      hero("TRABALHO DE TRANSPORTE", "Rede, modos e cargas", "Resultados das versões selecionadas, com diferenças contra a referência."),
      uiOutput("tku_disponibilidade"), uiOutput("tku_metricas"),
      fluidRow(column(7, panel("TKU por modo", "Bilhões de toneladas-quilômetro.", plotOutput("modos_plot", height = "390px"))),
        column(5, panel("Divisão modal", "Participação no total modal de cada versão.", plotOutput("participacao_plot", height = "390px")))),
      sidebarLayout(sidebarPanel(h3("Explorar cargas"),
        selectInput("tku_visao", "Detalhamento", c("Grupo de carga" = "grupo", "Produto" = "produto", "Modo × grupo" = "modo_grupo")),
        selectInput("tku_modo", "Modo · visão modo × grupo", "Todos"),
        selectInput("tku_grupo", "Grupo de carga", "Todos"),
        helpText("Cada detalhamento representa o mesmo trabalho de transporte. Os níveis não são somados entre si.")),
        mainPanel(panel("Comparação por carga", "Categorias com maior mudança em relação à referência; até 12 categorias.",
          plotOutput("tku_plot", height = "610px")),
          panel("Tabela completa", "Valores e diferenças em bilhões de TKU.", DT::DTOutput("tku_tabela"))))
    ),
    construir_aba_ferrovias(cadastro, selecionados, referencia),
    tabPanel("Portos", value = "portos", icon = icon("anchor"),
      hero("MOVIMENTAÇÃO PORTUÁRIA", "Complexos portuários", "Compare os volumes por complexo nas rodadas selecionadas e na referência ANTAQ 2023."),
      uiOutput("porto_disponibilidade"), uiOutput("porto_recursos_status"), uiOutput("porto_produto_status"),
      sidebarLayout(sidebarPanel(width = 3, h3("Explorar complexos"),
        actionButton("porto_limpar", "Limpar filtros de portos", icon = icon("eraser"), class = "clear-filters"),
        selectInput("porto_complexo", "Complexo portuário", "Todos"),
        selectInput("porto_uf", "UF", "Todos"), selectInput("porto_sentido", "Sentido", "Todos"),
        selectInput("porto_perfil", "Grupo de carga", "Todos"),
        selectInput("porto_produto", "Produto", "Todos"),
        helpText("O produto acompanha o grupo de carga. Volumes por produto já disponíveis na ANTAQ; versões do modelo dependem desse detalhamento."),
        tags$hr(), h4(class = "map-filter-heading", "Versões nos mapas"),
        selectInput("porto_mapa_a", "Mapa da primeira versão", escolhas[cadastro$cenario_id %in% selecionados], selected = referencia),
        selectInput("porto_mapa_b", "Mapa da segunda versão", escolhas[cadastro$cenario_id %in% setdiff(selecionados, referencia)], selected = setdiff(selecionados, referencia)[1]),
        helpText("Escolha duas versões da seleção inicial. Gráficos e tabelas consideram todas as versões selecionadas.")),
        mainPanel(width = 9, tabsetPanel(id = "porto_analise",
          tabPanel("Versões do modelo", value = "versoes", uiOutput("complexos_cobertura"), uiOutput("porto_metricas"),
          panel("Localização e volume por complexo", "Passe o mouse sobre as bolinhas para ver volume, versão e diferença. Arraste ou amplie um mapa para acompanhar a mesma região no outro.",
            uiOutput("porto_localizacao_status"),
            div(class = "map-toolbar", tags$button(type = "button", class = "btn btn-default", onclick = "window.pnlVoltarBrasil('modelo')", icon("expand"), " Ver Brasil")),
            div(class = "port-map-grid two",
              div(class = "port-map-card", uiOutput("porto_titulo_1"), saida_mapa_portos("porto_mapa_1", height = "390px")),
              div(class = "port-map-card", uiOutput("porto_titulo_2"), saida_mapa_portos("porto_mapa_2", height = "390px"))),
            uiOutput("porto_mapa_legenda"),
            p(class = "map-source", "Cada bolinha representa todo o complexo, em um porto/terminal de referência. Fundo e coordenadas estão incluídos no painel.")),
          panel("Volume por complexo portuário", "Milhões de toneladas. Passe o mouse sobre as barras para consultar os valores. Pontos associados ao mesmo complexo são somados uma única vez.", saida_grafico_portos("portos_plot", height = "560px")),
          panel("Diferenças por complexo", "Valores de cada complexo comparados com a referência inicial.", DT::DTOutput("portos_comparacao")),
          panel("Pontos e associações", "Detalhamento dos volumes de origem, complexos e associações pendentes.", DT::DTOutput("portos_tabela")),
          div(class = "insight", "Embarques e desembarques representam movimentação nos pontos e podem envolver a mesma carga. A soma dos dois sentidos não equivale a TU único transportado.")),
          tabPanel("ANTAQ 2023", value = "antaq",
            uiOutput("antaq_disponibilidade"), uiOutput("antaq_cobertura"), uiOutput("antaq_metricas"),
            panel("ANTAQ e versões no mapa", "Três mapas: ANTAQ 2023 e as duas versões escolhidas ao lado. A escala das bolinhas e o zoom são comuns entre os mapas.",
              div(class = "map-toolbar", tags$button(type = "button", class = "btn btn-default", onclick = "window.pnlVoltarBrasil('antaq')", icon("expand"), " Ver Brasil")),
              div(class = "port-map-grid three",
                div(class = "port-map-card", uiOutput("antaq_titulo_1"), saida_mapa_portos("antaq_mapa_1", height = "390px")),
                div(class = "port-map-card", uiOutput("antaq_titulo_2"), saida_mapa_portos("antaq_mapa_2", height = "390px")),
                div(class = "port-map-card", uiOutput("antaq_titulo_3"), saida_mapa_portos("antaq_mapa_3", height = "390px"))),
              uiOutput("antaq_mapa_legenda"),
              p(class = "map-source", "Ponto de referência de cada complexo: base de Terminais Portuários INFRA/ANTAQ, consulta em 01/10/2026. O ano do observado permanece 2023.")),
            panel("Complexos e movimentação observada", "ANTAQ 2023 e cenários selecionados. Até 12 complexos com maior diferença na cobertura comum.",
              saida_grafico_portos("antaq_plot", height = "620px")),
            panel("Diferenças por complexo em relação à ANTAQ", "O total observado e o volume comparável estão identificados separadamente. Diferença = modelo menos observado comparável.", DT::DTOutput("antaq_tabela")),
            tags$details(tags$summary("Pontos de origem da comparação"), DT::DTOutput("antaq_pontos_tabela")),
            tags$details(tags$summary("Cobertura dos dados ANTAQ recebidos"),
              p("Volumes do arquivo completo de 2023, antes dos filtros desta tela. Registros sem perfil, sentido, localização ou complexo utilizáveis permanecem na auditoria."),
              DT::DTOutput("antaq_auditoria")),
            div(class = "insight", "Fonte: campo ComplexoPortuario do CSV ANTAQ 2023 fornecido e pontos do comparativo de 17/09/2026. A ANTAQ é somada diretamente por complexo. A comparação usa os pontos de referência associados ao mesmo complexo em todas as versões. Municípios ligados a mais de um complexo ficam pendentes de associação dos pontos; o volume do modelo não é repartido automaticamente.")))))
    ),
    construir_aba_carregamentos(),
    construir_aba_emissoes(),
    construir_aba_distancia(),
    tabPanel("Custos", value = "custos", icon = icon("coins"),
      hero("CUSTOS DE TRANSPORTE", "Custos logísticos",
        "Compare as versões selecionadas a partir dos parâmetros ALFA/BETA e dos carregamentos da rede."),
      uiOutput("custos_disponibilidade"),
      uiOutput("custos_metricas"),
      fluidRow(
        column(7,
          panel("Custo por modo", "Custo total estimado por modo de transporte.",
            plotOutput("custos_modo_plot", height = "400px"))),
        column(5,
          panel("Custo unitário por modo", "Custo médio em R$/TKU.",
            plotOutput("custos_modo_tku_plot", height = "400px")))
      ),
      sidebarLayout(
        sidebarPanel(
          h3("Explorar custos"),
          selectInput("custos_visao", "Detalhamento",
            c("Grupo de carga" = "grupo",
              "Produto" = "produto",
              "Modo × grupo" = "modo_grupo")),
          selectInput("custos_modo", "Modo · visão modo × grupo", "Todos"),
          helpText("Os GTYPE não classificados nos quatro modos da análise são desconsiderados."),
          helpText("Custo = (ALFA + BETA × distância) × tonelagem carregada no link.")
        ),
        mainPanel(
          panel("Comparação por categoria",
            "Até 15 categorias com maior diferença absoluta de custo.",
            plotOutput("custos_detalhe_plot", height = "610px")),
          panel("Tabela completa",
            "Custos, TKU, custo por TKU e diferenças em relação à referência escolhida.",
            DT::DTOutput("custos_tabela"))
        )
      ),
      tags$details(
        tags$summary("Auditoria e parâmetros"),
        panel("Consistência dos carregamentos",
          "Conferência de T_grupo contra a soma dos produtos.",
          DT::DTOutput("custos_auditoria")),
        panel("Parâmetros ALFA/BETA",
          "Parâmetros médios utilizados nas versões selecionadas.",
          DT::DTOutput("custos_parametros"))
      ),
      div(class = "insight",
        "A tonelagem acumulada nos links representa carga em passagem e não deve ser interpretada como TU único transportado. Para comparação entre cenários, priorize custo total, TKU e custo/TKU.")
    ),
    tabPanel("Método e cobertura", value = "metodo", icon = icon("sliders-h"),
      hero("INTERPRETAÇÃO DOS RESULTADOS", "Método e cobertura", "Critérios usados nos comparativos disponíveis nesta etapa."),
      fluidRow(column(4, panel("TKU", "Trabalho de transporte",
        p("Os níveis geral, modo, grupo, produto e modo × grupo são desagregações independentes. O total vem da linha geral de cada cenário."))),
        column(4, panel("Portos e ferrovias", "Movimentação nos pontos",
          p("Os volumes mantêm os pontos e sentidos da prévia. TOTAL portuário é excluído. Associações ferroviárias conjuntas são mantidas sem dividir o volume entre empresas."))),
        column(4, panel("Comparações", "Dados ausentes e base zero",
          p("A ausência de dado é preservada. Com referência zero e valor positivo, a leitura é Novo fluxo e a variação percentual fica sem valor.")))),
      panel("Auditoria do TKU", "Links e somas de conferência das versões selecionadas.", DT::DTOutput("auditoria_tabela")),
      panel("Pendências ferroviárias", "Contagem dos registros recebidos com volume positivo e sentido pendente.", DT::DTOutput("pendencias_tabela")),
      div(class = "insight", "A aba Portos agrupa os resultados por complexo portuário e inclui a referência ANTAQ 2023. O detalhamento identifica os pontos associados e pendentes. As diferenças com a ANTAQ usam a cobertura comum das versões selecionadas. Confirme o ano das matrizes antes de interpretar a diferença como erro de calibração. Ferrovias usa a rede completa GTYPE = 2 e a malha independente do SAFF para os fluxos de 2023, com auditoria de caminhos, distâncias e geometrias. TU por link representa carga em passagem; não é somado como TU único transportado.")
    )
  )
}

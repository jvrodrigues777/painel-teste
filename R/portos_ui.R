construir_aba_portos <- function(cadastro, selecionados, referencia) {
  escolhas <- setNames(cadastro$cenario_id, cadastro$nome)

  tabPanel("Portos", value = "portos", icon = icon("anchor"),
    hero("MOVIMENTAÇÃO PORTUÁRIA", "Portos",
      "Nas versões do modelo, explore todos os portos por município. Na aba ANTAQ 2023, a comparação é agregada por complexo portuário."),
    uiOutput("porto_disponibilidade"),
    uiOutput("porto_recursos_status"),
    uiOutput("porto_produto_status"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h3("Explorar portos"),
        actionButton("porto_limpar", "Limpar filtros de portos", icon = icon("eraser"), class = "clear-filters"),
        selectizeInput("porto_complexo", "Porto município", choices = NULL,
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os portos")),
        selectizeInput("porto_uf", "UF", choices = NULL,
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todas as UFs")),
        selectizeInput("porto_sentido", "Sentido", choices = NULL,
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os sentidos")),
        selectizeInput(
          "porto_perfil", "Grupos de carga",
          choices = NULL, selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os grupos")
        ),
        selectizeInput(
          "porto_produto", "Produtos",
          choices = NULL, selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os produtos")
        ),
        helpText("Selecione vários portos, UFs, sentidos, grupos e produtos. Sem seleção, todos os valores são considerados."),
        tags$hr(),
        h4(class = "map-filter-heading", "Ranking dos complexos"),
        selectInput(
          "porto_ranking_n",
          "Quantidade no ranking",
          choices = c(
            "5" = "5", "10" = "10", "12" = "12", "15" = "15",
            "20" = "20", "25" = "25", "30" = "30", "40" = "40",
            "50" = "50", "75" = "75", "100" = "100",
            "Todos" = "Todos"
          ),
          selected = "12"
        ),
        selectInput(
          "porto_ranking_base",
          "Ordenar complexos por",
          choices = c("Movimentação ANTAQ 2023" = "antaq_observado"),
          selected = "antaq_observado"
        ),
        helpText("O ranking usa complexos portuários agregados. Na aba ANTAQ, “Maior diferença absoluta” é calculada em relação à ANTAQ 2023. Na aba de versões do modelo, a comparação usa a referência escolhida na página inicial."),
        helpText("Os filtros desta coluna atualizam mapas e gráficos automaticamente.")
      ),
      mainPanel(
        width = 9,
        tabsetPanel(
          id = "porto_analise",
          tabPanel("Versões do modelo", value = "versoes",
            uiOutput("porto_metricas"),
            panel("Localização dos portos associados",
              "Escolha as duas versões acima dos mapas. A troca de cenário e os filtros laterais atualizam a comparação automaticamente.",
              uiOutput("porto_localizacao_status"),
              div(class = "map-scenario-selector",
                fluidRow(
                  column(6, selectInput("porto_mapa_a", "Cenário · mapa esquerdo",
                    escolhas[cadastro$cenario_id %in% selecionados], selected = referencia)),
                  column(6, selectInput("porto_mapa_b", "Cenário · mapa direito",
                    escolhas[cadastro$cenario_id %in% setdiff(selecionados, referencia)],
                    selected = setdiff(selecionados, referencia)[1]))
                )),
              div(class = "map-toolbar",
                tags$button(type = "button", class = "btn btn-default",
                  onclick = "window.pnlVoltarBrasil('modelo')", icon("expand"), " Ver Brasil")),
              div(class = "port-map-grid two",
                div(class = "port-map-card", uiOutput("porto_titulo_1"), saida_mapa_portos("porto_mapa_1", height = "390px")),
                div(class = "port-map-card", uiOutput("porto_titulo_2"), saida_mapa_portos("porto_mapa_2", height = "390px"))),
              uiOutput("porto_mapa_legenda"),
              p(class = "map-source", "Os gráficos e tabelas incluem todos os portos do modelo por município. No mapa, somente portos associados a complexo usam o ponto de referência geográfico do complexo.")),
            panel("Ranking dos complexos portuários",
              "Milhões de toneladas. O critério e a quantidade são definidos em “Ranking dos complexos”. Pontos associados ao mesmo complexo são somados uma única vez.",
              uiOutput("portos_ranking_leitura"),
              uiOutput("portos_plot_container")),
            panel("Diferenças por porto", "Valores de cada porto município comparados com a referência inicial.", DT::DTOutput("portos_comparacao")),
            panel("Portos do modelo", "Detalhamento por porto município, perfil, sentido e associação quando disponível.", DT::DTOutput("portos_tabela")),
            div(class = "insight", "Embarques e desembarques representam movimentação nos pontos e podem envolver a mesma carga. A soma dos dois sentidos não equivale a TU único transportado.")
          ),
          tabPanel("ANTAQ 2023", value = "antaq",
            uiOutput("antaq_disponibilidade"),
            uiOutput("antaq_metricas"),
            panel("ANTAQ e versões no mapa",
              "Três mapas: ANTAQ 2023 e as duas versões escolhidas ao lado. A escala das bolinhas e o zoom são comuns entre os mapas.",
              div(class = "map-toolbar",
                tags$button(type = "button", class = "btn btn-default",
                  onclick = "window.pnlVoltarBrasil('antaq')", icon("expand"), " Ver Brasil")),
              div(class = "port-map-grid three",
                div(class = "port-map-card", uiOutput("antaq_titulo_1"), saida_mapa_portos("antaq_mapa_1", height = "390px")),
                div(class = "port-map-card", uiOutput("antaq_titulo_2"), saida_mapa_portos("antaq_mapa_2", height = "390px")),
                div(class = "port-map-card", uiOutput("antaq_titulo_3"), saida_mapa_portos("antaq_mapa_3", height = "390px"))),
              uiOutput("antaq_mapa_legenda"),
              p(class = "map-source", "Ponto de referência de cada complexo: base de Terminais Portuários INFRA/ANTAQ, consulta em 01/10/2026. O ano do observado permanece 2023.")),
            panel("Ranking dos complexos portuários",
              "ANTAQ 2023 e cenários selecionados no mesmo conjunto de complexos. O critério e a quantidade são definidos no filtro lateral.",
              uiOutput("antaq_ranking_leitura"),
              uiOutput("antaq_plot_container")),
            panel("Diferença percentual em relação à ANTAQ",
              "Variação dos cenários em relação à movimentação observada na ANTAQ 2023. Valores positivos indicam movimentação acima do observado e valores negativos, abaixo.",
              div(class = "insight",
                strong("Como ler: "),
                "a linha central representa 0%. As barras à direita estão acima da ANTAQ; as barras à esquerda estão abaixo."),
              uiOutput("antaq_diferenca_plot_container")),
            panel("Diferenças por complexo em relação à ANTAQ",
              "O total observado e o volume comparável estão identificados separadamente. Diferença = modelo menos observado comparável.",
              DT::DTOutput("antaq_tabela")),
            tags$details(tags$summary("Pontos de origem da comparação"), DT::DTOutput("antaq_pontos_tabela")),
            tags$details(tags$summary("Cobertura dos dados ANTAQ recebidos"),
              p("Volumes do arquivo completo de 2023, antes dos filtros desta tela. Registros sem perfil, sentido, localização ou complexo utilizáveis permanecem na auditoria."),
              DT::DTOutput("antaq_auditoria")),
            div(class = "insight", "Fonte: campo ComplexoPortuario do CSV ANTAQ 2023 fornecido e pontos do comparativo de 17/09/2026. A ANTAQ é somada diretamente por complexo. A comparação usa os pontos de referência associados ao mesmo complexo em todas as versões. Municípios ligados a mais de um complexo ficam pendentes de associação dos pontos; o volume do modelo não é repartido automaticamente.")
          )
        )
      )
    )
  )
}

emissoes_saida_grafico <- function(id, height = "360px") {
  if (plotly_disponivel) plotly::plotlyOutput(id, height = height) else shiny::plotOutput(id, height = height)
}

construir_aba_emissoes <- function() {
  tabPanel("Emissões", value = "emissoes", icon = icon("leaf"),
    tags$link(rel = "stylesheet", href = "styles_emissoes.css?v=20261013-2"),
    hero("GASES DE EFEITO ESTUFA", "Emissões do transporte de cargas",
      "Compare as emissões estimadas a partir do TKU e de fatores de emissão por modo e grupo de carga."),
    uiOutput("emissoes_status"),
    sidebarLayout(sidebarPanel(width = 3,
      h3("Explorar emissões"),
      actionButton("emissoes_limpar", "Limpar filtros", icon = icon("eraser"), class = "clear-filters"),
      selectInput("emissoes_grupo", "Grupo de carga", c("Todos" = "Todos",
        setNames(names(emissoes_grupos), paste0(names(emissoes_grupos), " · ", unname(emissoes_grupos))))),
      selectInput("emissoes_modo", "Modo de transporte", c("Todos", names(emissoes_cores))),
      helpText("A nova metodologia pode ser preparada para todas as versões cadastradas que possuam tku.csv."),
      helpText("Limpar filtros retorna a Todos e à comparação inicial das roscas.")),
    mainPanel(width = 9,
      uiOutput("emissoes_metricas"),
      panel("Emissão total por versão", "Total dos modos e grupos do recorte, em toneladas de CO₂ equivalente.",
        uiOutput("emissoes_total_ui")),
      panel("Contribuição dos modos", "Passe o mouse para ver a emissão e a participação de cada modo. Os percentuais usam o recorte atual.",
        div(class = "map-scenario-selector",
          fluidRow(
            column(3, radioButtons("emissoes_nroscas", "Quantidade", c("2 versões" = "2", "3 versões" = "3"), selected = "2", inline = TRUE)),
            column(3, selectInput("emissoes_rosca_a", "Versão 1", choices = NULL)),
            column(3, selectInput("emissoes_rosca_b", "Versão 2", choices = NULL)),
            column(3, conditionalPanel("input.emissoes_nroscas == '3'", selectInput("emissoes_rosca_c", "Versão 3", choices = NULL)))
          )),
        uiOutput("emissoes_roscas"),
        div(class = "emissoes-legenda", lapply(names(emissoes_cores), function(m)
          span(span(class = "emissoes-cor", style = paste0("background:", emissoes_cores[[m]])), m)))),
      panel("Comparação por modo", "Emissões absolutas por modo nas versões da seleção inicial.",
        emissoes_saida_grafico("emissoes_modal_plot", "420px")),
      panel("Valores e diferenças", "Diferença = cenário menos referência.",
        downloadButton("emissoes_csv", "Baixar resultados do recorte"), DT::DTOutput("emissoes_tabela")),
      tags$details(tags$summary("Cobertura e auditoria"),
        p("A cobertura corresponde ao TKU para o qual existe combinação modo × grupo com fator cadastrado."),
        DT::DTOutput("emissoes_cobertura"),
        p("A auditoria apresenta o TKU utilizado, o fator aplicado e a emissão resultante para cada modo e grupo de carga."),
        downloadButton("emissoes_auditoria_csv", "Baixar auditoria do recorte"), DT::DTOutput("emissoes_auditoria")),
      tags$details(tags$summary("Como calculamos as emissões"),
        p("A fonte de atividade é o TKU processado de cada cenário. O painel não utiliza mais os fatores de emissão gravados na rede ou no gee.sqlite3."),
        p("Cálculo: emissão (tCO₂e) = TKU × fator (gCO₂e/TKU) ÷ 1.000.000."),
        p("Grupos: Carga geral = CGC e CGNC; Granéis líquidos = GL; Granéis sólidos agrícolas = GSA; Granéis sólidos minerais = GSM e OGSM."),
        p("Modos: GTYPE 1 = Rodoviário; 2 e 13 = Ferroviário; 4 e 17 = Cabotagem; 6, 7, 12, 15, 16 e 18 = Hidrovias. GTYPE 11 e os demais códigos não entram no cálculo."),
        p("Fatores (gCO₂e/TKU): Hidrovias = 2,7 / 2,6 / 4,7 / 7,6; Ferrovias = 10,4 / 14,5 / 7,9 / 21,5; Rodovias = 56,6 / 35,6 / 54,6 / 52,0; Cabotagem = 4,4 / 4,4 / 4,8 / 9,1, respectivamente para granéis sólidos minerais, granéis sólidos agrícolas, granéis líquidos e carga geral."),
        p("O script 14 gera o resultado preparado. No ambiente de publicação/Docker o painel lê o RDS pronto e não precisa acessar o banco SQLite.")))))
}

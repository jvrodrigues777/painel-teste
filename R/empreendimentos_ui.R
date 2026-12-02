construir_aba_empreendimentos <- function() {
  tabPanel("Empreendimentos", value = "empreendimentos", icon = icon("route"),
    tags$style(HTML('
      #emp-pagina .emp-contexto{margin:0 0 18px;color:#6a7d99;font-size:12px}
      #emp-pagina .emp-contexto h3{font-size:19px;color:#283D69;margin:0 0 7px;font-weight:750}
      #emp-pagina .emp-cenarios{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:16px;margin-bottom:20px}
      #emp-pagina .emp-cenario{border:1px solid #e3e9f3;border-radius:18px;padding:18px 22px;background:#fff}
      #emp-pagina .emp-cenario .emp-cenario-nome{font-weight:700;color:#283d69;margin-bottom:12px;display:flex;justify-content:space-between;gap:8px}
      #emp-pagina .emp-pill{font-size:10px;font-weight:600;border-radius:20px;padding:4px 9px;background:#ffffffaa;color:#607688}
      #emp-pagina .emp-cenario-dados{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px}
      #emp-pagina .emp-kpi-label{font-size:11px;color:#71809e;margin-bottom:6px}
      #emp-pagina .emp-kpi-value{font-size:19px;font-weight:750;color:#283D69;line-height:1.15}
      #emp-pagina .emp-kpi-sub{font-size:10px;color:#7f8da6;margin-top:7px}
      #emp-pagina .emp-visao{display:grid;grid-template-columns:minmax(0,2.8fr) minmax(245px,1fr);gap:18px;align-items:start}
      #emp-pagina .emp-par-mapas{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:12px}
      #emp-pagina .emp-map-card{background:#fcfdff;border:1px solid #e3e9f3;border-radius:14px;padding:12px;min-width:0}
      #emp-pagina .emp-map-card h4{font-size:13px;color:#283D69;font-weight:700;margin:0 0 4px}
      #emp-pagina .emp-map-card .emp-map-sub{font-size:10px;color:#7b8aa4;margin-bottom:8px;min-height:18px}
      #emp-pagina .emp-toolbar{display:flex;gap:8px;align-items:center;flex-wrap:wrap;margin:12px 0}
      #emp-pagina .emp-toolbar .checkbox{margin:0 0 0 auto;font-size:11px}
      #emp-pagina .emp-grafico .panel-card{padding:16px 16px 8px;margin-bottom:14px}
      #emp-pagina .emp-grafico h3{font-size:13px;margin-bottom:4px}
      #emp-pagina .emp-grafico .sub{font-size:10px}
      #emp-pagina .emp-legenda{display:flex;flex-wrap:wrap;gap:12px;font-size:11px;color:#607688;margin:12px 0 3px}
      #emp-pagina .emp-legenda i{display:inline-block;width:23px;border-top:3px solid;vertical-align:middle;margin-right:5px}
      #emp-pagina .emp-qualidade{font-size:11px;color:#73829c;margin:10px 0}
      #emp-pagina .emp-qualidade summary{cursor:pointer;font-weight:600}
      #emp-pagina .emp-filtros .help-block{font-size:11px}
      #emp-pagina .emp-exportar{display:flex;gap:8px;flex-wrap:wrap;margin-top:15px}
      @media(max-width:1450px){#emp-pagina .emp-visao{grid-template-columns:minmax(0,1fr)}#emp-pagina .emp-grafico{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px}}
      @media(max-width:1050px){#emp-pagina .emp-cenarios,#emp-pagina .emp-par-mapas{grid-template-columns:minmax(0,1fr)}#emp-pagina .emp-grafico{grid-template-columns:minmax(0,1fr)}}
    ')),
    tags$script(HTML("window.emp2Zoom=function(tipo){if(window.emp2Controller)window.emp2Controller.zoom(tipo);};")),
    div(id = "emp-pagina",
      hero("PNL 2050 · ANÁLISE LOCAL", "Empreendimentos", "Compare os trechos e os indicadores de transporte entre as versões do modelo."),
      sidebarLayout(
        sidebarPanel(width = 3, div(class = "emp-filtros", h3("Explorar empreendimentos"),
          actionButton("emp_limpar", "Limpar filtros", icon = icon("eraser"), class = "clear-filters"),
          uiOutput("emp_modos_ui"), uiOutput("emp_codigos_ui"),
          selectizeInput("emp_grupo", "Grupos de carga", choices = c("CGC", "CGNC", "GL", "GSA", "GSM", "OGSM"), multiple = TRUE,
            options = list(plugins = list("remove_button"), placeholder = "Todos · selecione um ou mais grupos")),
          helpText("Sem seleção, todos os itens do filtro são considerados. É possível combinar vários modos, empreendimentos e grupos."),
          tags$hr(), uiOutput("emp_versoes_ui"), uiOutput("emp_referencia_ui"),
          helpText("As versões disponíveis são as escolhidas na página inicial."),
          tags$hr(),
          selectInput("emp_metrica", "Indicador no mapa", choices = c("Carregamento · TU" = "tu", "Trabalho de transporte · TKU" = "tku",
            "Emissões de circulação" = "emissao_tco2e", "Custo de transporte" = "custo_r", "Fator do empreendimento" = "fator_empreendimento",
            "Tipo de empreendimento" = "tipo_empreendimento", "Parcela β × distância" = "beta_distancia", "Beta médio ponderado pela carga" = "beta_ponderado"), selected = "fator_empreendimento"),
          checkboxInput("emp_rotulos", "Mostrar valores nos trechos", FALSE),
          helpText("Passe o mouse nos trechos para consultar valores. Use a roda do mouse para aproximar e arraste o mapa para navegar."))),
        mainPanel(width = 9,
          uiOutput("emp_contexto"), uiOutput("emp_cartoes"),
          div(class = "emp-visao",
            panel("Empreendimentos nas versões do modelo", "Mesmos filtros e cores nos dois mapas.",
              fluidRow(column(6, uiOutput("emp_mapa_a_seletor")), column(6, uiOutput("emp_mapa_b_seletor"))),
              div(class = "emp-toolbar",
                tags$button(type = "button", class = "btn btn-default", onclick = "window.emp2Zoom('brasil')", icon("expand"), "Ver Brasil"),
                tags$button(type = "button", class = "btn btn-default", onclick = "window.emp2Zoom('recorte')", icon("search-plus"), "Aproximar seleção"),
                checkboxInput("emp_sincronizar", "Sincronizar mapas", TRUE)),
              div(class = "emp-par-mapas",
                div(class = "emp-map-card", uiOutput("emp_titulo_a"), uiOutput("emp_mapa_a_ui")),
                div(class = "emp-map-card", uiOutput("emp_titulo_b"), uiOutput("emp_mapa_b_ui"))),
              uiOutput("emp_legenda")),
            div(class = "emp-grafico",
              panel("Emissões de circulação", "tCO₂e", plotOutput("emp_graf_emissoes", height = "170px")),
              panel("Custo de transporte", uiOutput("emp_custo_subtitulo"), plotOutput("emp_graf_custos", height = "170px")),
              panel("Extensão do empreendimento", "Infraestrutura física · km", plotOutput("emp_graf_distancia", height = "170px")))),
          panel("Análise por fator do empreendimento", "Mesmas cores nos dois mapas.", checkboxInput("emp_expandir_fatores", "Mostrar análise por fator", FALSE), DT::DTOutput("emp_fatores")),
          uiOutput("emp_qualidade"),
          panel("Comparação dos indicadores", "Resultados do conjunto selecionado. Links compartilhados são contados uma única vez no total.",
            DT::DTOutput("emp_tabela"), div(class = "emp-exportar", downloadButton("emp_baixar_resumo", "Baixar comparação CSV"))),
          tags$details(class = "panel-card emp-qualidade", tags$summary("Resultados por empreendimento"),
            p("Cada linha representa um empreendimento em uma versão. Empreendimentos sobrepostos não devem ser somados entre si."),
            checkboxInput("emp_expandir_detalhe", "Carregar tabela por empreendimento", FALSE),
            DT::DTOutput("emp_por_empreendimento")),
          tags$details(class = "panel-card emp-qualidade", tags$summary("Conferir links e método de cálculo"),
            p("Extensão: cada trecho físico é contado uma vez. TKU: carga por sentido × extensão geométrica original do trecho. TU: maior carregamento entre os trechos físicos, somando os sentidos."),
            p("Resultados parciais somam os valores disponíveis. Links sem informação não são considerados zero. A cobertura aparece nos cartões e na tabela."),
            p("Emissões: TKU por grupo × fator da aba Emissões. Custo: resultado monetário completo por link/grupo, quando disponível. A parcela beta × distância é mostrada separadamente e não equivale ao custo completo."),
            p("Extensão não é distância média das viagens. Estes resultados locais não medem, isoladamente, o benefício do empreendimento sobre toda a rede."),
            checkboxInput("emp_expandir_links", "Carregar links do recorte", FALSE), DT::DTOutput("emp_links"),
            downloadButton("emp_baixar_links", "Baixar links CSV"))))))
}

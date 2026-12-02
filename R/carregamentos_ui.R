construir_aba_carregamentos <- function() {
  tabPanel("Rede e carregamento", value = "carregamentos", icon = icon("map"),
    tags$script(src = "mapas_carregamentos.js?v=20261005-3"),
    tags$style(HTML("
      .pnl-carregamentos-amplo .port-map-grid { gap:18px; }
      .pnl-carregamentos-amplo .port-map-card { min-width:0; overflow:hidden; }
      .pnl-carregamentos-amplo .carregamento-imagem,
      .pnl-carregamentos-amplo .carregamento-salvo { min-height:400px; }
      .pnl-carregamentos-amplo .carregamento-png { width:100%; height:auto; max-height:720px; object-fit:contain; cursor:zoom-in; }
      .pnl-carregamentos-amplo .plotly, .pnl-carregamentos-amplo .js-plotly-plot {width:100% !important;}
      .pnl-carregamentos-amplo .pnl-map-actions { display:flex; flex-wrap:wrap; align-items:center; gap:8px; margin:10px 0; }
      .pnl-carregamentos-amplo .port-map-card.pnl-map-full {
        position:fixed !important; inset:2vh 2vw !important; width:96vw !important;
        height:96vh !important; max-height:96vh !important; max-width:none !important;
        z-index:99999 !important; background:white; padding:16px !important;
        border-radius:14px; overflow:auto; box-shadow:0 0 0 100vmax rgba(10,20,35,.75);
      }
      .pnl-carregamentos-amplo .pnl-map-full .carregamento-png { max-height:calc(96vh - 230px); cursor:zoom-out; }
      .pnl-carregamentos-amplo .pnl-map-full .html-widget {min-height:calc(96vh - 230px) !important;}
      @media (max-width:1050px) { .pnl-carregamentos-amplo .port-map-grid {display:block !important;}
        .pnl-carregamentos-amplo .port-map-card {margin-bottom:16px;} }
    ")),
    tags$script(HTML("
      window.pnlToggleMapaAmplo = function(btn) {
        var card=btn.closest('.port-map-card'); if(!card) return;
        var aberto=card.classList.toggle('pnl-map-full');
        btn.innerHTML=aberto?'Fechar ampliação':'Ampliar mapa';
        if(window.Plotly) {setTimeout(function(){
          card.querySelectorAll('.js-plotly-plot').forEach(function(p){window.Plotly.Plots.resize(p);});
        },120);} } ;
      document.addEventListener('keydown', function(ev){ if(ev.key==='Escape') {
        document.querySelectorAll('.pnl-carregamentos-amplo .pnl-map-full').forEach(function(card){
          card.classList.remove('pnl-map-full'); var btn=card.querySelector('.pnl-map-expand');
          if(btn) btn.innerHTML='Ampliar mapa';
          if(window.Plotly) setTimeout(function(){card.querySelectorAll('.js-plotly-plot').forEach(function(p){window.Plotly.Plots.resize(p);});},120);
        }); }});
    ")),
    tags$link(rel = "stylesheet", href = "styles_carregamentos.css?v=20261005-3"),
    hero("USO DA REDE", "Carregamento por modo de transporte",
      "Compare as versões com cores por modo e espessura por volume. Escolha mapas preparados ou explore o formato interativo."),
    uiOutput("carregamento_status"),
    sidebarLayout(sidebarPanel(width = 3,
      h3("Explorar carregamentos"),
      actionButton("carregamento_limpar", "Limpar filtros", icon = icon("eraser"), class = "clear-filters"),
      selectInput("carregamento_modo", "Modo de transporte", c("Todos", names(cores_modos_carregamentos))),
      selectInput("carregamento_grupo", "Grupo de carga", c("Todos", grupos_ferro)),
      selectInput("carregamento_produto", "Produto", "Todos"),
      selectInput("carregamento_formato", "Formato dos mapas", c("Mapas preparados (rápido)" = "salvo",
        "Interativo: zoom e informações" = "interativo", "Imagem do recorte" = "imagem"), selected = "salvo"),
      conditionalPanel("input.carregamento_formato != 'salvo'",
        textInput("carregamento_nome", "Nome da rodovia, ferrovia ou linha", placeholder = "Ex.: MRS, FNS, BR-153"),
        selectizeInput("carregamento_tipo", "LINK_TYPE", choices = "Todos", options = list(placeholder = "Todos")),
        selectInput("carregamento_sentido", "Sentido direcional", c("Todos", "Menor → maior nó", "Maior → menor nó"))),
      tags$hr(),
      conditionalPanel("input.carregamento_formato != 'salvo'",
        selectInput("carregamento_visao", "Visualização", c("Carregamento por modo" = "volume", "Diferença contra referência" = "diferenca"))),
      selectInput("carregamento_cobertura", "Linhas exibidas",
        c("95% das passagens" = "95", "Fluxos acima de 0,1 t (detalhado)" = "100"), selected = "95"),
      helpText("O mapa principal destaca os links que acumulam 95% das passagens. Indicadores, gráficos e CSV continuam usando todo o recorte."),
      tags$hr(),
      h4("Exportação detalhada"),
      selectInput("carregamento_exportar_modo", "Modo no arquivo",
        c("Todos", names(cores_modos_carregamentos))),
      helpText("Escolha o modo e baixe o PNG do cenário desejado. O arquivo é gerado apenas no clique."),
      conditionalPanel("input.carregamento_formato != 'salvo'",
        checkboxInput("carregamento_empreendimentos", "Destacar empreendimentos cadastrados", FALSE)),
      helpText("Mapas preparados usam cenário, grupo/produto e cobertura. Para examinar um modo específico, use o mapa interativo ou exporte o PNG detalhado."),
      helpText("Os filtros atualizam os dois mapas automaticamente. Indicadores e gráfico continuam considerando todas as versões selecionadas.")),
    mainPanel(width = 9,
      uiOutput("carregamento_metricas"),
      panel("Carregamentos nas redes", "Escolha duas versões para comparar. A troca dos cenários e dos filtros laterais atualiza os mapas automaticamente.",
        div(class = "map-scenario-selector",
          fluidRow(
            column(6, selectInput("carregamento_mapa_a", "Cenário · mapa esquerdo", choices = NULL)),
            column(6, selectInput("carregamento_mapa_b", "Cenário · mapa direito", choices = NULL))
          )),
        conditionalPanel("input.carregamento_formato == 'interativo'",
          div(class = "map-toolbar", tags$button(type = "button", class = "btn btn-default",
            onclick = "window.pnlVoltarCarregamentos()", icon("expand"), " Ver Brasil"))),
        uiOutput("carregamento_mapas", class = "pnl-carregamentos-amplo"),
        uiOutput("carregamento_legenda"), uiOutput("carregamento_cobertura_info")),
      panel("Carregamento máximo por modo",
        "Maior carregamento em um link direcional de cada modo, em cada versão selecionada. O TU dos links representa carga em passagem.",
        uiOutput("carregamento_plot_ui")),
      panel("Atributos das versões exibidas nos mapas",
        "O arquivo contém o recorte completo, inclusive linhas abaixo do limite visual, dados ausentes e links novos ou removidos.",
        downloadButton("carregamento_csv", "Baixar atributos e diferenças"),
        DT::DTOutput("carregamento_tabela")),
      panel("Empreendimentos e fatos cadastrados",
        "Nomes e demais atributos do cadastro são preservados. O destaque espacial exige NO + FROMNODENO + TONODENO.",
        uiOutput("carregamento_empreendimentos_status"), DT::DTOutput("carregamento_empreendimentos_tabela")),
      tags$details(tags$summary("Critérios do mapa e desempenho"),
        p("GTYPE segue o script de carregamentos enviado: 1 rodoviário; 2 e 13 ferroviário; 4, 6, 7, 12, 15, 16, 17 e 18 hidroviário/marítimo; demais códigos Outro."),
        p("O recorte padrão de 95% inclui o link que atinge o limite acumulado. O filtro detalhado seleciona fluxos acima de 0,1 t.  Mapas preparados usam o ranking de cada versão e uma escala comum a todas as redes preparadas no lote. Nos outros formatos, usamos a união das linhas selecionadas nas versões exibidas; diferenças usam o valor absoluto."),
        p("As redes são preparadas antes de abrir o Shiny. A geometria simplificada serve ao desenho; volumes e chaves permanecem completos. O resultado lê apenas o campo escolhido e a geometria dos mapas ativos."),
        p("Mapas preparados abrem os PNGs principais gerados em lote pelo script 12. O download por modo é gerado sob demanda.  Abra a imagem ampliada para examinar os detalhes. Interativo permite zoom e consulta dos links ao passar o mouse; Gerar imagem do recorte desenha o filtro atual."),
        p("Cada chave contém NO, FROMNODENO e TONODENO. Ausência confirmada na rede completa equivale a zero para comparar links novos/removidos; coluna ausente e volume NA continuam sem dado."),
        p("A soma dos carregamentos dos links não representa TU único transportado nem participação modal da demanda. O ano é o declarado no cadastro do cenário, quando informado.")))))
}

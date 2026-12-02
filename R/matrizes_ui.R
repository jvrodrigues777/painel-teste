construir_aba_matrizes <- function() {
  tabPanel("Matrizes OD", value = "matrizes", icon = icon("table"),
    tags$script(src = "mapas_matrizes.js?v=20261002-1"),
    tags$script(HTML("
      (function() {
        // No Shiny, o elemento com id matriz_mapa_1/2 costuma SER o grafico
        // Plotly; nao apenas um container com o grafico como descendente.
        var sincronizando = false;
        var ultimaVista = null;
        var registro = 0;
        function graficos() {
          return ['matriz_mapa_1', 'matriz_mapa_2'].map(function(id) {
            var root = document.getElementById(id);
            if (!root) return null;
            if (root.classList.contains('js-plotly-plot') && root._fullLayout) return root;
            var child = root.querySelector('.js-plotly-plot');
            return child && child._fullLayout ? child : null;
          }).filter(Boolean);
        }
        function faixa(ev, eixo, el) {
          if (Array.isArray(ev[eixo + '.range'])) return ev[eixo + '.range'].slice();
          if (ev[eixo + '.range[0]'] !== undefined && ev[eixo + '.range[1]'] !== undefined)
            return [ev[eixo + '.range[0]'], ev[eixo + '.range[1]']];
          var ax = el._fullLayout && el._fullLayout[eixo];
          return ax && ax.range ? ax.range.slice() : null;
        }
        function aplicar(destino, vista) {
          if (!destino || !destino._fullLayout || !window.Plotly) return Promise.resolve();
          return Promise.resolve(window.Plotly.relayout(destino, vista)).catch(function() {});
        }
        window.pnlVincularMapaMatrizes = function(el) {
          if (!el || !el.on || !window.Plotly) return;
          // O onRender pode executar novamente apos um filtro, mas nao duplica eventos.
          if (el.__pnlZoomMatrizesHandler) el.removeListener('plotly_relayout', el.__pnlZoomMatrizesHandler);
          var handler = function(ev) {
            if (sincronizando || !ev) return;
            var alterou = Object.keys(ev).some(function(k) {
              return /^([xy]axis[.]range|[xy]axis[.]autorange)/.test(k);
            });
            if (!alterou) return;
            var x = faixa(ev, 'xaxis', el);
            var y = faixa(ev, 'yaxis', el);
            if (!x || !y) return;
            var vista = {'xaxis.range': x, 'yaxis.range': y,
              'xaxis.autorange': false, 'yaxis.autorange': false};
            ultimaVista = vista;
            var outros = graficos().filter(function(p) { return p !== el; });
            if (!outros.length) return;
            sincronizando = true;
            var id = ++registro;
            Promise.all(outros.map(function(p) { return aplicar(p, vista); })).then(function() {
              if (id === registro) sincronizando = false;
            });
          };
          el.__pnlZoomMatrizesHandler = handler;
          el.on('plotly_relayout', handler);
          if (ultimaVista) {
            sincronizando = true;
            var id = ++registro;
            aplicar(el, ultimaVista).then(function() {
              if (id === registro) sincronizando = false;
            });
          }
        };
        // O comando de limpar os filtros pode tambem restaurar o enquadramento.
        if (window.Shiny && window.Shiny.addCustomMessageHandler) {
          window.Shiny.addCustomMessageHandler('pnlMatrizesBrasil', function(mensagem) {
            ultimaVista = null;
          });
        }
      })();
    ")),
    tags$style(HTML(".matriz-status p:last-child{margin-bottom:0}.matriz-cenario{margin:20px 0 10px;font-size:16px;font-weight:700;color:#596587}.matriz-map-title{font-size:14px;font-weight:700;color:#52617e;margin:0 0 12px}.matriz-nota{font-size:12px;color:#77859c;line-height:1.7}.matriz-grid{margin-bottom:20px}")),
    hero("MATRIZ OD", "Produção e atração por região", "Explore as matrizes de 2023 e 2050."),
    uiOutput("matriz_status"),
    sidebarLayout(
      sidebarPanel(width = 3, h3("Explorar matrizes"),
        actionButton("matriz_limpar", "Limpar filtros de matrizes", icon = icon("eraser"), class = "clear-filters"),
        radioButtons("matriz_lado", "Localização das bolinhas", c("Origem · produção" = "origem", "Destino · atração" = "destino"), selected = "origem"),
        selectInput("matriz_nivel", "Agregação geográfica", c("Região Geográfica Imediata" = "imediata"), selected = "imediata"),
        selectizeInput("matriz_mercado", "Mercado",
          choices = c("Mercado interno · municípios BR"="interno",
                      "Exportação"="exportacao", "Importação"="importacao"),
          selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os fluxos")),
        selectizeInput(
          "matriz_grupo", "Grupos de carga",
          choices = NULL, selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os grupos")
        ),
        selectizeInput(
          "matriz_produto", "Produtos",
          choices = NULL, selected = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os produtos")
        ),
        helpText("Selecione vários grupos e/ou produtos. Sem seleção, todos são considerados. Produtos de grupos diferentes podem ser combinados no mesmo recorte."),
        selectizeInput("matriz_uf_o", "UF de origem", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todas as UFs")),
        selectizeInput("matriz_origem", "Município / zona de origem", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todas as origens · pesquise para selecionar")),
        selectizeInput("matriz_uf_d", "UF de destino", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todas as UFs")),
        selectizeInput("matriz_destino", "Município / zona de destino", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Todos os destinos · pesquise para selecionar")),
        helpText("Selecione várias UFs, origens e destinos. Sem seleção, considera todos. Dentro de cada filtro, as opções são combinadas; entre origem e destino, os critérios são aplicados juntos."),
        tags$hr(), h4(class = "map-filter-heading", "Comparação nos mapas"),
        radioButtons("matriz_comparacao", "Comparar", c("2023 × 2050" = "anos", "Duas versões" = "versoes"), selected = "anos"),
        selectInput("matriz_mapa_a", "Primeira versão / versão dos anos", c("Selecione versões no início" = "")),
        conditionalPanel("input.matriz_comparacao == 'versoes'",
          selectInput("matriz_mapa_b", "Segunda versão", c("Sem outra versão" = "")),
          selectInput("matriz_ano_mapas", "Ano dos dois mapas", c("2023", "2050"), selected = "2050")),
        helpText("Os mapas usam duas vistas. Os indicadores, gráficos e arquivos CSV consideram todas as versões da seleção inicial com matriz disponível.")),
      mainPanel(width = 9,
        uiOutput("matriz_metricas"),
        panel("Localização e volume", "Passe o mouse para ver o nome da zona, os volumes dos dois anos e a variação. O zoom acompanha o outro mapa.",
          fluidRow(
             column(6, selectInput("matriz_cobertura", "Locais exibidos nos mapas",
               c("Concentrar 95% do volume" = "95", "Exibir todos os locais" = "100"),
               selected = "95", width = "100%")),
             column(6, selectInput("matriz_min_t", "Volume mínimo por região no mapa",
               c("Sem corte" = "0", "Acima de 10 t" = "10", "Acima de 100 t" = "100",
                 "Acima de 1.000 t" = "1000", "Acima de 10.000 t" = "10000"),
               selected = "10", width = "100%"))
           ),
          div(class = "port-map-grid two",
            div(class = "port-map-card", uiOutput("matriz_titulo_mapa_a"), saida_mapa_portos("matriz_mapa_1", "510px")),
            div(class = "port-map-card", uiOutput("matriz_titulo_mapa_b"), saida_mapa_portos("matriz_mapa_2", "510px"))),
          uiOutput("matriz_legenda")),
        panel("Comparação por produto", "Barras por versão e ano. Os volumes exibidos são as somas disponíveis no recorte.",
          selectInput("matriz_top", "Produtos no gráfico", c("12 maiores volumes" = "12", "20 maiores volumes" = "20", "Todos os produtos" = "todos"), width = "240px"),
          uiOutput("matriz_grafico")),
        tags$details(
          tags$summary("Baixar dados por região / localidade"),
          p(class = "matriz-nota", "O arquivo contém 2023, 2050 e variações para todo o recorte; a seleção de 95% afeta somente os mapas."),
          downloadButton("matriz_download_zonas", "Baixar resumo por zona")),
        tags$details(tags$summary("Produtos e informações da matriz"),
          panel("Resumo por produto", "Todas as versões disponíveis e todos os produtos do recorte.",
            downloadButton("matriz_download_produtos", "Baixar resumo por produto")),
          panel("Como os indicadores são calculados", "Demanda em toneladas, sem somar produção e atração entre si.",
            p(class = "matriz-nota", "Origem soma as toneladas que saem de cada zona; Destino soma as toneladas que chegam. Alternar a localização não duplica a demanda nem altera o total do mesmo recorte."),
            p(class = "matriz-nota", "Os valores de 2023 vêm de toneladas; os de 2050 vêm de ton_2050. Fatores de projeção e anos intermediários não entram nesta aba."),
            p(class = "matriz-nota", "Os volumes disponíveis incluem todos os valores informados. Se faltar 2050 em algum registro, a variação usa apenas os registros que têm 2023 e 2050; a cobertura fica identificada."),
            p(class = "matriz-nota", "Uma bolinha por Região Geográfica Imediata, no ponto interno da malha geobr/IBGE 2020. Os municípios do lado selecionado são somados depois dos filtros OD. Os pontos representam regiões, não estabelecimentos."),
            p(class = "matriz-nota", "A opção 95% seleciona os maiores volumes em cada mapa. O mínimo em toneladas atua apenas sobre as bolinhas por região e ano. Indicadores, barras e CSV mantêm 100% do recorte; os pares OD não são excluídos."),
            uiOutput("matriz_fontes_tabela")))
      ))
  )
}

(function () {
  "use strict";

  function norm(txt) {
    return (txt || "")
      .normalize("NFD")
      .replace(/[\u0300-\u036f]/g, "")
      .toLowerCase()
      .replace(/\s+/g, " ")
      .trim();
  }

  function findPanelByTitle(test) {
    var panels = Array.from(document.querySelectorAll('.panel-card'));
    return panels.find(function (panel) {
      var h = panel.querySelector('h3');
      return h && test(norm(h.textContent));
    }) || null;
  }

  function findDifferencePanel() {
    return findPanelByTitle(function (t) {
      return t.indexOf('diferenca percentual') >= 0 && t.indexOf('antaq') >= 0;
    });
  }

  function findRankingPanel(diffPanel) {
    var scope = diffPanel ? diffPanel.closest('.tab-pane') : document;
    var panels = Array.from(scope.querySelectorAll('.panel-card'));

    var p = panels.find(function (panel) {
      var h = panel.querySelector('h3');
      var t = h ? norm(h.textContent) : '';
      return t.indexOf('ranking') >= 0 && t.indexOf('complex') >= 0;
    });
    if (p) return p;

    // Na versão atual, o ranking principal da ANTAQ também pode aparecer com
    // o título "Complexos e movimentação observada".
    return panels.find(function (panel) {
      var h = panel.querySelector('h3');
      var t = h ? norm(h.textContent) : '';
      return t.indexOf('complexos e movimentacao observada') >= 0;
    }) || null;
  }

  function countCategories(plot) {
    try {
      var yaxis = plot && plot._fullLayout && plot._fullLayout.yaxis;
      if (yaxis) {
        if (Array.isArray(yaxis.ticktext) && yaxis.ticktext.length) return yaxis.ticktext.length;
        if (Array.isArray(yaxis.tickvals) && yaxis.tickvals.length) return yaxis.tickvals.length;
      }

      var labels = plot.querySelectorAll('.yaxislayer-above .ytick');
      if (labels && labels.length) return labels.length;

      var vals = [];
      (plot.data || []).forEach(function (tr) {
        (tr.y || []).forEach(function (v) {
          if (v !== null && v !== undefined && vals.indexOf(String(v)) < 0) vals.push(String(v));
        });
      });
      return vals.length || 1;
    } catch (e) {
      return 1;
    }
  }

  function countSeries(plot) {
    try {
      return Math.max(1, (plot.data || []).filter(function (tr) {
        return tr.visible !== 'legendonly';
      }).length);
    } catch (e) {
      return 1;
    }
  }

  function ajustarRotulosEscuros(plot) {
    if (!plot || !plot.data || !window.Plotly) return;

    // Força todos os rótulos para fora das barras.
    // Assim o número nunca fica “dentro da caixinha”.
    plot.data.forEach(function (tr, i) {
      window.Plotly.restyle(plot, {
        textposition: 'outside',
        cliponaxis: false,
        'textfont.color': '#111827',
        'textfont.size': 12
      }, [i]);
    });
  }

  function afastarRotulos(plot) {
    if (!plot) return;

    function aplicar() {
      // Plotly desenha os rótulos dentro de grupos .bartext.
      // O problema anterior era a âncora "middle": metade do texto ficava
      // para dentro e metade para fora da ponta da barra.
      var texts = plot.querySelectorAll('.bartext text');

      texts.forEach(function (el) {
        var txt = (el.textContent || '').trim();

        // Remove qualquer deslocamento anterior que nossa rotina tenha colocado.
        el.removeAttribute('dx');

        if (txt.charAt(0) === '+') {
          // Barra positiva: o texto COMEÇA depois da extremidade.
          el.setAttribute('text-anchor', 'start');
          el.setAttribute('dx', '10');
        } else if (txt.charAt(0) === '-') {
          // Barra negativa: o texto TERMINA antes da extremidade.
          el.setAttribute('text-anchor', 'end');
          el.setAttribute('dx', '-10');
        }

        el.style.fill = '#111827';
      });
    }

    // aplica logo após o render e também alguns ms depois,
    // pois ggplotly/Plotly pode terminar o posicionamento de forma assíncrona.
    aplicar();
    setTimeout(aplicar, 40);
    setTimeout(aplicar, 140);

    // Reaplica a cada redesenho do Plotly sem provocar novo redraw.
    if (!plot.__pnlRotuloAnchorLigado && typeof plot.on === 'function') {
      plot.__pnlRotuloAnchorLigado = true;
      plot.on('plotly_afterplot', function () {
        setTimeout(aplicar, 0);
      });
    }
  }

  function adjustPlot(diffPanel) {
    if (!diffPanel || !window.Plotly) return;
    var plot = diffPanel.querySelector('.js-plotly-plot');
    if (!plot || !plot.data || !plot._fullLayout) return;

    var nCat = countCategories(plot);
    var nSeries = countSeries(plot);

    // Espaço cresce conforme o número de complexos e cenários.
    // 4 cenários precisam de mais altura por complexo que 1 ou 2 cenários.
    var perCat = Math.max(62, Math.min(92, 25 + 16 * nSeries));
    var targetHeight = Math.max(540, Math.min(1800, 190 + nCat * perCat));

    diffPanel.style.overflow = 'visible';
    var output = diffPanel.querySelector('.shiny-plot-output, .plotly, .html-widget-output');
    if (output) {
      output.style.height = targetHeight + 'px';
      output.style.minHeight = targetHeight + 'px';
    }
    plot.style.height = targetHeight + 'px';
    plot.style.minHeight = targetHeight + 'px';

    ajustarRotulosEscuros(plot);

    var oldMargin = plot._fullLayout.margin || {};
    var update = {
      height: targetHeight,
      bargap: 0.30,
      bargroupgap: 0.10,
      'margin.l': Math.max(220, oldMargin.l || 0),
      'margin.r': Math.max(165, oldMargin.r || 0),
      'margin.t': Math.max(25, oldMargin.t || 0),
      'margin.b': Math.max(85, oldMargin.b || 0),
      'yaxis.automargin': true,
      'xaxis.automargin': true
    };

    window.Plotly.relayout(plot, update).then(function () {
      try { window.Plotly.Plots.resize(plot); } catch (e) {}
      afastarRotulos(plot);
    });

    // Garante o afastamento também após pequenos reflows.
    afastarRotulos(plot);
  }

  function moveAboveRanking(diffPanel) {
    if (!diffPanel) return;
    var ranking = findRankingPanel(diffPanel);
    if (!ranking || ranking === diffPanel) return;

    // Só move quando ambos estão no mesmo bloco principal.
    if (ranking.parentNode && ranking.parentNode === diffPanel.parentNode) {
      ranking.parentNode.insertBefore(diffPanel, ranking);
    }
  }

  var timer = null;
  function apply() {
    clearTimeout(timer);
    timer = setTimeout(function () {
      var diff = findDifferencePanel();
      if (!diff) return;
      moveAboveRanking(diff);
      adjustPlot(diff);
    }, 180);
  }

  document.addEventListener('DOMContentLoaded', apply);
  document.addEventListener('shiny:connected', apply);
  document.addEventListener('shiny:value', apply);
  document.addEventListener('shown.bs.tab', apply);
  window.addEventListener('resize', apply);

  // Shiny/Plotly atualizam o DOM de forma assíncrona; o observer garante
  // que a altura seja recalculada após filtros, produtos e cenários mudarem.
  var observer = new MutationObserver(apply);
  observer.observe(document.documentElement, { childList: true, subtree: true });
})();

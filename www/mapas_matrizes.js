(function () {
  const ids = new Set();
  let atualizando = false;
  function aplicar(ajuste, origem) {
    if (atualizando) return;
    atualizando = true;
    const tarefas = [];
    for (const id of ids) {
      const el = document.getElementById(id);
      if (el && el !== origem && el._fullLayout) tarefas.push(Plotly.relayout(el, ajuste));
    }
    Promise.allSettled(tarefas).finally(() => { atualizando = false; });
  }
  function voltarBrasil() {
    aplicar({'xaxis.range': [-75, -30], 'yaxis.range': [-35, 6],
      'xaxis.autorange': false, 'yaxis.autorange': false});
  }
  window.pnlVincularMapaMatrizes = function (el, tentativa = 0) {
    if (!el || !el.isConnected) return;
    if (!el.on) {
      if (tentativa < 30) requestAnimationFrame(() => window.pnlVincularMapaMatrizes(el, tentativa + 1));
      return;
    }
    ids.add(el.id);
    if (el._pnlMatrizRelayout && el.removeListener) el.removeListener('plotly_relayout', el._pnlMatrizRelayout);
    el._pnlMatrizRelayout = function (ev) {
      if (atualizando) return;
      if (ev['xaxis.autorange'] || ev['yaxis.autorange']) { voltarBrasil(); return; }
      const ajuste = {};
      for (const eixo of ['xaxis', 'yaxis']) {
        if (ev[eixo + '.range']) ajuste[eixo + '.range'] = ev[eixo + '.range'];
        else if (ev[eixo + '.range[0]'] !== undefined && ev[eixo + '.range[1]'] !== undefined)
          ajuste[eixo + '.range'] = [ev[eixo + '.range[0]'], ev[eixo + '.range[1]']];
      }
      if (Object.keys(ajuste).length) aplicar(ajuste, el);
    };
    el.on('plotly_relayout', el._pnlMatrizRelayout);
  };
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('pnlMatrizesBrasil', function (mensagem) { voltarBrasil(); });
  });
})();

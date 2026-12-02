(function () {
  const grupos = new Map();
  let emAtualizacao = false;
  window.pnlVincularMapa = function (el, grupo, tentativa = 0) {
    if (!el || !el.isConnected) return;
    if (!el.on) {
      if (tentativa < 30) requestAnimationFrame(() => window.pnlVincularMapa(el, grupo, tentativa + 1));
      return;
    }
    el.dataset.pnlGrupo = grupo;
    if (!grupos.has(grupo)) grupos.set(grupo, new Set());
    grupos.get(grupo).add(el.id);
    // Plotly recria os eventos ao atualizar filtros; registre novamente em cada renderização.
    if (el._pnlRelayout && el.removeListener) el.removeListener('plotly_relayout', el._pnlRelayout);
    el._pnlRelayout = function (ev) {
      if (emAtualizacao) return;
      if (ev['xaxis.autorange'] || ev['yaxis.autorange']) { voltarBrasil(el.dataset.pnlGrupo); return; }
      const ajuste = {};
      for (const eixo of ['xaxis', 'yaxis']) {
        if (ev[eixo + '.range']) ajuste[eixo + '.range'] = ev[eixo + '.range'];
        else if (ev[eixo + '.range[0]'] !== undefined && ev[eixo + '.range[1]'] !== undefined)
          ajuste[eixo + '.range'] = [ev[eixo + '.range[0]'], ev[eixo + '.range[1]']];
      }
      if (!Object.keys(ajuste).length) return;
      emAtualizacao = true;
      const tarefas = [];
      for (const id of (grupos.get(el.dataset.pnlGrupo) || [])) {
        const outro = document.getElementById(id);
        if (outro && outro !== el && outro._fullLayout) tarefas.push(Plotly.relayout(outro, ajuste));
      }
      Promise.allSettled(tarefas).finally(() => { emAtualizacao = false; });
    };
    el.on('plotly_relayout', el._pnlRelayout);
  };
  function voltarBrasil(grupo) {
    emAtualizacao = true;
    const tarefas = [];
    const ids = grupo ? (grupos.get(grupo) || []) : Array.from(grupos.values()).flatMap(s => Array.from(s));
    for (const id of ids) {
      const el = document.getElementById(id);
      if (el && el._fullLayout) tarefas.push(Plotly.relayout(el, {
        'xaxis.range': [-75, -33], 'yaxis.range': [-35, 6], 'xaxis.autorange': false, 'yaxis.autorange': false
      }));
    }
    Promise.allSettled(tarefas).finally(() => { emAtualizacao = false; });
  }
  window.pnlVoltarBrasil = voltarBrasil;
  $(document).on('shiny:connected', function () {
    // Shiny exige exatamente um argumento no manipulador; sem ele, a conexão
    // falha antes de enviar init ao R e todos os resultados ficam vazios.
    Shiny.addCustomMessageHandler('pnlMapasBrasil', function (mensagem) { voltarBrasil(); });
  });
})();

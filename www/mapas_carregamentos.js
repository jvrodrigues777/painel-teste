(function () {
  const ids = new Set();
  let atualizando = false;
  function aplicar(ajuste, origem) {
    if (atualizando) return;
    atualizando = true;
    const tarefas = [];
    for (const id of ids) {
      const el = document.getElementById(id);
      if (el && el !== origem && el._fullLayout)
        tarefas.push(Plotly.relayout(el, ajuste));
    }
    Promise.allSettled(tarefas).finally(() => { atualizando = false; });
  }
  window.pnlVoltarCarregamentos = function () {
    aplicar({ 'xaxis.range': [-76, -26], 'yaxis.range': [-38, 7],
      'xaxis.autorange': false, 'yaxis.autorange': false });
  };
  const esc = v => String(v == null ? '' : v).replace(/[&<>"']/g, c => ({
    '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'
  })[c]);
  const formato = new Intl.NumberFormat('pt-BR', { maximumFractionDigits: 2 });
  const numero = v => typeof v === 'number' && Number.isFinite(v) ? formato.format(v) : 'Sem dado';
  window.pnlMapaCarregamento = function (el, data, tentativa = 0) {
    if (!el || !el.isConnected) return;
    if (!el.on) {
      if (tentativa < 30) requestAnimationFrame(() => window.pnlMapaCarregamento(el, data, tentativa + 1));
      return;
    }
    ids.add(el.id);
    el._pnlCargaData = data;
    if (!el._pnlCargaTip) {
      const tip = document.createElement('div');
      tip.className = 'carregamento-hover';
      tip.style.display = 'none';
      document.body.appendChild(tip);
      el._pnlCargaTip = tip;
      el.addEventListener('mousemove', ev => { el._pnlCargaMouse = { x: ev.clientX, y: ev.clientY }; });
      el.addEventListener('mouseleave', () => { tip.style.display = 'none'; });
    }
    const tip = el._pnlCargaTip;
    tip.style.display = 'none';
    if (el.removeListener && el._pnlCargaEventos)
      for (const [evento, fn] of Object.entries(el._pnlCargaEventos)) el.removeListener(evento, fn);
    const eventos = {
      plotly_relayout: function (ev) {
        tip.style.display = 'none';
        if (atualizando) return;
        if (ev['xaxis.autorange'] || ev['yaxis.autorange']) { window.pnlVoltarCarregamentos(); return; }
        const ajuste = {};
        for (const eixo of ['xaxis', 'yaxis']) {
          if (ev[eixo + '.range']) ajuste[eixo + '.range'] = ev[eixo + '.range'];
          else if (ev[eixo + '.range[0]'] !== undefined && ev[eixo + '.range[1]'] !== undefined)
            ajuste[eixo + '.range'] = [ev[eixo + '.range[0]'], ev[eixo + '.range[1]']];
        }
        if (Object.keys(ajuste).length) aplicar(ajuste, el);
      },
      plotly_hover: function (ev) {
        const ponto = ev && ev.points && ev.points[0];
        const indice = ponto && Number(ponto.customdata);
        const contexto = el._pnlCargaData || {};
        const z = indice && contexto.colunas && contexto.colunas.length ?
          contexto.colunas.map(col => Array.isArray(col) ? col[indice - 1] : (indice === 1 ? col : undefined)) :
          (indice && contexto.detalhes && contexto.detalhes[indice - 1]);
        if (!z) { tip.style.display = 'none'; return; }
        tip.innerHTML = '<b>' + esc(z[0]) + '</b><br>' + esc(contexto.cenario) + ' · ' + esc(z[2]) +
          '<br>Carregamento: <b>' + numero(z[6]) + ' t</b>' +
          '<br>' + esc(contexto.referencia) + ': ' + numero(z[7]) + ' t' +
          '<br>Diferença: ' + numero(z[8]) + ' t · ' + (z[9] == null ? 'percentual indisponível' : numero(z[9]) + '%') +
          '<br>' + esc(z[10]) +
          '<br>LINK_TYPE: ' + esc(z[1]) + ' · GTYPE: ' + esc(z[11]) +
          '<br>Link ' + esc(z[3]) + ' · nós ' + esc(z[4]) + ' → ' + esc(z[5]) +
          (z[12] ? '<br><b>Empreendimento: ' + esc(z[12]) + '</b>' : '') +
          '<br><small>' + esc(contexto.contexto) + '</small>';
        tip.style.display = 'block';
        const r = el.getBoundingClientRect();
        const mouse = ev.event && Number.isFinite(ev.event.clientX) ? ev.event :
          { clientX: el._pnlCargaMouse ? el._pnlCargaMouse.x : r.left + r.width / 2,
            clientY: el._pnlCargaMouse ? el._pnlCargaMouse.y : r.top + r.height / 2 };
        tip.style.left = Math.max(8, Math.min(mouse.clientX + 15, window.innerWidth - tip.offsetWidth - 8)) + 'px';
        tip.style.top = Math.max(8, Math.min(mouse.clientY + 12, window.innerHeight - tip.offsetHeight - 8)) + 'px';
      },
      plotly_unhover: function () { tip.style.display = 'none'; }
    };
    el._pnlCargaEventos = eventos;
    for (const [evento, fn] of Object.entries(eventos)) el.on(evento, fn);
  };
  $(document).on('shiny:connected', function () {
    // Um argumento é obrigatório para o manipulador do Shiny.
    Shiny.addCustomMessageHandler('pnlCarregamentosBrasil', function (mensagem) {
      window.pnlVoltarCarregamentos();
    });
  });
})();

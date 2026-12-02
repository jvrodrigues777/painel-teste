(function () {
  window.pnlHoverFerrovias = function (el, textos) {
    if (!el || !el.isConnected || !el.on) return;
    // Um texto por trecho, referenciado por índice nas coordenadas. Evita repetir
    // nomes e valores em centenas de milhares de vértices do shapefile.
    el._pnlTextosFerro = textos || [];
    if (!el._pnlTooltipFerro) {
      const tip = document.createElement('div');
      tip.className = 'ferro-hover';
      tip.style.display = 'none';
      document.body.appendChild(tip);
      el._pnlTooltipFerro = tip;
      el.addEventListener('mousemove', function (ev) {
        el._pnlPointerFerro = { x: ev.clientX, y: ev.clientY };
      });
      el.addEventListener('mouseleave', function () { tip.style.display = 'none'; });
    }
    const tip = el._pnlTooltipFerro;
    tip.style.display = 'none';
    if (el.removeListener) {
      if (el._pnlHoverFerro) el.removeListener('plotly_hover', el._pnlHoverFerro);
      if (el._pnlUnhoverFerro) el.removeListener('plotly_unhover', el._pnlUnhoverFerro);
      if (el._pnlUnhoverFerro) el.removeListener('plotly_relayout', el._pnlUnhoverFerro);
    }
    el._pnlHoverFerro = function (ev) {
      const p = ev && ev.points && ev.points[0];
      const index = p && Number(p.customdata);
      const conteudo = index && el._pnlTextosFerro[index - 1];
      if (!conteudo) { tip.style.display = 'none'; return; }
      tip.innerHTML = conteudo; // O servidor escapa os nomes antes de gerar HTML.
      tip.style.display = 'block';
      const r = el.getBoundingClientRect();
      const mouse = ev.event && Number.isFinite(ev.event.clientX)
        ? { x: ev.event.clientX, y: ev.event.clientY }
        : (el._pnlPointerFerro || { x: r.left + r.width / 2, y: r.top + r.height / 2 });
      tip.style.left = Math.max(8, Math.min(mouse.x + 15, window.innerWidth - tip.offsetWidth - 8)) + 'px';
      tip.style.top = Math.max(8, Math.min(mouse.y + 12, window.innerHeight - tip.offsetHeight - 8)) + 'px';
    };
    el._pnlUnhoverFerro = function () { tip.style.display = 'none'; };
    el.on('plotly_hover', el._pnlHoverFerro);
    el.on('plotly_unhover', el._pnlUnhoverFerro);
    el.on('plotly_relayout', el._pnlUnhoverFerro);
  };
})();

(function () {
  var showTimer = null;
  var hideTimer = null;
  var active = {};
  var seen = {};
  var done = {};
  var lastPct = 0;

  function root() { return document.getElementById('pnl-global-loading'); }
  function line() { return document.querySelector('#pnl-global-loading .pnl-loading-line'); }
  function pct() { return document.querySelector('#pnl-global-loading .pnl-loading-percent'); }
  function status() { return document.querySelector('#pnl-global-loading .pnl-loading-status'); }

  function outputIdFromEvent(e) {
    var t = e.target;
    if (!t) return null;
    var id = t.id || null;
    if (!id && t.getAttribute) id = t.getAttribute('id');
    return id;
  }

  function update() {
    var ids = Object.keys(seen);
    var total = ids.length;
    var finished = ids.filter(function (id) { return done[id] === true; }).length;

    var value = total > 0 ? Math.round((finished / total) * 100) : 0;

    // Mantém leitura estável dentro do mesmo ciclo.
    if (value < lastPct) value = lastPct;
    if (value > 99 && Object.keys(active).length > 0) value = 99;
    lastPct = value;

    var bar = line();
    var txt = pct();
    if (bar) bar.style.width = value + '%';
    if (txt) txt.textContent = value + '%';
  }

  function reset() {
    active = {};
    seen = {};
    done = {};
    lastPct = 0;
    update();
  }

  $(document).on('shiny:busy', function () {
    clearTimeout(hideTimer);
    reset();

    showTimer = setTimeout(function () {
      var el = root();
      if (el) el.style.display = 'block';
      if (status()) status().textContent = 'Atualizando resultados';
    }, 180);
  });

  $(document).on('shiny:recalculating', function (e) {
    var id = outputIdFromEvent(e);
    if (!id) return;
    seen[id] = true;
    active[id] = true;
    done[id] = false;
    update();
  });

  $(document).on('shiny:recalculated shiny:value shiny:error', function (e) {
    var id = outputIdFromEvent(e);
    if (!id || !seen[id]) return;
    done[id] = true;
    delete active[id];
    update();
  });

  $(document).on('shiny:idle', function () {
    clearTimeout(showTimer);

    var el = root();
    var bar = line();
    var txt = pct();

    if (el && el.style.display !== 'none') {
      lastPct = 100;
      if (bar) bar.style.width = '100%';
      if (txt) txt.textContent = '100%';
      if (status()) status().textContent = 'Concluído';

      hideTimer = setTimeout(function () {
        if (el) el.style.display = 'none';
        reset();
      }, 420);
    } else {
      reset();
    }
  });
})();

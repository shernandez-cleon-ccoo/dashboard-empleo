// Pantalla de carga con avance real: cuenta los elementos visibles que el servidor está
// recalculando y los que ya han llegado. Al abrir la página, tarjeta a pantalla completa;
// en los cambios posteriores, una barra fina arriba y un contador discreto.
(function () {
  var pend = {}, nPend = 0, hechos = 0, inicial = true, conectado = false, fin = null, simulado = 0;
  function $id(i) { return document.getElementById(i); }
  function visible(el) { return el && el.offsetParent !== null && el.getClientRects().length > 0; }
  function crear() {
    if ($id('carga')) return;
    var d = document.createElement('div'); d.id = 'carga';
    d.innerHTML = '<div class="tarjeta" role="status" aria-live="polite">' +
      '<div class="marca"><img src="logo_ccoo.png" alt=""><b>Empleo y paro</b></div>' +
      '<div class="fila"><span class="paso">Conectando…</span><span class="pct">0 %</span></div>' +
      '<div class="pista"><div class="barra"></div></div>' +
      '<div class="nota">Afiliación (Seguridad Social) y paro registrado (SEPE)</div></div>';
    document.body.appendChild(d);
    var t = document.createElement('div'); t.id = 'carga-top'; t.innerHTML = '<div class="barra"></div>'; document.body.appendChild(t);
    var c = document.createElement('div'); c.id = 'carga-chip'; document.body.appendChild(c);
    // Hasta que el servidor responde, un avance lento y honesto (como mucho 15 %)
    var iv = setInterval(function () { if (conectado || !inicial) return clearInterval(iv); simulado = Math.min(15, simulado + 1); pintar(); }, 250);
  }
  function fraccion() { var tot = hechos + nPend; return tot ? hechos / tot : 0; }
  function pintar() {
    var c = $id('carga'); if (!c) return;
    if (inicial) {
      var p = conectado ? (nPend + hechos ? 20 + 80 * fraccion() : Math.max(simulado, 18)) : simulado;
      p = Math.round(p);
      c.querySelector('.barra').style.width = p + '%';
      c.querySelector('.pct').textContent = p + ' %';
      c.querySelector('.paso').textContent = !conectado ? 'Conectando…' :
        (nPend + hechos ? 'Preparando gráficos (' + hechos + ' de ' + (hechos + nPend) + ')' : 'Cargando datos…');
    } else {
      var top = $id('carga-top'), chip = $id('carga-chip');
      top.querySelector('.barra').style.width = Math.max(8, Math.round(100 * fraccion())) + '%';
      chip.textContent = 'Actualizando ' + hechos + ' de ' + (hechos + nPend);
    }
  }
  function terminar() {
    clearTimeout(fin);
    fin = setTimeout(function () {
      if (nPend) return;
      if (inicial) {
        var c = $id('carga'); c.querySelector('.barra').style.width = '100%'; c.querySelector('.pct').textContent = '100 %';
        setTimeout(function () { c.classList.add('fuera'); setTimeout(function () { c.style.display = 'none'; }, 400); }, 250);
        inicial = false;
      } else {
        $id('carga-top').querySelector('.barra').style.width = '100%';
        setTimeout(function () { $id('carga-top').classList.remove('activo'); $id('carga-chip').classList.remove('activo'); }, 300);
      }
      hechos = 0;
    }, 200);   // margen por si llega otra tanda encadenada
  }
  document.addEventListener('DOMContentLoaded', crear);
  $(document).on('shiny:connected', function () { conectado = true; pintar(); });
  $(document).on('shiny:recalculating', function (e) {
    var el = e.target; if (!el || !el.id || !$(el).hasClass('shiny-bound-output') || !visible(el)) return;
    if (!pend[el.id]) { pend[el.id] = true; nPend++; }
    clearTimeout(fin);
    if (!inicial) { $id('carga-top').classList.add('activo'); if (hechos + nPend > 2) $id('carga-chip').classList.add('activo'); }
    pintar();
  });
  $(document).on('shiny:value shiny:error', function (e) {
    var id = e.target && e.target.id; if (!id || !pend[id]) return;
    delete pend[id]; nPend--; hechos++; pintar();
    if (!nPend) terminar();
  });
  // Seguridad: si algo se queda colgado, la pantalla no bloquea más de 25 s
  setTimeout(function () { if (inicial) { nPend = 0; pend = {}; terminar(); } }, 25000);
  // Si al conectar no hay nada que recalcular (caché), se cierra igualmente
  $(document).on('shiny:idle', function () { if (conectado && !nPend) terminar(); });
})();

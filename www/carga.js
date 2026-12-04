// Pantalla de carga con avance real: cuenta los elementos visibles que el servidor está
// recalculando y los que ya han llegado. Al abrir la página, tarjeta a pantalla completa;
// en los cambios posteriores, una barra fina arriba y un contador discreto.
(function () {
  var mostrarT = null, periodicos = ['aviso_actualizacion', 'fecha_datos'];
  var pend = {}, nPend = 0, hechos = 0, servidos = 0, estimado = 0, inicial = true, conectado = false, fin = null, simulado = 0;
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
  // Los valores llegan todos juntos al final de cada tanda; mientras tanto, el servidor avisa
  // de cada gráfico que termina («servidos»), sin pasar de los que faltan
  function listos() { return hechos + Math.min(servidos, Math.max(nPend - 1, 0)); }
  // Total: lo que se está recalculando o, si es mayor, lo que se espera que haya que dibujar
  // (Shiny avisa de cada gráfico cuando empieza, no todos a la vez; sin la estimación la barra
  // estaría siempre casi llena)
  function total() { return Math.max(hechos + nPend, estimado); }
  function fraccion() { var tot = total(); return tot ? Math.min(listos() / tot, 0.99) : 0; }
  function visibles(soloVacios) {
    return $('.shiny-bound-output').filter(function () {
      if (!visible(this) || $(this).closest('#carga, .sidebar, .main-sidebar').length) return false;
      return !soloVacios || !this.innerHTML.trim() || !$(this).find('.main-svg, .small-box, p, span, div').length;
    }).length;
  }
  function pintar() {
    var c = $id('carga'); if (!c) return;
    if (inicial) {
      var p = conectado ? (nPend + hechos ? 20 + 80 * fraccion() : Math.max(simulado, 18)) : simulado;
      p = Math.round(p);
      c.querySelector('.barra').style.width = p + '%';
      c.querySelector('.pct').textContent = p + ' %';
      c.querySelector('.paso').textContent = !conectado ? 'Conectando…' :
        (nPend + hechos ? 'Preparando gráficos (' + listos() + ' de ' + total() + ')' : 'Cargando datos…');
    } else {
      var top = $id('carga-top'), chip = $id('carga-chip');
      top.querySelector('.barra').style.width = Math.max(8, Math.round(100 * fraccion())) + '%';
      chip.textContent = 'Actualizando ' + listos() + ' de ' + total();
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
        clearTimeout(mostrarT); mostrarT = null;
        $id('carga-top').querySelector('.barra').style.width = '100%';
        setTimeout(function () { $id('carga-top').classList.remove('activo'); $id('carga-chip').classList.remove('activo');
                                 $id('carga-top').querySelector('.barra').style.width = '0'; }, 300);
      }
      hechos = 0; servidos = 0; estimado = 0;
    }, 200);   // margen por si llega otra tanda encadenada
  }
  document.addEventListener('DOMContentLoaded', crear);
  // Cuántos elementos habrá que dibujar: al entrar, todos los visibles; al cambiar territorio,
  // mes, comparación…, también; al cambiar de pestaña, los que aún están vacíos
  var generales = ['territorio', 'periodo', 'comparacion', 'desglose', 'ventana', 'mismo_mes'];
  $(document).on('shiny:inputchanged', function (e) {
    if (!conectado) return;
    if (generales.indexOf(e.name) >= 0) estimado = Math.max(estimado, visibles(false));
    else if (/^(tabs|pestana|nav|navbar)/.test(e.name) || e.name === 'tabs')
      setTimeout(function () { estimado = Math.max(estimado, visibles(true)); pintar(); }, 120);
  });
  $(document).on('shiny:connected', function () {
    conectado = true; estimado = visibles(false); pintar();
    Shiny.addCustomMessageHandler('grafico_hecho', function (m) { if (nPend) { servidos++; pintar(); } });
  });
  $(document).on('shiny:recalculating', function (e) {
    var el = e.target; if (!el || !el.id || !$(el).hasClass('shiny-bound-output') || !visible(el)) return;
    if ($(el).closest('.sidebar, .main-sidebar').length) return;   // textos fijos del menú lateral
    if (periodicos.indexOf(el.id) >= 0) return;                   // avisos que se revisan solos cada pocos segundos
    if (inicial) estimado = Math.max(estimado, visibles(false));
    if (!pend[el.id]) { pend[el.id] = true; nPend++; }
    clearTimeout(fin);
    // La barra de arriba solo aparece si la espera se nota (más de 0,4 s): así no parpadea
    if (!inicial && !mostrarT) mostrarT = setTimeout(function () {
      if (nPend) { $id('carga-top').classList.add('activo'); if (total() > 2) $id('carga-chip').classList.add('activo'); }
    }, 400);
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

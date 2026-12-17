// WaveST - live progress panel. Messages come from R (session$sendCustomMessage("wst_progress", ...))
// while the models are being fitted; the clocks below keep ticking in the browser even when R is busy.
(function () {
  var t0 = null, curStart = null, timer = null, last = null, nDone = 0, nFail = 0, nFits = 0, hideTimer = null;
  // time-based estimate: WaveSARIMA fits and single networks take very different times, so each is timed separately
  var est = null, curModel = null, netStart = null, netsThisFit = 0;
  function resetEst(m) {
    var mods = [].concat(m.models), per = m.n_settings * m.n_targets;
    est = { totSar: mods.indexOf('WaveSARIMA') > -1 ? per : 0, totNet: mods.indexOf('WaveSNN') > -1 ? per * m.n_net : 0,
            doneSar: 0, sarTime: 0, doneNet: 0, netTime: 0 };
  }
  function remaining() {           // seconds still to go, or null while there is nothing to base it on
    if (!est) return null;
    var rs = est.totSar - est.doneSar, rn = est.totNet - est.doneNet;
    var aS = est.doneSar ? est.sarTime / est.doneSar : null, aN = est.doneNet ? est.netTime / est.doneNet : null;
    if (rs > 0 && aS === null) return null;                       // wait for the first ARIMA fit
    if (rn > 0 && aN === null) { if (aS === null) return null; aN = aS / 10; }   // rough guess until a network finishes
    var r = (rs > 0 ? rs * aS : 0) + (rn > 0 ? rn * aN : 0);
    if (curStart && curModel === 'WaveSARIMA' && rs > 0) r -= Math.min((Date.now() - curStart) / 1000, aS * 0.95);
    if (netStart && curModel === 'WaveSNN' && rn > 0) r -= Math.min((Date.now() - netStart) / 1000, aN * 0.95);
    return Math.max(0, r);
  }
  function el(id) { return document.getElementById(id); }
  function fmt(s) {
    s = Math.max(0, Math.round(s)); var h = Math.floor(s / 3600), m = Math.floor((s % 3600) / 60), r = s % 60;
    return (h ? h + ':' : '') + (m < 10 ? '0' : '') + m + ':' + (r < 10 ? '0' : '') + r;
  }
  function esc(x) { return String(x == null ? '' : x).replace(/[&<>"]/g, function (c) { return {'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;'}[c]; }); }
  function num(x, d) { var v = Number(x); return isFinite(v) ? v.toLocaleString(undefined, {maximumFractionDigits: d, minimumFractionDigits: d}) : '-'; }
  function tick() {
    if (!t0) return;
    var e = (Date.now() - t0) / 1000;
    el('wp-elapsed').textContent = fmt(e);
    if (curStart) el('wp-cur-time').textContent = fmt((Date.now() - curStart) / 1000);
    var r = remaining();
    if (r === null) { el('wp-eta').textContent = 'estimating ...'; }
    else {
      el('wp-eta').textContent = '~' + fmt(r);
      var p = Math.min(99, Math.max(1, Math.round(100 * e / (e + r))));
      el('wp-fill').style.width = p + '%'; el('wp-pct').textContent = p + '%';
    }
  }
  function bar(m) {
    if (!m || !m.total_units) return;
    var p = Math.min(100, Math.round(100 * m.units / m.total_units));
    el('wp-fill').style.width = p + '%'; el('wp-pct').textContent = p + '%';
  }
  function log(html, cls) {
    var d = document.createElement('div'); d.className = 'wp-line ' + (cls || '');
    d.innerHTML = '<span class="wp-t">' + fmt((Date.now() - t0) / 1000) + '</span>' + html;
    var L = el('wp-log'); L.insertBefore(d, L.firstChild);
    while (L.childNodes.length > 200) L.removeChild(L.lastChild);
  }
  function counts() { el('wp-done').textContent = nDone + ' / ' + nFits; el('wp-fail').textContent = nFail; }

  function handle(m) {
    var o = el('wst-progress'); if (!o) return;
    if (m.type === 'start') {
      clearTimeout(hideTimer); t0 = Date.now(); curStart = Date.now(); nDone = 0; nFail = 0; nFits = m.n_steps; last = m;
      el('wp-log').innerHTML = ''; el('wp-title').textContent = 'Running WaveST'; resetEst(m); curModel = null; netStart = null;
      o.classList.remove('wp-finished', 'wp-error'); o.style.display = 'flex'; el('wp-close').style.display = 'none';
      el('wp-now-main').textContent = 'Starting ...'; el('wp-now-sub').textContent = ''; el('wp-net').textContent = '';
      el('wp-eta').textContent = 'estimating ...'; bar(m); counts();
      var mods = [].concat(m.models).join(' + ');
      log('Started: <b>' + esc(mods) + '</b> | ' + m.n_settings + ' Lag / filter / level setting(s) x ' + m.n_targets + ' location(s) = <b>' +
          m.n_steps + '</b> model fit(s)' + ([].concat(m.models).indexOf('WaveSNN') > -1 ? ' | ' + m.n_net + ' network(s) per WaveSNN fit' : ''), 'info');
      clearInterval(timer); timer = setInterval(tick, 500); tick(); return;
    }
    if (!t0) return;
    last = m; if (remaining() === null) bar(m);
    if (m.type === 'features') {
      el('wp-now-main').textContent = 'Building spatial lags and wavelet features';
      el('wp-now-sub').textContent = 'Setting ' + m.i + ' of ' + m.n + ': ' + m.setting; el('wp-net').textContent = '';
      log('Features for <b>' + esc(m.setting) + '</b> (setting ' + m.i + ' of ' + m.n + ')', 'info');
    } else if (m.type === 'fit') {
      curStart = Date.now(); curModel = m.model; netStart = null; netsThisFit = 0;
      el('wp-now-main').textContent = 'Fit ' + m.step + ' of ' + m.n_steps + ': ' + m.model + ' for ' + m.target;
      el('wp-now-sub').textContent = m.setting + ' | ' + m.features + ' input features' +
        (m.model === 'WaveSARIMA' ? ' | auto.arima is searching ARIMA orders ...' : '');
      el('wp-net').textContent = '';
    } else if (m.type === 'net') {
      if (m.phase === 'done' && netStart) { est.doneNet++; netsThisFit++; est.netTime += (Date.now() - netStart) / 1000; netStart = null; }
      if (m.phase === 'start') {
        netStart = Date.now();
        el('wp-net').innerHTML = '<i class="fa fa-circle-nodes"></i> Network ' + m.j + ' of ' + m.n + ': hidden ' + esc(m.hidden) + ', ' +
          esc(m.algo) + ', threshold ' + m.thr + ', stepmax ' + Number(m.stepmax).toLocaleString();
      }
    } else if (m.type === 'result') {
      if (m.model === 'WaveSARIMA') { est.doneSar++; est.sarTime += Number(m.secs) || 0; }
      if (m.model === 'Features') {                    // a whole setting was skipped: fewer fits remain
        if (est.totSar) est.totSar -= m.n_targets; if (est.totNet) est.totNet -= m.n_targets * m.n_net;
      }
      if (m.model === 'WaveSNN' && netsThisFit < m.n_net) est.totNet -= (m.n_net - netsThisFit);
      curModel = null; netStart = null;
      if (m.ok) {
        nDone++;
        log('<span class="wp-ok">&#10003;</span> <b>' + esc(m.model) + '</b> | ' + esc(m.target) + ' | ' + esc(m.setting) +
            ' &rarr; test RMSE <b>' + num(m.rmse, 3) + '</b>, R&sup2; ' + num(m.r2, 3) + ' <span class="wp-muted">(' + esc(m.detail) + ', ' + num(m.secs, 1) + ' s)</span>', 'ok');
      } else {
        nFail++;
        log('<span class="wp-bad">&#10007;</span> <b>' + esc(m.model) + '</b> | ' + esc(m.target) + ' | ' + esc(m.setting) +
            ' &rarr; <span class="wp-bad">failed</span> <span class="wp-muted">' + esc(m.msg) + '</span>', 'bad');
      }
      counts();
    } else if (m.type === 'finish') {
      clearInterval(timer); tick(); curStart = null;
      el('wp-fill').style.width = '100%'; el('wp-pct').textContent = '100%'; el('wp-eta').textContent = '00:00';
      if (m.ok) {
        o.classList.add('wp-finished');
        el('wp-title').textContent = 'Finished in ' + fmt(m.secs);
        el('wp-now-main').textContent = nDone + ' model fit(s) completed' + (nFail ? ', ' + nFail + ' failed (see Error log)' : '') + '.';
        el('wp-now-sub').textContent = 'Opening the results ...'; el('wp-net').textContent = '';
        log('<b>Finished.</b> Best settings selected for every location and model.', 'info');
        hideTimer = setTimeout(function () { o.style.display = 'none'; }, 2500);
      } else {
        o.classList.add('wp-error');
        el('wp-title').textContent = 'Run stopped';
        el('wp-now-main').textContent = m.msg || 'No model could be fitted.';
        el('wp-now-sub').textContent = 'Check the settings and the Error log.'; el('wp-net').textContent = '';
      }
      el('wp-close').style.display = 'inline-block';
    }
  }
  function init() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) { setTimeout(init, 100); return; }
    Shiny.addCustomMessageHandler('wst_progress', handle);
    var c = el('wp-close'); if (c) c.addEventListener('click', function () { el('wst-progress').style.display = 'none'; });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})();

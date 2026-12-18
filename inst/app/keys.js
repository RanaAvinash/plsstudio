// Keyboard shortcuts and the theme picker (the choice is kept in the browser)
window.plKeys = (function () {
  function typing(e) {
    var t = (e.target && e.target.tagName || '').toLowerCase();
    return t === 'input' || t === 'textarea' || t === 'select' || (e.target && e.target.isContentEditable);
  }
  function tab(v) { var a = document.querySelector('a[data-value="' + v + '"]'); if (a) a.click(); }
  function click(id) { var b = document.getElementById(id); if (b) b.click(); }
  function modelVisible() { var w = document.getElementById('model-diagram_wrap'); return w && w.offsetParent !== null; }
  function help() { if (window.Shiny) Shiny.setInputValue('show_keys', Date.now(), {priority: 'event'}); }
  document.addEventListener('keydown', function (e) {
    var mod = e.ctrlKey || e.metaKey;
    if (e.altKey && !mod && /^Digit[1-4]$/.test(e.code)) {
      tab(['data', 'model', 'run', 'results'][+e.code.slice(5) - 1]); e.preventDefault(); return;
    }
    if (mod && e.key === 'Enter') { click('run-run'); e.preventDefault(); return; }
    if (document.querySelector('.modal.show')) return;
    if (typing(e)) return;
    if (mod && !e.shiftKey && (e.key === 'z' || e.key === 'Z') && modelVisible()) { click('model-undo'); e.preventDefault(); return; }
    if (mod && ((e.shiftKey && (e.key === 'z' || e.key === 'Z')) || e.key === 'y' || e.key === 'Y') && modelVisible()) {
      click('model-redo'); e.preventDefault(); return;
    }
    if (mod || e.altKey) return;
    if (e.key === '?') { help(); e.preventDefault(); return; }
    if (!modelVisible()) return;
    if (e.key === 'p' || e.key === 'P') { plEditor.toggleConnect('model-diagram'); e.preventDefault(); }
    else if (e.key === 'n' || e.key === 'N') { plEditor.addNote('model-diagram', 'model-add_note'); e.preventDefault(); }
    else if (e.key === 'f' || e.key === 'F') { plEditor.fit('model-diagram'); e.preventDefault(); }
    else if (e.key.indexOf('Arrow') === 0) {
      var s = e.shiftKey ? 50 : 10;
      var d = {ArrowLeft: [-s, 0], ArrowRight: [s, 0], ArrowUp: [0, -s], ArrowDown: [0, s]}[e.key];
      if (d && plEditor.nudge('model-diagram', 'model-moved', d[0], d[1])) e.preventDefault();
    }
  });
  // theme
  function applyTheme(v) {
    document.body.classList.toggle('pl-dark', v === 'dark');
    ['light', 'dark', 'colorblind'].forEach(function (t) { document.body.classList.toggle('pl-theme-' + t, v === t); });
    try { localStorage.setItem('plsstudio-theme', v); } catch (err) {}
  }
  document.addEventListener('DOMContentLoaded', function () {
    var sel = document.getElementById('theme'); if (!sel) return;
    var saved = null; try { saved = localStorage.getItem('plsstudio-theme'); } catch (err) {}
    if (saved && sel.querySelector('option[value="' + saved + '"]')) sel.value = saved;
    applyTheme(sel.value);
    sel.addEventListener('change', function () { applyTheme(sel.value); if (window.Shiny) Shiny.setInputValue('theme', sel.value); });
  });
  document.addEventListener('shiny:connected', function () {
    var sel = document.getElementById('theme'); if (sel) Shiny.setInputValue('theme', sel.value);
  });
  return {help: help};
})();

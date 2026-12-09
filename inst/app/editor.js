// Model editor: drag indicators onto the canvas, draw paths, move constructs
// together with their indicators, delete with the Delete key.
window.plEditor = (function () {
  var connect = {};   // widget id -> {on: bool, from: node id}
  var drag = {};      // widget id -> {constructs: {id: {x, y}}, items: {id: {x, y, owner}}}

  function net(id) {
    var el = document.getElementById('graph' + id);
    return el ? el.chart : null;
  }
  function send(name, value) {
    value.t = Date.now();
    Shiny.setInputValue(name, value, {priority: 'event'});
  }
  function isConstruct(nid) { return typeof nid === 'string' && nid.indexOf('i:') !== 0 && nid.indexOf('n:') !== 0; }
  function movable(nid) { return typeof nid === 'string' && nid.indexOf('i:') !== 0; }   // constructs and notes

  // ---- connect mode -------------------------------------------------------
  function setConnect(id, on) {
    connect[id] = {on: on, from: null};
    var b = document.getElementById(id + '_connect');
    if (b) b.classList.toggle('active', on);
    var hint = document.getElementById(id + '_hint');
    if (hint) hint.textContent = on ? 'Click the construct a path starts from, then the construct it points to. Press Esc to stop.' :
      'Drag indicators onto the canvas to create a construct, or onto a construct to add them. Double-click a construct to edit it.';
    var n = net(id); if (n && !on) n.unselectAll();
  }
  function toggleConnect(id) { setConnect(id, !(connect[id] && connect[id].on)); }
  function click(id, inputName, params) {
    var c = connect[id];
    if (!c || !c.on) return;
    var nid = params.nodes.length ? params.nodes[0] : null;
    if (!isConstruct(nid)) { c.from = null; return; }
    if (c.from === null) { c.from = nid; return; }
    if (c.from !== nid) send(inputName, {from: c.from, to: nid});
    c.from = null;
    var n = net(id); if (n) n.unselectAll();
  }

  // ---- delete -------------------------------------------------------------
  function remove(id, inputName) {
    var n = net(id); if (!n) return;
    var s = n.getSelection();
    if (!s.nodes.length && !s.edges.length) return;
    send(inputName, {nodes: s.nodes, edges: s.nodes.length ? [] : s.edges});
  }

  // ---- move constructs with their indicators ------------------------------
  function dragStart(id, params) {
    var n = net(id); if (!n) return;
    var cs = params.nodes.filter(movable);
    var d = {constructs: {}, items: {}};
    if (cs.length) {
      var pos = n.getPositions(cs);
      cs.forEach(function (c) { d.constructs[c] = pos[c]; });
      var items = n.body.data.nodes.get({filter: function (x) { return cs.indexOf(x.owner) >= 0 && !movable(x.id); }});
      var ip = n.getPositions(items.map(function (x) { return x.id; }));
      items.forEach(function (x) { d.items[x.id] = {x: ip[x.id].x, y: ip[x.id].y, owner: x.owner}; });
    }
    drag[id] = d;
  }
  function dragging(id) {
    var n = net(id), d = drag[id]; if (!n || !d) return;
    var cs = Object.keys(d.constructs); if (!cs.length) return;
    var now = n.getPositions(cs);
    Object.keys(d.items).forEach(function (iid) {
      var it = d.items[iid], s = d.constructs[it.owner], c = now[it.owner];
      if (s && c) n.moveNode(iid, it.x + c.x - s.x, it.y + c.y - s.y);
    });
  }
  function dragEnd(id, inputName, params) {
    var n = net(id), d = drag[id]; drag[id] = null;
    if (!n || !d) return;
    var cs = Object.keys(d.constructs); if (!cs.length) return;
    var pos = n.getPositions(cs), out = {};
    cs.forEach(function (c) { out[c] = {x: Math.round(pos[c].x), y: Math.round(pos[c].y)}; });
    send(inputName, {positions: out});
  }

  // ---- drag indicators from the list onto the canvas ----------------------
  function chipClick(ev, el) {
    var list = el.parentNode, chips = Array.prototype.slice.call(list.querySelectorAll('.pl-chip'));
    if (ev.shiftKey && list._last) {
      var a = chips.indexOf(list._last), b = chips.indexOf(el);
      chips.slice(Math.min(a, b), Math.max(a, b) + 1).forEach(function (c) { c.classList.add('selected'); });
    } else if (ev.ctrlKey || ev.metaKey) {
      el.classList.toggle('selected');
    } else {
      var was = el.classList.contains('selected');
      chips.forEach(function (c) { c.classList.remove('selected'); });
      if (!was) el.classList.add('selected');
    }
    list._last = el;
  }
  function chipDrag(ev, el) {
    var list = el.parentNode;
    if (!el.classList.contains('selected')) {
      list.querySelectorAll('.pl-chip').forEach(function (c) { c.classList.remove('selected'); });
      el.classList.add('selected');
    }
    var items = Array.prototype.map.call(list.querySelectorAll('.pl-chip.selected'), function (c) { return c.dataset.ind; });
    ev.dataTransfer.setData('text/plain', JSON.stringify(items));
    ev.dataTransfer.effectAllowed = 'copy';
  }
  function over(ev) { ev.preventDefault(); ev.dataTransfer.dropEffect = 'copy'; }
  function drop(ev, id, inputName) {
    ev.preventDefault();
    var items; try { items = JSON.parse(ev.dataTransfer.getData('text/plain')); } catch (e) { return; }
    if (!items || !items.length) return;
    var n = net(id); if (!n) return;
    var canvas = document.getElementById('graph' + id);
    var r = canvas.getBoundingClientRect();
    var dom = {x: ev.clientX - r.left, y: ev.clientY - r.top};
    var p = n.DOMtoCanvas(dom);
    var hit = n.getNodeAt(dom);
    send(inputName, {indicators: items, x: Math.round(p.x), y: Math.round(p.y), node: isConstruct(hit) ? hit : null});
  }

  // ---- keyboard ----------------------------------------------------------
  function key(ev, id, delName) {
    var tag = (ev.target && ev.target.tagName || '').toLowerCase();
    if (tag === 'input' || tag === 'textarea' || tag === 'select' || ev.target.isContentEditable) return;
    var tab = document.getElementById(id + '_wrap');
    if (!tab || tab.offsetParent === null) return;   // the editor is not visible
    if (ev.key === 'Escape') setConnect(id, false);
    if (ev.key === 'Delete' || ev.key === 'Backspace') { remove(id, delName); ev.preventDefault(); }
  }
  // ---- moving the selection with the keyboard ------------------------------
  function nudge(id, inputName, dx, dy) {
    var n = net(id); if (!n) return false;
    var sel = n.getSelectedNodes().filter(movable);
    if (!sel.length) return false;
    var all = n.body.data.nodes.get({filter: function (x) { return sel.indexOf(x.id) >= 0 || sel.indexOf(x.owner) >= 0; }});
    var pos = n.getPositions(all.map(function (x) { return x.id; })), out = {};
    all.forEach(function (x) { n.moveNode(x.id, pos[x.id].x + dx, pos[x.id].y + dy); });
    sel.forEach(function (c) { out[c] = {x: Math.round(pos[c].x + dx), y: Math.round(pos[c].y + dy)}; });
    send(inputName, {positions: out});
    return true;
  }

  // ---- notes and export ---------------------------------------------------
  function addNote(id, inputName) {
    var n = net(id); if (!n) return;
    var c = n.getViewPosition();
    send(inputName, {x: Math.round(c.x + 40 * (Math.random() - 0.5)), y: Math.round(c.y + 40 * (Math.random() - 0.5))});
  }
  function png(id, name) {
    var el = document.getElementById('graph' + id); if (!el) return;
    var src = el.querySelector('canvas'); if (!src) return;
    var c = document.createElement('canvas'); c.width = src.width; c.height = src.height;
    var ctx = c.getContext('2d'); ctx.fillStyle = '#ffffff'; ctx.fillRect(0, 0, c.width, c.height); ctx.drawImage(src, 0, 0);
    var a = document.createElement('a'); a.href = c.toDataURL('image/png'); a.download = (name || 'model') + '.png';
    document.body.appendChild(a); a.click(); a.remove();
  }
  function fit(id) { var n = net(id); if (n) n.fit({animation: true}); }

  return {toggleConnect: toggleConnect, click: click, remove: remove, dragStart: dragStart, dragging: dragging,
          dragEnd: dragEnd, chipClick: chipClick, chipDrag: chipDrag, over: over, drop: drop, key: key, fit: fit, addNote: addNote, png: png, nudge: nudge};
})();

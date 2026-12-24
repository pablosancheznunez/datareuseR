// The field of datasets, charts with values on hover, and small helpers.
(function () {
  "use strict";
  var NS = "http://www.w3.org/2000/svg", chart = null;
  function el(tag, at, parent, text) {
    var e = document.createElementNS(NS, tag);
    for (var k in at) e.setAttribute(k, at[k]);
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }
  function html(tag, cls, parent, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }

  function fmt(v, lang) {
    if (v === null || v === undefined || isNaN(v)) return "";
    var a = Math.abs(v), d = a >= 1000 ? 0 : a >= 100 ? 1 : a >= 1 ? 2 : 4;
    return new Intl.NumberFormat(lang, { maximumFractionDigits: d, useGrouping: a >= 10000 || lang === "en" }).format(v);
  }
  function ticks(lo, hi, n) {
    if (hi <= lo) hi = lo + 1;
    var raw = (hi - lo) / n, p = Math.pow(10, Math.floor(Math.log10(raw))), m = raw / p;
    var s = (m < 1.5 ? 1 : m < 3.5 ? 2 : m < 7.5 ? 5 : 10) * p, out = [];
    for (var v = Math.ceil(lo / s - 1e-9) * s; v <= hi + s * 1e-9; v += s) out.push(Math.abs(v) < s * 1e-9 ? 0 : v);
    return out;
  }
  function short(s, n) { s = String(s); return s.length > n ? s.slice(0, n - 1) + "\u2026" : s; }

  function draw() {
    var box = document.getElementById("stage");
    if (!box) return;
    box.textContent = "";
    if (!chart || !(chart.type || chart.error)) return;
    var c = chart, L = c.lang, W = Math.max(box.clientWidth, 280), H = 420;
    if (c.error) { html("p", "soft", box, c.error); return; }
    var groups = c.groups || [], k = c.look;
    if (k) {
      // The screen shows the style that will be saved.
      k.pal.forEach(function (v, i) { box.style.setProperty("--c" + (i + 1), v); });
      [["--text", k.ink], ["--soft", k.ink2], ["--line", k.grid], ["--panel", k.bg]].forEach(function (v) { box.style.setProperty(v[0], v[1]); });
      box.style.background = k.bg; box.style.color = k.ink; box.style.padding = k.bg === "white" ? "" : "18px";
    }
    html("h3", "", box, c.title || (c.type === "histogram" ? c.xlab : c.ylab + (c.type === "map" ? "" : ", " + c.xlab)));
    if (groups.length > 1) {
      var lg = html("div", "legend", box);
      groups.forEach(function (g, i) { html("span", "", lg, g).style.setProperty("--k", "var(--c" + (i + 1) + ")"); });
    }
    if (c.type === "bar") H = Math.max(160, c.label.length * 36 + 16);
    var svg = el("svg", { viewBox: "0 0 " + W + " " + H, height: H, role: "img", "aria-label": c.alt || "" }, box);
    var tip = html("div", "tip", box);
    tip.hidden = true;
    function show(x, y, rows) {
      tip.textContent = "";
      rows.forEach(function (r) {
        var d = html("div", r.k ? "" : "plain", tip);
        if (r.k) d.style.setProperty("--k", r.k);
        d.appendChild(document.createTextNode(r.t ? r.t + " " : ""));
        if (r.v !== undefined) html("b", "", d, r.v);
      });
      tip.hidden = false;
      var off = svg.getBoundingClientRect().top - box.getBoundingClientRect().top;
      tip.style.left = Math.max(0, x + 14 + tip.offsetWidth > W ? x - tip.offsetWidth - 14 : x + 14) + "px";
      tip.style.top = Math.max(0, y + off - tip.offsetHeight / 2) + "px";
    }
    svg.addEventListener("pointerleave", function () { tip.hidden = true; svg.querySelectorAll(".cross,.ring").forEach(function (e) { e.remove(); }); });
    function at(ev) { var r = svg.getBoundingClientRect(); return [(ev.clientX - r.left) * W / r.width, (ev.clientY - r.top) * H / r.height]; }

    if (c.type === "bar") {
      var lw = Math.min(W * 0.38, Math.max.apply(null, c.label.map(function (s) { return short(s, 34).length * 7.4; })) + 14);
      var lo = Math.min(0, Math.min.apply(null, c.value)), hi = Math.max(0, Math.max.apply(null, c.value)), rw = W - lw - 78;
      if (hi === lo) hi = 1;
      var X = function (v) { return lw + (v - lo) / (hi - lo) * rw; };
      c.label.forEach(function (s, i) {
        var y = 8 + i * 36, a = X(Math.min(0, c.value[i])), b = X(Math.max(0, c.value[i]));
        el("text", { x: lw - 10, y: y + 19, "text-anchor": "end", "class": "val" }, svg, short(s, Math.floor((lw - 14) / 7.4)));
        el("rect", { x: a, y: y + 3, width: Math.max(1, b - a), height: 22, fill: "var(--c1)" }, svg);
        el("text", { x: b + 7, y: y + 19, "class": "val" }, svg, fmt(c.value[i], L));
        el("rect", { x: 0, y: y - 4, width: W, height: 36, fill: "transparent" }, svg)
          .addEventListener("pointermove", function (ev) { show(at(ev)[0], y + 14, [{ t: s }, { t: c.ylab, v: fmt(c.value[i], L) }, { t: c.rowslab, v: fmt(c.rows[i], L) }]); });
      });
      return;
    }

    var m = { l: 62, r: 18, t: 14, b: 44 }, iw = W - m.l - m.r, ih = H - m.t - m.b, xs, ys, i;
    if (c.type === "line") {
      var vals = c.value.filter(function (v) { return v !== null; }), a = Math.min.apply(null, vals), z = Math.max.apply(null, vals);
      ys = a >= 0 && a < 0.6 * z ? [0, z] : [a - Math.max(z - a, Math.abs(a) * 0.05) * 0.08, z + Math.max(z - a, Math.abs(z) * 0.05) * 0.08];
      xs = [Math.min.apply(null, c.x), Math.max.apply(null, c.x)];
    } else if (c.type === "histogram") {
      ys = [0, Math.max.apply(null, c.value)]; xs = [c.from[0], c.to[c.to.length - 1]];
    } else {
      var pad = function (v) { var p = Math.min.apply(null, v), q = Math.max.apply(null, v), e = Math.max((q - p) * 0.04, 1e-6); return [p - e, q + e]; };
      xs = pad(c.x); ys = pad(c.value);
      if (c.type === "map") {
        var geo = xs[0] >= -181 && xs[1] <= 181 && ys[0] >= -91 && ys[1] <= 91;
        var k = geo ? Math.cos((ys[0] + ys[1]) / 2 * Math.PI / 180) : 1, sx = (xs[1] - xs[0]) * k / iw, sy = (ys[1] - ys[0]) / ih, mid;
        if (sx > sy) { mid = (ys[0] + ys[1]) / 2; ys = [mid - sx * ih / 2, mid + sx * ih / 2]; }
        else { mid = (xs[0] + xs[1]) / 2; xs = [mid - sy * iw / k / 2, mid + sy * iw / k / 2]; }
      }
    }
    if (ys[1] === ys[0]) ys[1] = ys[0] + 1;
    ys[1] += c.type === "line" || c.type === "histogram" ? (ys[1] - ys[0]) * 0.05 : 0;
    var PX = function (v) { return m.l + (xs[1] === xs[0] ? 0.5 : (v - xs[0]) / (xs[1] - xs[0])) * iw; };
    var PY = function (v) { return m.t + ih - (v - ys[0]) / (ys[1] - ys[0]) * ih; };
    ticks(ys[0], ys[1], 5).forEach(function (v) {
      el("line", { x1: m.l, x2: W - m.r, y1: PY(v), y2: PY(v), "class": "grid" }, svg);
      el("text", { x: m.l - 9, y: PY(v) + 5, "text-anchor": "end" }, svg, fmt(v, L));
    });
    if (c.type === "line") {
      var u = [], seen = {};
      c.x.forEach(function (v, j) { if (!seen[v]) { seen[v] = 1; u.push([v, c.period[j]]); } });
      u.sort(function (p, q) { return p[0] - q[0]; });
      var step = Math.max(1, Math.ceil(u.length / (iw / 64)));
      for (i = u.length - 1; i >= 0; i -= step) el("text", { x: PX(u[i][0]), y: H - 20, "text-anchor": "middle" }, svg, u[i][1]);
      var one = groups.length < 2;
      (one ? [null] : groups).forEach(function (g, gi) {
        var d = "", pen = false, col = "var(--c" + (gi + 1) + ")", pts = [];
        c.x.forEach(function (v, j) {
          if (!one && c.group[j] !== g) return;
          if (c.value[j] === null) { pen = false; return; }
          d += (pen ? "L" : "M") + PX(v) + " " + PY(c.value[j]); pen = true; pts.push(j);
        });
        el("path", { d: d, fill: "none", stroke: col, "stroke-width": 2.5, "stroke-linejoin": "round" }, svg);
        if (pts.length <= 30) pts.forEach(function (j) { el("circle", { cx: PX(c.x[j]), cy: PY(c.value[j]), r: 4, fill: col, stroke: "var(--panel)", "stroke-width": 2 }, svg); });
      });
      svg.addEventListener("pointermove", function (ev) {
        var p = at(ev), best = u[0];
        u.forEach(function (q) { if (Math.abs(PX(q[0]) - p[0]) < Math.abs(PX(best[0]) - p[0])) best = q; });
        svg.querySelectorAll(".cross").forEach(function (e) { e.remove(); });
        el("line", { x1: PX(best[0]), x2: PX(best[0]), y1: m.t, y2: m.t + ih, "class": "cross" }, svg);
        var rows = [{ t: best[1] }], list = [];
        c.x.forEach(function (v, j) { if (v === best[0]) list.push(j); });
        list.sort(function (p, q) { return (c.value[q] === null ? -Infinity : c.value[q]) - (c.value[p] === null ? -Infinity : c.value[p]); });
        list.forEach(function (j) { rows.push({ t: one ? c.ylab : c.group[j], v: c.value[j] === null ? c.nodata : fmt(c.value[j], L), k: "var(--c" + ((one ? 0 : groups.indexOf(c.group[j])) + 1) + ")" }); });
        show(PX(best[0]), p[1], rows);
      });
      return;
    }
    ticks(xs[0], xs[1], Math.max(3, Math.floor(iw / 95))).forEach(function (v) {
      if (c.type !== "histogram") el("line", { x1: PX(v), x2: PX(v), y1: m.t, y2: m.t + ih, "class": "grid" }, svg);
      el("text", { x: PX(v), y: H - 22, "text-anchor": "middle" }, svg, fmt(v, L));
    });
    el("text", { x: m.l + iw / 2, y: H - 3, "text-anchor": "middle" }, svg, c.xlab);
    if (c.type === "histogram") {
      c.value.forEach(function (v, j) {
        var a = PX(c.from[j]) + 1, w = Math.max(1, PX(c.to[j]) - PX(c.from[j]) - 2);
        el("rect", { x: a, y: PY(v), width: w, height: Math.max(0, m.t + ih - PY(v)), fill: "var(--c1)" }, svg);
        el("rect", { x: a, y: m.t, width: w, height: ih, fill: "transparent" }, svg)
          .addEventListener("pointermove", function () { show(a + w / 2, PY(v), [{ t: fmt(c.from[j], L) + " \u2013 " + fmt(c.to[j], L) }, { t: c.rowslab, v: fmt(v, L) }]); });
      });
      return;
    }
    var big = c.x.length > 500;
    c.x.forEach(function (v, j) {
      var gi = groups.length > 1 ? groups.indexOf(c.group[j]) : 0;
      el("circle", { cx: PX(v), cy: PY(c.value[j]), r: big ? 2.5 : 5, fill: "var(--c" + (gi + 1) + ")", "fill-opacity": big ? 0.55 : 1, stroke: big ? "none" : "var(--panel)", "stroke-width": 1.5 }, svg);
    });
    svg.addEventListener("pointermove", function (ev) {
      var p = at(ev), b = -1, bd = 900;
      c.x.forEach(function (v, j) { var dx = PX(v) - p[0], dy = PY(c.value[j]) - p[1], q = dx * dx + dy * dy; if (q < bd) { bd = q; b = j; } });
      svg.querySelectorAll(".ring").forEach(function (e) { e.remove(); });
      if (b < 0) { tip.hidden = true; return; }
      el("circle", { cx: PX(c.x[b]), cy: PY(c.value[b]), r: 8, fill: "none", stroke: "var(--text)", "stroke-width": 2, "class": "ring" }, svg);
      var rows = [{ t: c.xlab, v: fmt(c.x[b], L) }, { t: c.ylab, v: fmt(c.value[b], L) }];
      if (groups.length > 1) rows.unshift({ t: c.group[b], k: "var(--c" + (groups.indexOf(c.group[b]) + 1) + ")" });
      show(PX(c.x[b]), PY(c.value[b]), rows);
    });
  }

  // ---- Collection: the field, the flows, the keywords and the comparison.
  var C = null, G = {}, view = "field", by = "publisher", words = null, picked = null, timer, drawn = 0, STEPS = ["publisher", "theme", "format", "licence"];
  function w(k, a, b) { return C.w[k].replace("%s", a).replace("%s", b); }
  function num(v) { return fmt(v, C.lang); }
  function pct(a, b) { return b ? Math.round(100 * a / b) + (C.lang === "es" ? "\u00a0%" : "%") : "0" + (C.lang === "es" ? "\u00a0%" : "%"); }
  function tally(A, f) {
    var o = {};
    A.forEach(function (d) { var k = f(d); o[k] = (o[k] || 0) + 1; });
    return Object.keys(o).map(function (k) { return [k, o[k]]; }).sort(function (a, b) { return b[1] - a[1] || (a[0] < b[0] ? -1 : 1); });
  }
  // What a dataset has in each kind of condition.
  function has(d, k, v) {
    if (k === "keyword") return d.words.indexOf(v) >= 0;
    if (k === "years") return d.year === null ? v[2] : v[0] !== null && d.year >= v[0] && d.year <= v[1];
    if (k === "format" || k === "licence") return v.indexOf(d[k]) >= 0;
    return k === "ready" ? d.ready : String(d[k]) === String(v);
  }
  function inside(d, but) { for (var k in G) if (k !== but && !has(d, k, G[k])) return false; return true; }
  function chosen() { return C.sets.filter(function (d) { return inside(d); }); }
  function put(k, v) {
    if (v === null || (Array.isArray(v) && !v.length)) delete G[k]; else G[k] = v;
    picked = null;
    sea();
    clearTimeout(timer);
    timer = setTimeout(tell, 250);
  }
  function flip(k, v) {
    if (k === "format" || k === "licence") {
      var a = (G[k] || []).slice(), i = a.indexOf(v);
      if (i < 0) a.push(v); else a.splice(i, 1);
      put(k, a);
    } else put(k, String(G[k]) === String(v) ? null : v);
  }
  function tell() { window.Shiny.setInputValue("sel", JSON.stringify(G)); }
  function press(e, f) {
    e.setAttribute("role", "button");
    e.setAttribute("tabindex", "0");
    e.addEventListener("click", f);
    e.addEventListener("keydown", function (ev) { if (ev.key === "Enter" || ev.key === " ") { ev.preventDefault(); f(); } });
  }
  // The shape says the format (1 to 6) and the paint, the licence (1 to 3).
  function mark(p, f, l, x, y, r) {
    var s = { fill: l === 1 ? "#f3ff7a" : l === 2 ? "#8f97ff" : "none", stroke: l === 1 ? "#f3ff7a" : l === 2 ? "#8f97ff" : "#d5d8ff", "stroke-width": 1.5 };
    function path(d) { s.d = d; return el("path", s, p); }
    if (f === 1) { s.x = x - r; s.y = y - r; s.width = s.height = 2 * r; return el("rect", s, p); }
    if (f === 2) { var g = el("g", {}, p); mark(g, 1, l, x, y, r); el("path", { d: "M" + (x - r) + " " + y + "h" + 2 * r + "M" + x + " " + (y - r) + "v" + 2 * r, stroke: l === 3 ? "#d5d8ff" : "#1c27c4", "stroke-width": 1.8 }, g); return g; }
    if (f === 3) return path("M" + x + " " + (y - r * 1.25) + "L" + (x + r * 1.25) + " " + y + "L" + x + " " + (y + r * 1.25) + "L" + (x - r * 1.25) + " " + y + "z");
    if (f === 4) return path("M" + x + " " + (y - r * 1.15) + "L" + (x + r * 1.15) + " " + (y + r) + "H" + (x - r * 1.15) + "z");
    if (f === 5) { s.cx = x; s.cy = y; s.r = r; return el("circle", s, p); }
    s["stroke-width"] = 3;
    if (l === 3) s["stroke-dasharray"] = "2.5 2";
    return path("M" + (x - r) + " " + y + "h" + 2 * r);
  }
  function bins() {
    var y = C.sets.map(function (d) { return d.year; }).filter(function (v) { return v !== null; }), out = [];
    var hi = y.length ? Math.max.apply(null, y) : 0, lo = y.length ? Math.max(Math.min.apply(null, y), hi - 11) : 0;
    if (y.length < C.sets.length) out.push({ t: C.w.undated, v: [null, null, true] });
    if (y.some(function (v) { return v < lo; })) out.push({ t: "< " + lo, v: [0, lo - 1, false] });
    if (y.length) for (var k = lo; k <= hi; k++) out.push({ t: String(k), v: [k, k, false] });
    return out;
  }
  function joined(B, i, j) {
    var v = [null, null, false];
    B.slice(i, j + 1).forEach(function (b) {
      if (b.v[2]) { v[2] = true; return; }
      if (v[0] === null) v[0] = b.v[0];
      v[1] = b.v[1];
    });
    return v;
  }
  function field(box) {
    var W = Math.max(box.clientWidth, 330), H = Math.max(box.clientHeight - 2, 330), bot = H - 30, top = 10, B = bins();
    var svg = el("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "group", "aria-label": C.w.v_field }, box);
    B.forEach(function (b) { b.s = C.sets.filter(function (d) { return has(d, "years", b.v); }).sort(function (a, c) { return a.licence - c.licence || a.format - c.format; }); });
    // Narrow columns still need room for the name of the year.
    var min = W < 600 ? 14 : 38, tot = 0;
    B.forEach(function (b) { b.k = Math.sqrt(b.s.length); tot += b.k; });
    var room = Math.max(0, W - min * B.length), x = 0;
    B.forEach(function (b) { b.x = x; b.w = min + (tot ? room * b.k / tot : 0); x += b.w; });
    var st = 34;
    function fits() { return B.every(function (b) { return Math.ceil(b.s.length / Math.max(1, Math.floor((b.w - 6) / st))) * st <= bot - top; }); }
    while (st > 3 && !fits()) st *= 0.97;
    var r = st * 0.36, at = [];
    var zone = el("rect", { y: top - 6, height: bot - top + 8, fill: "#fff", "fill-opacity": 0.13, stroke: "#fff", "stroke-width": 2, visibility: "hidden" }, svg);
    var on = B.map(function (b) { return !!G.years && (b.v[2] ? G.years[2] : G.years[0] !== null && b.v[0] >= G.years[0] && b.v[1] <= G.years[1]); });
    function show(i, j) {
      zone.setAttribute("x", B[i].x + 1); zone.setAttribute("width", B[j].x + B[j].w - B[i].x - 2); zone.setAttribute("visibility", "visible");
    }
    if (on.indexOf(true) >= 0) show(on.indexOf(true), on.lastIndexOf(true));
    B.forEach(function (b, bi) {
      var per = Math.max(1, Math.floor((b.w - 6) / st));
      b.s.forEach(function (d, i) {
        var row = Math.floor(i / per), n = Math.min(per, b.s.length - row * per), px = b.x + b.w / 2 + (i % per - (n - 1) / 2) * st, py = bot - st / 2 - 2 - row * st;
        var m = mark(svg, d.format, d.licence, px, py, r);
        if (!inside(d)) m.setAttribute("opacity", 0.2);
        if (picked === d) el("circle", { cx: px, cy: py, r: r * 2, fill: "none", stroke: "#fff", "stroke-width": 3 }, svg);
        at.push([px, py, d]);
      });
      if (W >= 600 || bi % 2 === B.length % 2 || bi === B.length - 1) {
        var g = el("g", { "aria-pressed": on[bi], "aria-label": b.t + ", " + b.s.length }, svg);
        el("rect", { x: b.x, y: bot + 4, width: b.w, height: 25, fill: "transparent" }, g);
        el("text", { x: Math.max(b.x + b.w / 2, b.t === C.w.undated ? 27 : 0), y: bot + 21, "font-size": b.t.length > 5 && b.w < 70 ? 12 : 14, "text-anchor": "middle", "font-weight": on[bi] ? 800 : 500 }, g, W < 600 && /^\d/.test(b.t) ? "\u2019" + b.t.slice(2) : b.t);
        press(g, function () { put("years", on[bi] && on.filter(Boolean).length === 1 ? null : b.v); });
      }
    });
    var tip = html("div", "", box); tip.id = "seatip"; tip.hidden = true;
    function pos(e) { var q = svg.getBoundingClientRect(); return [e.clientX - q.left, e.clientY - q.top]; }
    function bin(x) { for (var i = 0; i < B.length; i++) if (x < B[i].x + B[i].w) return i; return B.length - 1; }
    function near(p) { var best = null, m = st * st * 0.6; at.forEach(function (a) { var q = (a[0] - p[0]) * (a[0] - p[0]) + (a[1] - p[1]) * (a[1] - p[1]); if (q < m) { m = q; best = a; } }); return best; }
    var from = null, moved = false;
    svg.addEventListener("pointerdown", function (e) { if (e.target.closest("g[role=button]")) return; from = pos(e); moved = false; svg.setPointerCapture(e.pointerId); });
    svg.addEventListener("pointermove", function (e) {
      var p = pos(e);
      if (from && (moved || Math.abs(p[0] - from[0]) > 6)) { moved = true; tip.hidden = true; show(bin(Math.min(p[0], from[0])), bin(Math.max(p[0], from[0]))); return; }
      var a = near(p);
      svg.style.cursor = a ? "pointer" : "crosshair";
      tip.hidden = !a;
      if (!a) return;
      tip.textContent = "";
      html("b", "", tip, short(a[2].title, 90)); html("div", "", tip, a[2].publisher);
      tip.style.top = (a[1] > H * 0.4 ? a[1] - tip.offsetHeight - r - 8 : a[1] + r + 8) + "px";
      tip.style.left = Math.max(0, Math.min(W - tip.offsetWidth, a[0] - tip.offsetWidth / 2)) + "px";
    });
    svg.addEventListener("pointerleave", function () { tip.hidden = true; });
    svg.addEventListener("pointercancel", function () { from = null; sea(); });
    svg.addEventListener("pointerup", function (e) {
      if (!from) return;
      var p = pos(e), a = from;
      from = null;
      if (moved) { put("years", joined(B, bin(Math.min(p[0], a[0])), bin(Math.max(p[0], a[0])))); return; }
      var hit = near(p);
      if (hit) { open(hit[2]); sea(); } else if (G.years) put("years", null);
    });
  }
  function land(k) {
    try { return /^[A-Z]{2}$/.test(k) ? new Intl.DisplayNames([C ? C.lang : document.getElementById("lang").value], { type: "region" }).of(k === "UK" ? "GB" : k === "EL" ? "GR" : k) : k; } catch (e) { return k; }
  }
  function name(k, v) { return k === "country" ? land(v) : k === "format" || k === "licence" ? C.levels[k][v - 1] : v; }
  function fold(k, max) {
    var t = tally(C.sets, function (d) { return d[k]; });
    if (k === "format" || k === "licence") return t.map(function (q) { return [+q[0], q[1]]; }).sort(function (a, b) { return a[0] - b[0]; });
    if (t.length > max) t = t.slice(0, max - 1).concat([[C.w.others, t.slice(max - 1).reduce(function (a, q) { return a + q[1]; }, 0)]]);
    return t;
  }
  function flows(box) {
    var W = Math.max(box.clientWidth - 2, 760), H = Math.max(box.clientHeight - 4, 430), t0 = 32, bw = 16, hh = H - t0 - 4, gap = (W - 170 - bw) / 3, P = {}, n = C.sets.length;
    var svg = el("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "group", "aria-label": C.w.v_flows }, box);
    var heads = [C.w.publisher, C.w.theme, C.w.fmt, C.w.lic], ink = ["#f3ff7a", "#8f97ff", "#ffffff"];
    STEPS.forEach(function (k, i) {
      var c = fold(k, i === 0 ? 9 : 8), pad = 7, u = (hh - pad * (c.length - 1)) / n, y = t0;
      P[k] = {};
      c.forEach(function (q) { P[k][q[0]] = { x: i * gap, y: y, h: q[1] * u, u: u, o: 0, i: 0, n: 0 }; y += q[1] * u + pad; });
      el("text", { x: i * gap, y: 18, "font-size": 17, "font-weight": 800 }, svg, heads[i]);
    });
    function v(d, k) { return P[k][d[k]] ? d[k] : C.w.others; }
    var T = chosen();
    T.forEach(function (d) { STEPS.forEach(function (k) { P[k][v(d, k)].n++; }); });
    for (var s = 0; s < 3; s++) (function (k, q) {
      var m = {};
      C.sets.forEach(function (d) { var z = [v(d, k), v(d, q), d.licence].join("|"); (m[z] = m[z] || { a: P[k][v(d, k)], b: P[q][v(d, q)], l: d.licence, n: 0, on: 0 }).n++; if (inside(d)) m[z].on++; });
      var A = Object.keys(m).map(function (z) { return m[z]; });
      A.sort(function (c, d) { return c.a.y - d.a.y || c.b.y - d.b.y || c.l - d.l; }).forEach(function (z) { z.y1 = z.a.y + z.a.o; z.a.o += z.n * z.a.u; });
      A.sort(function (c, d) { return c.b.y - d.b.y || c.a.y - d.a.y || c.l - d.l; }).forEach(function (z) { z.y2 = z.b.y + z.b.i; z.b.i += z.n * z.b.u; });
      A.forEach(function (z) {
        var x1 = z.a.x + bw, x2 = z.b.x, mx = (x1 + x2) / 2, w1 = z.n * z.a.u, w2 = z.n * z.b.u, on = z.on / z.n;
        function band(k, at) {
          at.d = "M" + x1 + " " + z.y1 + "C" + mx + " " + z.y1 + " " + mx + " " + z.y2 + " " + x2 + " " + z.y2 + "V" + (z.y2 + k * w2) + "C" + mx + " " + (z.y2 + k * w2) + " " + mx + " " + (z.y1 + k * w1) + " " + x1 + " " + (z.y1 + k * w1) + "z";
          el("path", at, svg);
        }
        // What is chosen keeps its paint; the rest of the flow stays as a shadow.
        if (on < 1) band(1, { fill: "#8f97ff", "fill-opacity": 0.13 });
        if (on) band(on, z.l === 3 ? { fill: "#1c27c4", "fill-opacity": 0.6, stroke: "#d5d8ff", "stroke-width": 1.2 } : { fill: ink[z.l - 1], "fill-opacity": 0.9, stroke: "#1c27c4", "stroke-width": 0.7 });
      });
    })(STEPS[s], STEPS[s + 1]);
    STEPS.forEach(function (k) {
      Object.keys(P[k]).forEach(function (z) {
        var p = P[k][z], val = k === "format" || k === "licence" ? +z : z, fixed = z === C.w.others, mine = G[k] !== undefined && [].concat(G[k]).map(String).indexOf(z) >= 0;
        var g = el("g", { "aria-label": name(k, val) + ", " + p.n, opacity: p.n || mine ? 1 : 0.4 }, svg);
        el("rect", { x: p.x, y: p.y, width: bw, height: Math.max(3, p.h), fill: k === "licence" ? (val === 3 ? "none" : ink[val - 1]) : mine ? "#f3ff7a" : "#fff", stroke: k === "licence" && val === 3 ? "#d5d8ff" : "none", "stroke-width": 2 }, g);
        if (p.h > 10 || mine) el("text", { x: p.x + bw + 7, y: p.y + p.h / 2 + 5, "font-size": 14, "font-weight": mine ? 800 : 500 }, g,
          short(name(k, val), Math.max(12, Math.floor((k === "licence" ? 150 : gap - 60) / 7.6))) + "  " + p.n);
        var t = g.querySelector("text"), q = t && t.getBBox();
        if (t) g.insertBefore(el("rect", { x: q.x - 4, y: q.y - 3, width: q.width + 8, height: q.height + 6, fill: "#1c27c4", "fill-opacity": 0.86 }), t);
        if (!fixed) press(g, function () { flip(k, val); });
      });
    });
  }
  function keywords(box) {
    if (!words) { html("p", "", box, C.w.wait); return; }
    if (words.nodes.length < 2) { html("p", "", box, C.w.nowords); return; }
    var W = Math.max(box.clientWidth - 2, 820), H = Math.max(box.clientHeight - 4, 430), X = W / 100, Y = H / 60, m = {}, max = words.nodes[0].datasets;
    var ink = ["#ffffff", "#ffb8d4", "#9ff0df", "#ffd392", "#d9c4ff", "#b9f2a4"], svg = el("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "group", "aria-label": C.w.v_words }, box);
    var many = {};
    words.nodes.forEach(function (d) { m[d.keyword] = d; many[d.group] = (many[d.group] || 0) + 1; });
    words.links.forEach(function (l) { var a = m[l.from], b = m[l.to]; el("path", { d: "M" + a.x * X + " " + a.y * Y + "L" + b.x * X + " " + b.y * Y, stroke: "#8f97ff", "stroke-opacity": 0.75, "stroke-width": 0.8 + 6 * l.jaccard }, svg); });
    words.nodes.forEach(function (d) {
      var g = el("g", { "aria-label": d.keyword + ", " + d.datasets }, svg), mine = G.keyword === d.keyword;
      var t = el("text", { x: d.x * X, y: d.y * Y + 5, "font-size": 12.5 + 5 * Math.sqrt(d.datasets / max), "font-weight": 800, "text-anchor": "middle", style: "fill:#11165e" }, g, short(d.keyword, 28));
      var q = t.getBBox(), r = el("rect", { x: q.x - 7, y: q.y - 3, width: q.width + 14, height: q.height + 6, fill: mine ? "#f3ff7a" : many[d.group] > 1 && d.group <= 6 ? ink[d.group - 1] : "#8f97ff", stroke: "#1c27c4", "stroke-width": 1.5 });
      g.insertBefore(r, t);
      el("title", {}, g, d.keyword + ": " + d.datasets + (d.same_as ? " (= " + d.same_as + ")" : ""));
      press(g, function () { flip("keyword", d.keyword); });
    });
  }
  function compare(box) {
    var wrap = html("div", "by", box), top = html("div", "keys", wrap), T = tally(C.sets, function (d) { return by === "year" ? (d.year === null ? C.w.undated : d.year) : d[by]; });
    ["publisher", "theme", "country", "format", "licence", "year"].forEach(function (k) {
      var b = html("button", "", top, C.w[{ format: "fmt", licence: "lic" }[k] || k]);
      b.type = "button"; b.setAttribute("aria-pressed", k === by);
      b.addEventListener("click", function () { by = k; window.Shiny.setInputValue("land_by", k); sea(); });
    });
    if (by === "year") T.sort(function (a, b) { return a[0] < b[0] ? 1 : -1; });
    if (by === "format" || by === "licence") T.sort(function (a, b) { return a[0] - b[0]; });
    var A = chosen(), rows = T.map(function (q) {
      var s = A.filter(function (d) { return String(by === "year" && d.year === null ? C.w.undated : d[by]) === q[0]; });
      return { k: q[0], n: s.length, r: s.filter(function (d) { return d.ready; }).length };
    }).filter(function (q) { return q.n; }), max = Math.max.apply(null, rows.map(function (q) { return q.n; }).concat(1)), table = html("table", "", wrap), body = html("tbody", "", table);
    table.setAttribute("aria-label", C.w.v_by);
    if (by !== "year" && by !== "format" && by !== "licence") rows.sort(function (a, b) { return b.n - a.n; });
    rows.slice(0, 40).forEach(function (q) {
      var tr = html("tr", "", body), val = by === "format" || by === "licence" ? +q.k : q.k, th = html("th", "", tr), b = html("button", "", th, name(by, val)), c = html("td", "", tr), i = html("div", "b", c);
      th.scope = "row";
      b.type = "button";
      b.addEventListener("click", function () { if (by === "year") { var u = q.k === C.w.undated; put("years", G.years ? null : u ? [null, null, true] : [+q.k, +q.k, false]); } else flip(by, val); });
      i.style.width = 100 * q.n / max + "%"; html("i", "", i).style.width = q.n ? 100 * q.r / q.n + "%" : 0;
      html("td", "v", tr, q.n + " (" + pct(q.r, q.n) + ")");
    });
  }
  function side() {
    var z = document.getElementById("side");
    z.textContent = "";
    function btn(p, cls, t, f) { var b = html("button", cls, p, t); b.type = "button"; b.addEventListener("click", f); return b; }
    if (picked) {
      var d = picked;
      btn(z, "back", C.w.back, function () { open(null); sea(); });
      html("h2", "", z, d.title).style.fontSize = "1.375rem";
      if (d.text) html("p", "", z, d.text).style.marginTop = "10px";
      [[C.w.publisher, d.publisher], [C.w.theme, d.theme], [C.w.country, name("country", d.country)], [C.w.fmt, d.formats || name("format", d.format)], [C.w.lic, name("licence", d.licence)], [C.w.year, d.date || C.w.undated], [C.w.quality, d.quality]].forEach(function (q) {
        if (q[1] === null) return;
        var r = html("div", "r f", z); html("span", "", r, q[0]); html("b", "", r, q[1]);
      });
      var a = html("div", "acts", z);
      btn(a, "", C.w.use, function () { window.dr.set("use", d.id); });
      if (C.open) btn(a, "", C.w.also, function () { window.dr.set("add", d.id); });
      var l = html("a", "lite", a, C.w.portal_page); l.href = d.url; l.target = "_blank"; l.rel = "noopener";
      return;
    }
    var T = chosen(), n = T.length, any = Object.keys(G).length, ready = T.filter(function (d) { return d.ready; }).length;
    html("div", "big", z, num(n));
    html("p", "", z, any ? w("c_of", num(C.sets.length)) : C.count > C.sets.length ? w("c_first", num(C.count)) : C.w.c_sets);
    if (any) {
      var c = html("div", "chipz", z);
      Object.keys(G).forEach(function (k) {
        var v = G[k], t = k === "ready" ? C.w.c_ready : k === "years" ? [v[2] ? C.w.undated : "", v[0] === null ? "" : v[0] === 0 ? "< " + (v[1] + 1) : v[0] === v[1] ? v[0] : v[0] + "\u2013" + v[1]].filter(Boolean).join(", ") : [].concat(v).map(function (q) { return name(k, q); }).join(", ");
        btn(c, "", short(t, 40) + "  \u00d7", function () { put(k, null); }).setAttribute("aria-label", C.w.remove + ": " + t);
      });
    }
    var r = btn(z, "r", "", function () { flip("ready", true); });
    r.setAttribute("aria-pressed", !!G.ready); html("span", "", r, C.w.c_ready); html("b", "", r, pct(ready, n));
    [[C.w.c_open, pct(T.filter(function (d) { return d.licence === 1; }).length, n)], [C.w.c_pubs, num(tally(T, function (d) { return d.publisher; }).length)]].forEach(function (q) { var e = html("div", "r", z); html("span", "", e, q[0]); html("b", "", e, q[1]); });
    html("h2", "sub", z, C.w.c_top);
    tally(T, function (d) { return d.publisher; }).slice(0, 5).forEach(function (q) { var e = btn(z, "r", "", function () { flip("publisher", q[0]); }); html("span", "", e, q[0]); html("b", "", e, q[1]); });
    html("h2", "sub", z, C.w.c_list);
    T.slice().sort(function (a, b) { return b.ready - a.ready; }).slice(0, 40).forEach(function (d) {
      var e = btn(z, "r", "", function () { open(d); sea(); z.scrollTop = 0; }), s = html("span", "", e, short(d.title, 100));
      html("small", "", s, d.publisher + (d.year ? ", " + d.year : ""));
    });
  }
  function sea() {
    var box = document.getElementById("sea"), coll = document.querySelector(".coll");
    if (!coll) return;
    var on = !!C && !coll.dataset.home;
    coll.classList.toggle("on", on); document.body.classList.toggle("started", !on);
    if (!on || !box) return;
    drawn = box.clientWidth;
    document.querySelectorAll(".views button").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.v === view); });
    document.querySelector(".views p").textContent = C.w["h_" + view];
    var focus = document.activeElement && box.contains(document.activeElement) ? document.activeElement.getAttribute("aria-label") : null;
    var y = box.scrollTop; box.textContent = "";
    ({ field: field, flows: flows, words: keywords, by: compare })[view](box);
    box.scrollTop = y;
    if (focus) box.querySelectorAll("[aria-label]").forEach(function (e) { if (e.getAttribute("aria-label").split(",")[0] === focus.split(",")[0]) e.focus(); });
    var k = document.getElementById("keys");
    k.textContent = "";
    if (view === "field") ["format", "licence"].forEach(function (q) {
      C.levels[q].forEach(function (t, i) {
        if (!C.sets.some(function (d) { return d[q] === i + 1; })) return;
        var b = html("button", "", k), s = el("svg", { viewBox: "0 0 16 16", "aria-hidden": "true" }, b);
        mark(s, q === "format" ? i + 1 : 1, q === "format" ? 1 : i + 1, 8, 8, 5.4);
        b.type = "button"; b.setAttribute("aria-pressed", (G[q] || []).indexOf(i + 1) >= 0);
        b.appendChild(document.createTextNode((q === "licence" ? C.w.lic + ": " + t.toLowerCase() : t)));
        b.addEventListener("click", function () { flip(q, i + 1); });
      });
      if (q === "format") html("span", "", k);
    });
    side();
  }
  // Pages visited, for the Back button of the browser and that of the menu.
  var page = "home";
  function visit(first) {
    var h = window.history, was = h.state || {}, now = { dr: page, view: view, id: picked ? picked.id : null, n: first ? 0 : (was.n || 0) + 1 };
    if (first) h.replaceState(now, ""); else if (was.dr !== now.dr || page === "find" && (was.view !== now.view || was.id !== now.id)) h.pushState(now, "");
    document.body.classList.toggle("first", !(h.state && h.state.n));
  }
  function open(d) { picked = d; visit(); }
  window.addEventListener("popstate", function (e) {
    var s = e.state;
    if (!s || !s.dr) return;
    document.body.classList.toggle("first", !s.n);
    view = s.view;
    window.Shiny.setInputValue("view", view);
    picked = s.id && C ? C.sets.filter(function (d) { return d.id === s.id; })[0] || null : null;
    if (page !== s.dr) window.dr.set("nav", s.dr); else sea();
  });
  window.dr = {
    set: function (id, v) { window.Shiny.setInputValue(id, v, { priority: "event" }); },
    view: function (v) { view = v; picked = null; visit(); window.Shiny.setInputValue("view", v); sea(); },
    copy: function (id, b) {
      var t = document.getElementById(id).textContent, old = b.textContent;
      navigator.clipboard.writeText(t).then(function () { b.textContent = b.dataset.done; setTimeout(function () { b.textContent = old; }, 1600); });
    }
  };
  // On the web version R runs inside the page, and the browser looks for the
  // files of the download links on the site, where they do not exist. The
  // page asks R for the file and saves it.
  function save(ev) {
    var a = ev.target.closest && ev.target.closest("a.shiny-download-link");
    if (!a || !document.querySelector("meta[name=dr-web]")) return;
    ev.preventDefault();
    if (!a.getAttribute("href") || a.getAttribute("aria-busy")) return;
    var warn = document.getElementById("no_file");
    warn.hidden = true;
    a.setAttribute("aria-busy", "true");
    fetch(a.href).then(function (r) {
      if (!r.ok) throw new Error(r.status);
      var m = /filename="?([^";]+)/.exec(r.headers.get("content-disposition") || "");
      return r.blob().then(function (b) {
        var u = URL.createObjectURL(b), k = document.createElement("a");
        k.href = u;
        k.download = m ? m[1] : a.id.replace(/_([a-z]+)$/, ".$1");
        document.body.appendChild(k);
        k.click();
        k.remove();
        setTimeout(function () { URL.revokeObjectURL(u); }, 60000);
      });
    }).catch(function () { warn.hidden = false; window.scrollTo(0, 0); }).then(function () { a.removeAttribute("aria-busy"); });
  }
  document.addEventListener("click", save, true);
  function name_page() {
    var now = document.querySelector(".nav-b[aria-current]");
    document.title = (now ? (now.firstChild.nodeValue || now.textContent) + " - " : "") + "datareuseR";
    document.documentElement.lang = document.getElementById("lang").value;
  }
  var wait;
  function later() { clearTimeout(wait); wait = setTimeout(function () {
    name_page();
    // The box with the name of the file only repeats what its button says.
    document.querySelectorAll(".input-group input[readonly]").forEach(function (o) { var b = o.parentNode.querySelector(".btn-file"); o.tabIndex = -1; o.setAttribute("aria-label", b ? b.textContent.trim() : ""); });
    // Draw again only what is missing or has changed of size.
    var box = document.getElementById("sea");
    if (box && (!box.firstChild || drawn !== box.clientWidth)) sea();
    draw();
    // On a phone the menu is a strip: keep the current entry in view.
    var now = document.querySelector(".nav-b[aria-current]"), nav = now && now.closest("nav");
    if (nav && nav.scrollWidth > nav.clientWidth) nav.scrollLeft = now.offsetLeft - nav.offsetLeft - 16;
  }, 80); }
  $(function () {
    visit(true);
    window.Shiny.addCustomMessageHandler("chart", function (m) { chart = m; draw(); });
    window.Shiny.addCustomMessageHandler("coll", function (m) {
      if (m && (!C || C.key !== m.key)) { G = {}; words = null; picked = null; tell(); }
      C = m;
      sea();
    });
    window.Shiny.addCustomMessageHandler("words", function (m) { words = m; if (view === "words") sea(); });
    window.Shiny.addCustomMessageHandler("top", function (m) {
      var moved = page !== m.page, main = document.getElementById("main");
      page = m.page; visit(); window.scrollTo(0, 0);
      // Those who use the keyboard or a screen reader go on from the new page.
      if (moved) { main.focus({ preventScroll: true }); setTimeout(name_page, 400); }
    });
    $(document).on("keydown", "#q", function (e) { if (e.key === "Enter") { $(this).trigger("change"); setTimeout(function () { $("#go").trigger("click"); }, 50); } });
    $(document).on("shiny:value shiny:visualchange shown.bs.tab", later);
    $(window).on("resize", later);
    if (document.fonts) document.fonts.ready.then(later);
  });
})();

// Tracks between the steps, charts with values on hover, and small helpers.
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

  // Tracks turn at 45 degrees, as on a circuit board.
  function trace() {
    var box = document.querySelector(".trace");
    if (!box) return;
    var old = box.querySelector("svg"), nodes = {}, base = box.getBoundingClientRect();
    if (old) old.remove();
    box.querySelectorAll(".node").forEach(function (n) {
      var r = n.querySelector("i").getBoundingClientRect();
      nodes[n.dataset.k] = { x: r.left - base.left + box.scrollLeft + 10, y: r.top - base.top + 10, on: n.classList.contains("on"), n: n };
    });
    var svg = el("svg", { width: box.scrollWidth, height: box.clientHeight, "aria-hidden": "true" });
    box.insertBefore(svg, box.firstChild);
    function join(a, b, on) {
      var A = nodes[a], B = nodes[b];
      if (!A || !B) return;
      // Main tracks pass under the names, so that they do not cross the text.
      var low = A.y === B.y ? 24 : 0, d;
      if (low) d = "M" + A.x + " " + A.y + "l" + low + " " + low + "H" + (B.x - low) + "L" + B.x + " " + B.y;
      else { var h = Math.abs(A.y - B.y); d = "M" + A.x + " " + A.y + "H" + (B.x - h) + "L" + B.x + " " + B.y; }
      var p = el("path", { d: d }, svg);
      if (on) {
        p.setAttribute("class", "on");
        if (box.dataset.pulse === b) {
          var q = el("path", { d: d, "class": "pulse" }, svg);
          q.style.setProperty("--end", -p.getTotalLength());
        }
      }
    }
    var on = nodes.source && nodes.source.on;
    if (nodes.second) join("second", "combine", nodes.second.on);
    join("source", "clean", on); join("clean", "combine", on);
    join("combine", "filter", on); join("filter", "report", nodes.report && nodes.report.on);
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
    var groups = c.groups || [];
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

  function theme(t) {
    document.documentElement.dataset.theme = t;
    try { localStorage.setItem("dr-theme", t); } catch (e) { /* not available */ }
  }
  var saved = null;
  try { saved = localStorage.getItem("dr-theme"); } catch (e) { /* not available */ }
  document.documentElement.dataset.theme = saved || "dark";
  window.dr = {
    set: function (id, v) { window.Shiny.setInputValue(id, v, { priority: "event" }); },
    theme: function () { theme(document.documentElement.dataset.theme === "light" ? "dark" : "light"); },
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
  var wait;
  function later() { clearTimeout(wait); wait = setTimeout(function () {
    trace(); draw();
    // On a phone the menu is a strip: keep the current entry in view.
    var now = document.querySelector(".nav-b[aria-current]"), nav = now && now.closest("nav");
    if (nav && nav.scrollWidth > nav.clientWidth) nav.scrollLeft = now.offsetLeft - nav.offsetLeft - 16;
  }, 80); }
  $(function () {
    window.Shiny.addCustomMessageHandler("chart", function (m) { chart = m; draw(); });
    window.Shiny.addCustomMessageHandler("top", function (m) { window.scrollTo(0, 0); });
    $(document).on("shiny:value shiny:visualchange shown.bs.tab", later);
    $(window).on("resize", later);
    if (document.fonts) document.fonts.ready.then(later);
  });
})();

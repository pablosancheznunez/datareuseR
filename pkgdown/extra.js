// The front page: the same 200 marks do what each verb says. The numbers are
// those that the package gives for its own examples.
document.addEventListener("DOMContentLoaded", function () {
  "use strict";
  var field = document.getElementById("v-field");
  if (!field) return;
  var root = document.documentElement, N = 200, YEL = "#f3ff7a", marks = [], now = "open", level = 0;
  function el(tag, at, parent, text) {
    var e = document.createElementNS("http://www.w3.org/2000/svg", tag);
    for (var k in at) e.setAttribute(k, at[k]);
    if (text !== undefined) e.textContent = text;
    parent.appendChild(e);
    return e;
  }
  var extra = el("g", {}, field), all = el("g", {}, field), lang = "en";
  function t(en, es) { return lang === "es" ? es : en; }
  for (var i = 0; i < N; i++) {
    var g = el("g", { "class": "m" }, all);
    marks.push({ g: g, head: el("circle", { r: 0 }, g), box: el("rect", {}, g) });
  }
  // One mark: its place, size and colour; hollow, or with the head of a person.
  function put(i, x, y, w, h, fill, hollow, person) {
    var m = marks[i], b = m.box.style;
    m.g.style.transform = "translate(" + x + "px," + y + "px)";
    m.g.style.transitionDelay = (i % 40) * 6 + "ms";
    b.x = -w / 2 + "px"; b.y = (person ? 0 : -h / 2) + "px"; b.width = w + "px"; b.height = h + "px";
    b.rx = person ? "6px" : "0px"; b.fill = hollow ? "transparent" : fill; b.stroke = hollow ? "#a3a9ff" : "transparent"; b.strokeWidth = "2px";
    m.head.style.r = person ? "6px" : "0px"; m.head.style.transform = "translate(0,-7px)"; m.head.style.fill = fill;
  }
  function write(x, y, text, kind, anchor) { el("text", { x: x, y: y, "class": kind || "", "text-anchor": anchor || "start" }, extra, text); }

  // Size of the groups, and how many there are of each, for ds_example("loans").
  var people = [
    { b: ["Without names", "Sin nombres"], g: [[1, 135], [2, 25], [3, 5]] },
    { b: ["Years in tens", "Años de 10 en 10"], g: [[1, 43], [2, 21], [3, 5], [4, 7], [5, 4], [6, 5], [7, 2], [8, 1]] },
    { b: ["And short postcodes", "Y códigos postales cortos"], g: [[1, 15], [2, 8], [3, 4], [5, 1], [6, 1], [7, 1], [8, 1], [9, 1], [11, 1], [14, 1], [19, 1], [22, 1], [26, 1], [30, 1]] }];

  var draw = {
    open: function () {
      var empty = [47, 48, 133, 171, 172, 173];
      for (var i = 0; i < N; i++) put(i, 50 + Math.floor(i / 20) * 84, 20 + (i % 20) * 21, 48, 13, YEL, empty.indexOf(i) >= 0);
    },
    clean: function () {
      var s = 7, r = function () { return (s = s * 16807 % 2147483647) / 2147483647; };
      for (var i = 0; i < N; i++) put(i, 40 + r() * 350, 14 + r() * 412, i % 5 ? 28 : 36, 11, YEL, i % 5 === 0);
      [["12.450", "12450"], ["18,5", "18.5"], ["n.d.", t("empty", "vacío")], ["Total  82.949", t("out of the data", "fuera de los datos")]].forEach(function (z, j) {
        write(490, 74 + j * 92, z[0], "was"); write(490, 106 + j * 92, z[1], "big");
      });
    },
    combine: function () {
      var X = [90, 430, 770];
      [[0, 1, 118], [0, 1, 206], [1, 2, 162], [1, 2, 272], [0, 1, 316], [1, 2, 360]].forEach(function (z) {
        var a = X[z[0]] + 72, b = X[z[1]] - 72;
        el("path", { "class": "join", d: "M" + a + " " + z[2] + "C" + (a + 90) + " " + z[2] + " " + (b - 90) + " " + (z[2] + 22) + " " + b + " " + (z[2] + 22) }, extra);
      });
      for (var i = 0; i < N; i++) { var k = Math.floor(i / 3); put(i, X[i % 3] + (k % 5 - 2) * 27, 74 + Math.floor(k / 5) * 26, 21, 14, YEL); }
      [t("Loans", "Préstamos"), t("Towns", "Municipios"), t("Staff", "Personal")].forEach(function (z, j) { write(X[j], 36, z, "big", "middle"); });
    },
    understand: function () {
      var v = [43244, 45354, 43618, 47119, 26630, 38854, 49730, 50515, 53834, 55380], sum = v.reduce(function (a, b) { return a + b; });
      var n = v.map(function (x) { return Math.floor(x / sum * N); }), left = N - n.reduce(function (a, b) { return a + b; }), i = 0;
      v.map(function (x, j) { return [x / sum * N % 1, j]; }).sort(function (a, b) { return b[0] - a[0]; }).slice(0, left).forEach(function (z) { n[z[1]]++; });
      n.forEach(function (c, j) {
        for (var q = 0; q < c; q++, i++) put(i, 50 + j * 84, 396 - q * 16, 62, 12, j === 4 ? "#ffffff" : YEL);
        write(50 + j * 84, 432, 2016 + j, "", "middle");
      });
    },
    cite: function () {
      for (var i = 0; i < N; i++) { var l = Math.floor(i / 20), c = i % 20, off = l === 9 && c > 11; put(i, 46 + c * 40, 196 + l * 25, off ? 0 : 36, off ? 0 : 7, "#a3a9ff"); }
      write(28, 44, t("Example Institute (2025).", "Instituto de Ejemplo (2025)."));
      write(28, 88, t("Library loans [Data set].", "Préstamos de bibliotecas [Conjunto de datos]."), "big");
      write(28, 130, "https://doi.org/10.1234/" + t("example", "ejemplo"));
    },
    protect: function () {
      var x = 14, y = 24, i = 0, rows = 0, W = 20, H = 37;
      people[level].g.forEach(function (z) {
        for (var j = 0; j < z[1]; j++) {
          var c = z[0] > 10 ? Math.ceil(Math.sqrt(z[0] * 2.4)) : z[0], h = Math.ceil(z[0] / c);
          if (x + c * W > 856) { x = 14; y += rows * H + 6; rows = 0; }
          rows = Math.max(rows, h);
          for (var q = 0; q < z[0]; q++, i++) put(i, x + (q % c) * W, y + Math.floor(q / c) * H, 15, 16, z[0] < 5 ? "#ff9db0" : YEL, false, true);
          x += c * W + 13;
        }
      });
      var out = people[level].g.reduce(function (a, z) { return a + (z[0] < 5 ? z[0] * z[1] : 0); }, 0);
      var said = t(out + " of 200 people stand out", "Destacan " + out + " de 200 personas");
      write(4, 434, said, "big");
      document.getElementById("v-said").textContent = said;
    },
    share: function () {
      var f = t("data.csv|variables.csv|README.md|LICENCE.txt|metadata_dcat-ap.jsonld|metadata_datacite.xml|metadata_schema-org.jsonld",
        "datos.csv|variables.csv|README.md|LICENCIA.txt|metadatos_dcat-ap.jsonld|metadatos_datacite.xml|metadatos_schema-org.jsonld").split("|");
      for (var i = 0; i < N; i++) { var k = Math.min(6, Math.floor(i / 29)); put(i, 36 + (i - k * 29) * 12.6, 40 + k * 60, 9, 36, k ? "#ffffff" : YEL); }
      f.forEach(function (z, j) { write(424, 49 + j * 60, z, "big"); });
    }
  };

  function show(k) {
    now = k;
    extra.textContent = "";
    document.querySelectorAll(".v-b").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.verb === k); });
    document.querySelectorAll(".v-cap").forEach(function (c) { c.hidden = c.id !== "v-" + k; });
    var tools = document.getElementById("v-tools"), had = tools.contains(document.activeElement);
    tools.textContent = "";
    document.getElementById("v-said").textContent = "";
    if (k === "protect") people.forEach(function (z, j) {
      var b = document.createElement("button");
      b.type = "button"; b.textContent = t(z.b[0], z.b[1]); b.setAttribute("aria-pressed", j === level);
      b.onclick = function () { level = j; show(k); };
      tools.appendChild(b);
      if (had && j === level) b.focus();
    });
    draw[k]();
  }
  var bar = { "Reuse data": "Reutilizar datos", "Share your own": "Compartir los tuyos", "Learn": "Aprender", "Reference": "Funciones" }, items = [];
  document.querySelectorAll(".navbar .nav-link").forEach(function (a) { var k = a.textContent.trim(); if (bar[k]) items.push([a, k]); });
  function speak(l) {
    items.forEach(function (z) { z[0].textContent = l === "es" ? bar[z[1]] : z[1]; });
    lang = l;
    root.setAttribute("data-l", l);
    root.lang = l;
    document.querySelectorAll(".v-lang button").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.lang === l); });
    show(now);
  }
  document.querySelectorAll(".v-b").forEach(function (b) { b.onclick = function () { show(b.dataset.verb); }; });
  document.querySelectorAll(".v-lang button").forEach(function (b) {
    b.onclick = function () { try { localStorage.setItem("dr-lang", b.dataset.lang); } catch (e) { /* not kept */ } speak(b.dataset.lang); };
  });
  var kept = null;
  try { kept = localStorage.getItem("dr-lang"); } catch (e) { /* not kept */ }
  speak(kept === "es" || kept === "en" ? kept : /^(es|ca|gl|eu)/i.test(navigator.language || "") ? "es" : "en");
});

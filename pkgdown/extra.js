// The front page: each verb asks something, and the same 200 marks show what each
// answer does. The numbers are those that the package gives for its own examples.
document.addEventListener("DOMContentLoaded", function () {
  "use strict";
  var field = document.getElementById("v-field");
  if (!field) return;
  var root = document.documentElement, N = 200, YEL = "#f3ff7a", marks = [], now = "open", level = 0, said = {};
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
  function rest(i) { for (; i < N; i++) put(i, 430, 220, 0, 0, YEL); }
  function write(x, y, text, kind, anchor) { el("text", { x: x, y: y, "class": kind || "", "text-anchor": anchor || "start" }, extra, text); }

  // Size of the groups, and how many there are of each, for ds_example("loans").
  var people = [
    { b: ["Without names", "Sin nombres"], g: [[1, 135], [2, 25], [3, 5]] },
    { b: ["Years in tens", "Años de 10 en 10"], g: [[1, 43], [2, 21], [3, 5], [4, 7], [5, 4], [6, 5], [7, 2], [8, 1]] },
    { b: ["And short postcodes", "Y códigos postales cortos"], g: [[1, 15], [2, 8], [3, 4], [5, 1], [6, 1], [7, 1], [8, 1], [9, 1], [11, 1], [14, 1], [19, 1], [22, 1], [26, 1], [30, 1]] }];

  var draw = {
    // Loans of the Sur library, a mark for each 100; 2018 is not known.
    open: function (a) {
      var v = [2111, 2084, null, 2036, 1032, 1499, 1865, 1905, 1783, 1778], i = 0, H = 15, base = 396;
      v.forEach(function (x, j) {
        var X = 50 + j * 84, n = Math.round((x === null ? 1788 : x) / 100);
        for (var q = 0; q < n; q++, i++) put(i, X, base - q * H, x === null && a === 0 ? 0 : 62, x === null && a === 0 ? 0 : 11, x === null ? "#ffffff" : YEL, x === null && a !== 2);
        write(X, 432, 2016 + j, "", "middle");
        if (x === null) write(X, a === 0 ? base : 262 - 144, a === 0 ? "0" : a === 2 ? "1788" : "?", "big", "middle");
      });
      rest(i);
      write(8, 40, t("Loans of the Sur library", "Préstamos de la biblioteca Sur"));
      if (a === undefined) return;
      var m = a === 0 ? 1609 : 1788, y = base + 6 - m / 100 * H;
      el("path", { "class": "mean", d: "M8 " + y + "H852" }, extra);
      write(852, 40, t("Mean: ", "Media: ") + (a === 0 ? t("1,609", "1609") : t("1,788", "1788")), "big", "end");
    },
    clean: function (a) {
      var i = 0, s = 7, r = function () { return (s = s * 16807 % 2147483647) / 2147483647; };
      function pile(n, x, y, cols) { for (var q = 0; q < n; q++, i++) put(i, x + q % cols * 26, y + Math.floor(q / cols) * 18, 20, 12, YEL); }
      if (a === undefined) {
        for (; i < N; i++) put(i, 20 + r() * 820, i % 2 ? 14 + r() * 110 : 316 + r() * 110, 26, 11, "#a3a9ff", i % 3 === 0);
        write(215, 240, "12.450", "huge", "middle"); write(645, 240, "18.300", "huge", "middle");
      } else if (a === 2) {
        write(20, 60, "12.450", "big"); write(20, 98, "18,5", "big"); write(20, 150, t("thousands: 12,450", "miles: 12450"));
        write(480, 60, "12.450", "big"); write(480, 98, "3.5", "big"); write(480, 150, t("decimals: 12.45", "decimales: 12,45"));
        pile(168, 30, 186, 14); pile(12, 490, 186, 14); rest(i);
      } else {
        var big = a === 0;
        write(20, 60, big ? t("12,450", "12450") : t("12.45", "12,45"), "big"); write(480, 60, big ? t("18,300", "18300") : t("18.3", "18,3"), "big");
        pile(big ? 81 : 12, 30, 96, 14); pile(big ? 119 : 18, 490, 96, 14); rest(i);
      }
    },
    // 60 rows of loans and 50 of towns: joined by both columns, 60; only by town, 600.
    combine: function (a) {
      var i = 0, x;
      if (a === undefined) {
        for (; i < 60; i++) put(i, 40 + i % 10 * 34, 92 + Math.floor(i / 10) * 40, 27, 15, YEL);
        for (; i < 110; i++) { x = i - 60; put(i, 514 + x % 10 * 34, 92 + Math.floor(x / 10) * 40, 27, 15, "#ffffff"); }
        rest(i);
        write(26, 44, t("Loans: 60 rows", "Préstamos: 60 filas"), "big"); write(500, 44, t("Towns: 50 rows", "Municipios: 50 filas"), "big");
        [t("library, town,", "biblioteca, municipio,"), t("year, loans", "año, préstamos")].forEach(function (z, j) { write(26, 350 + j * 36, z); });
        [t("town, year,", "municipio, año,"), t("inhabitants", "habitantes")].forEach(function (z, j) { write(500, 350 + j * 36, z); });
      } else if (a === 0) {
        for (; i < N; i++) put(i, 40 + i % 20 * 41, 92 + Math.floor(i / 20) * 33, 34, 15, YEL);
        write(22, 44, t("600 rows (each mark is 3)", "600 filas (cada figura son 3)"), "big");
      } else {
        for (; i < 60; i++) put(i, 60 + i % 10 * 78, 92 + Math.floor(i / 10) * 40, 27, 15, YEL);
        for (; i < 120; i++) { x = i - 60; put(i, 87 + x % 10 * 78, 92 + Math.floor(x / 10) * 40, 27, 15, "#ffffff"); }
        rest(i);
        write(46, 44, t("60 rows, now with inhabitants", "60 filas, ahora con habitantes"), "big");
      }
    },
    understand: function (a) {
      var v = [43244, 45354, 43618, 47119, 26630, 38854, 49730, 50515, 53834, 55380], sum = v.reduce(function (a, b) { return a + b; });
      var n = v.map(function (x) { return Math.floor(x / sum * N); }), left = N - n.reduce(function (a, b) { return a + b; }), i = 0;
      v.map(function (x, j) { return [x / sum * N % 1, j]; }).sort(function (a, b) { return b[0] - a[0]; }).slice(0, left).forEach(function (z) { n[z[1]]++; });
      write(8, 24, t("Loans of the six libraries", "Préstamos de las seis bibliotecas"));
      n.forEach(function (c, j) {
        for (var q = 0; q < c; q++, i++) put(i, 50 + j * 84, 396 - q * 16, 62, 12, a === undefined ? YEL : j === 4 ? "#ffffff" : j === 3 ? YEL : "#6d75ea");
        if (j === 4 && a !== undefined) write(386, 396 - c * 16 - 6, t("−43%", "−43 %"), "big", "middle");
        write(50 + j * 84, 432, 2016 + j, "", "middle");
      });
    },
    cite: function (a) {
      for (var i = 0; i < N; i++) { var l = Math.floor(i / 20), c = i % 20, off = l === 9 && c > 11; put(i, 46 + c * 40, 226 + l * 22, off ? 0 : 36, off ? 0 : 7, "#6d75ea"); }
      write(28, 44, t("Example Institute (2025).", "Instituto de Ejemplo (2025)."), "big dim");
      write(28, 96, t("Library loans [Data set].", "Préstamos de bibliotecas [Conjunto de datos]."), "big" + (a === 0 ? "" : " dim"));
      write(28, 148, "https://doi.org/10.1234/" + t("example", "ejemplo"), a === undefined ? "big dim" : "big yel");
    },
    protect: function (a) {
      if (a === undefined) {
        for (var k = 0; k < N; k++) put(k, 22 + k % 25 * 34, 26 + Math.floor(k / 25) * 50, 15, 16, YEL, false, true);
        return;
      }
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
      var words = t(out + " of 200 people are easy to recognise", out + " de 200 personas son fáciles de reconocer");
      write(4, 434, words, "big");
      document.getElementById("v-said").textContent = words;
    },
    share: function (a) {
      var i, k, w, s = 7;
      if (a === undefined) {
        ["id", "p1", "p2", "p3", "p4"].forEach(function (z, j) { write(40 + j * 170, 40, z, "big" + (j === 3 ? " yel" : "")); });
        for (i = 0; i < N; i++) {
          k = i % 5; s = s * 16807 % 2147483647; w = k ? 24 + s % 97 : 40;
          put(i, 40 + k * 170 + w / 2, 70 + Math.floor(i / 5) * 9.2, w, 5, k === 3 ? YEL : "#a3a9ff");
        }
        return;
      }
      var f = t("data.csv|variables.csv|README.md|LICENCE.txt|metadata_dcat-ap.jsonld|metadata_datacite.xml|metadata_schema-org.jsonld",
        "datos.csv|variables.csv|README.md|LICENCIA.txt|metadatos_dcat-ap.jsonld|metadatos_datacite.xml|metadatos_schema-org.jsonld").split("|");
      for (i = 0; i < N; i++) { k = Math.min(6, Math.floor(i / 29)); put(i, 36 + (i - k * 29) * 12.6, 40 + k * 60, 9, 36, k === 1 ? YEL : "#a3a9ff"); }
      f.forEach(function (z, j) { write(424, 49 + j * 60, z, j === 1 ? "big yel" : "big"); });
    }
  };

  function show(k) {
    now = k;
    if (start) try { history.replaceState(null, "", "#" + k); } catch (e) { /* the address stays as it was */ }
    extra.textContent = "";
    document.querySelectorAll(".v-b").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.verb === k); });
    document.querySelectorAll(".v-cap").forEach(function (c) { c.hidden = c.id !== "v-" + k; });
    var tools = document.getElementById("v-tools"), had = tools.contains(document.activeElement);
    tools.textContent = "";
    document.getElementById("v-said").textContent = "";
    var a = said[k], cap = document.getElementById("v-" + k);
    cap.querySelectorAll(".v-op").forEach(function (b, j) {
      b.setAttribute("aria-pressed", j === a);
      b.classList.toggle("ok", a !== undefined && j === +cap.querySelector(".v-ask").dataset.ok);
    });
    cap.querySelectorAll(".v-re").forEach(function (p, j) { p.hidden = j !== a; });
    cap.querySelectorAll(".v-next").forEach(function (b) { b.hidden = a === undefined; });
    if (k === "protect" && a !== undefined) people.forEach(function (z, j) {
      var b = document.createElement("button");
      b.type = "button"; b.textContent = t(z.b[0], z.b[1]); b.setAttribute("aria-pressed", j === level);
      b.onclick = function () { level = j; show(k); };
      tools.appendChild(b);
      if (had && j === level) b.focus();
    });
    draw[k](a);
    field.setAttribute("aria-label", seen[k](a) + (k === "protect" && a !== undefined ? " " + document.getElementById("v-said").textContent : ""));
  }
  // What the drawing shows, for those who do not see it.
  var seen = {
    open: function (a) { return t("Bars of the loans of the Sur library, from 2016 to 2025. ", "Barras con los préstamos de la biblioteca Sur, de 2016 a 2025. ") + (a === 0 ? t("2018 is zero and the mean is 1,609.", "2018 vale cero y la media es 1609.") : a === 2 ? t("2018 looks like any other year, with 1,788.", "2018 parece un año más, con 1788.") : t("2018 is hollow.", "2018 está hueco.")); },
    clean: function (a) { return a === undefined ? "12.450, 18.300" : a === 2 ? t("With 18,5 in the column, 12.450 is 12,450. With 3.5, it is 12.45.", "Con 18,5 en la columna, 12.450 es 12450. Con 3.5, es 12,45.") : a === 0 ? t("Two large piles: 12,450 and 18,300.", "Dos montones grandes: 12450 y 18300.") : t("Two small piles: 12.45 and 18.3.", "Dos montones pequeños: 12,45 y 18,3."); },
    combine: function (a) { return a === undefined ? t("Two tables: loans, with library, town, year and loans, 60 rows; towns, with town, year and inhabitants, 50 rows.", "Dos tablas: préstamos, con biblioteca, municipio, año y préstamos, 60 filas; municipios, con municipio, año y habitantes, 50 filas.") : a === 0 ? t("A table of 600 rows.", "Una tabla de 600 filas.") : t("A table of 60 rows, each with its inhabitants.", "Una tabla de 60 filas, cada una con sus habitantes."); },
    understand: function () { return t("Bars of the loans of the six libraries by year. They grow from 43,244 in 2016 to 47,119 in 2019, fall to 26,630 in 2020 and reach 55,380 in 2025.", "Barras con los préstamos de las seis bibliotecas por año. Suben de 43.244 en 2016 a 47.119 en 2019, caen a 26.630 en 2020 y llegan a 55.380 en 2025."); },
    cite: function () { return t("A citation with author, year, title and DOI.", "Una cita con autor, año, título y DOI."); },
    protect: function () { return t("200 figures of people.", "200 figuras de personas."); },
    share: function (a) { return a === undefined ? t("A table with the columns id, p1, p2, p3 and p4.", "Una tabla con las columnas id, p1, p2, p3 y p4.") : t("The files of the folder: data, variables, readme, licence and three of metadata.", "Los archivos de la carpeta: datos, variables, léeme, licencia y tres de metadatos."); }
  };
  // The words that the site builder writes only in English.
  var words = {
    "Reuse data": "Reutilizar datos", "Share your data": "Compartir tus datos", "Learn": "Aprender", "Reference": "Funciones",
    "A complete example": "Un caso completo, en inglés", "Guía en español": "Un caso completo", "Exercises with solutions (Spanish)": "Ejercicios con soluciones", "What changed in each version": "Cambios de cada versión, en inglés",
    "Links": "Enlaces", "Browse source code": "Ver el código", "Report a bug": "Avisar de un error", "Open the application": "Abrir la aplicación",
    "License": "Licencia", "Full license": "Licencia completa", "+ file": "+ archivo", "Community": "Comunidad", "Contributing guide": "Cómo colaborar", "Code of conduct": "Código de conducta",
    "Citation": "Cita", "Citing datareuseR": "Cómo citar datareuseR", "Developers": "Autoría", "Author, maintainer, copyright holder": "Autoría, mantenimiento y derechos", "More about authors...": "Más sobre la autoría",
    "Developed by Pablo Sánchez-Núñez.": "Desarrollado por Pablo Sánchez-Núñez.", "Site built with": "Web hecha con"
  }, items = [];
  document.querySelectorAll(".navbar,.template-home aside,footer").forEach(function (box) {
    var walk = document.createTreeWalker(box, NodeFilter.SHOW_TEXT), n;
    while ((n = walk.nextNode())) { var k = n.nodeValue.trim(); if (words[k]) items.push([n, n.nodeValue, n.nodeValue.replace(k, words[k])]); }
  });
  var search = document.getElementById("search-input"), langs = document.querySelector(".v-lang"), nav = document.querySelector(".navbar>.container");
  if (nav) nav.appendChild(langs);
  function speak(l) {
    items.forEach(function (z) { z[0].nodeValue = l === "es" ? z[2] : z[1]; });
    if (search) { search.placeholder = l === "es" ? "Buscar" : "Search"; search.setAttribute("aria-label", l === "es" ? "Buscar en la web, en inglés" : "Search this site"); }
    lang = l;
    root.setAttribute("data-l", l);
    root.lang = l;
    document.querySelector(".v-two").setAttribute("aria-label", l === "es" ? "Préstamos de cada biblioteca en 2019 y 2020: bajan en las seis." : "Loans of each library in 2019 and 2020: all six fall.");
    document.querySelectorAll(".v-lang button").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.lang === l); });
    show(now);
  }
  document.querySelectorAll(".v-b").forEach(function (b) { b.onclick = function () { show(b.dataset.verb); }; });
  document.querySelectorAll(".v-cap").forEach(function (c) {
    var k = c.id.slice(2);
    c.querySelectorAll(".v-op").forEach(function (b, j) {
      b.onclick = function () {
        said[k] = j;
        document.querySelector(".v-b[data-verb=" + k + "]").classList.add("done");
        show(k);
        var re = c.querySelectorAll(".v-re")[j].querySelector("[lang=" + lang + "]");
        document.getElementById("v-said").textContent = re.textContent;
        c.querySelectorAll(".v-next").forEach(function (n) { if (n.offsetHeight) n.scrollIntoView({ block: "nearest" }); });
      };
    });
    c.querySelectorAll("button.v-next").forEach(function (b) {
      b.onclick = function () {
        show(b.dataset.verb);
        document.getElementById("q-" + b.dataset.verb).focus({ preventScroll: true });
        if (field.getBoundingClientRect().top < 60) document.querySelector(".v-view").scrollIntoView();
      };
    });
  });
  document.querySelectorAll(".v-lang button").forEach(function (b) {
    b.onclick = function () { try { localStorage.setItem("dr-lang", b.dataset.lang); } catch (e) { /* not kept */ } speak(b.dataset.lang); };
  });
  var kept = null;
  try { kept = localStorage.getItem("dr-lang"); } catch (e) { /* not kept */ }
  var start = false, asked = location.hash.slice(1);
  if (draw[asked]) now = asked;
  speak(kept === "es" || kept === "en" ? kept : /^(es|ca|gl|eu)/i.test(navigator.language || "") ? "es" : "en");
  start = true;
});

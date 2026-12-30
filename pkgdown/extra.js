// The front page: each verb asks something, and the same 200 marks show what each
// answer does. The numbers are those that the package gives for its own examples.
document.addEventListener("DOMContentLoaded", function () {
  "use strict";
  var field = document.getElementById("v-field");
  if (!field) return;
  var root = document.documentElement, N = 200, YEL = "#f3ff7a", marks = [], now = "open", said = {};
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
    marks.push({ g: g, box: el("rect", {}, g) });
  }
  // One mark: its place, size and colour; hollow or not.
  function put(i, x, y, w, h, fill, hollow) {
    var m = marks[i], b = m.box.style;
    m.g.style.transform = "translate(" + x + "px," + y + "px)";
    m.g.style.transitionDelay = (i % 40) * 6 + "ms";
    b.x = -w / 2 + "px"; b.y = -h / 2 + "px"; b.width = w + "px"; b.height = h + "px";
    b.fill = hollow ? "transparent" : fill; b.stroke = hollow ? "#a3a9ff" : "transparent"; b.strokeWidth = "2px";
  }
  function rest(i) { for (; i < N; i++) put(i, 430, 220, 0, 0, YEL); }
  function write(x, y, text, kind, anchor) { el("text", { x: x, y: y, "class": kind || "", "text-anchor": anchor || "start" }, extra, text); }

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
    // The same loans in a table: sorting one column breaks the rows.
    adapt: function (a) {
      var v = [2111, 2084, null, 2036, 1032, 1499, 1865, 1905, 1783, 1778], i = 0, rows = [], sorted;
      v.forEach(function (x, j) { rows.push({ y: 2016 + j, x: x }); });
      sorted = rows.slice().sort(function (p, q) { return (q.x === null ? -1 : q.x) - (p.x === null ? -1 : p.x); });
      v.forEach(function (_, j) {
        var s = (a === undefined ? rows : sorted)[j], wrong = a === 0 && s.y !== rows[j].y, y = 36 + j * 42, n = Math.round((s.x === null ? 1788 : s.x) / 100);
        write(14, y + 8, a === 1 ? s.y : rows[j].y, "big" + (wrong ? "" : a === undefined ? "" : " yel"));
        for (var q = 0; q < n; q++, i++) put(i, 118 + q * 29, y, 23, 22, wrong ? "#ff9db0" : YEL, s.x === null);
        write(118 + n * 29, y + 8, s.x === null ? "?" : t(s.x.toLocaleString("en"), String(s.x)), "big");
      });
      rest(i);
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
    }
  };

  function show(k) {
    now = k;
    if (start) try { history.replaceState(null, "", "#" + k); } catch (e) { /* the address stays as it was */ }
    extra.textContent = "";
    document.querySelectorAll(".v-b").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.verb === k); });
    document.querySelectorAll(".v-cap").forEach(function (c) { c.hidden = c.id !== "v-" + k; });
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
    field.setAttribute("aria-label", seen[k](a));
  }
  // What the drawing shows, for those who do not see it.
  var seen = {
    open: function (a) { return t("Bars of the loans of the Sur library, from 2016 to 2025. ", "Barras con los préstamos de la biblioteca Sur, de 2016 a 2025. ") + (a === 0 ? t("2018 is zero and the mean is 1,609.", "2018 vale cero y la media es 1609.") : a === 2 ? t("2018 looks like any other year, with 1,788.", "2018 parece un año más, con 1788.") : t("2018 is hollow.", "2018 está hueco.")); },
    clean: function (a) { return a === undefined ? "12.450, 18.300" : a === 2 ? t("With 18,5 in the column, 12.450 is 12,450. With 3.5, it is 12.45.", "Con 18,5 en la columna, 12.450 es 12450. Con 3.5, es 12,45.") : a === 0 ? t("Two large piles: 12,450 and 18,300.", "Dos montones grandes: 12450 y 18300.") : t("Two small piles: 12.45 and 18.3.", "Dos montones pequeños: 12,45 y 18,3."); },
    adapt: function (a) { return a === undefined ? t("A table with the loans of the Sur library, one row for each year from 2016 to 2025.", "Una tabla con los préstamos de la biblioteca Sur, una fila por año de 2016 a 2025.") : a === 0 ? t("The loans go from highest to lowest, but the years have not moved: most rows are now wrong.", "Los préstamos van de mayor a menor, pero los años no se han movido: casi todas las filas están mal.") : t("The rows go from the year with most loans, 2016, to the year with fewest, 2020. The year 2018, without data, is last.", "Las filas van del año con más préstamos, 2016, al que menos tiene, 2020. El año 2018, sin dato, va al final."); },
    combine: function (a) { return a === undefined ? t("Two tables: loans, with library, town, year and loans, 60 rows; towns, with town, year and inhabitants, 50 rows.", "Dos tablas: préstamos, con biblioteca, municipio, año y préstamos, 60 filas; municipios, con municipio, año y habitantes, 50 filas.") : a === 0 ? t("A table of 600 rows.", "Una tabla de 600 filas.") : t("A table of 60 rows, each with its inhabitants.", "Una tabla de 60 filas, cada una con sus habitantes."); },
    understand: function () { return t("Bars of the loans of the six libraries by year. They grow from 43,244 in 2016 to 47,119 in 2019, fall to 26,630 in 2020 and reach 55,380 in 2025.", "Barras con los préstamos de las seis bibliotecas por año. Suben de 43.244 en 2016 a 47.119 en 2019, caen a 26.630 en 2020 y llegan a 55.380 en 2025."); },
    cite: function () { return t("A citation with author, year, title and DOI.", "Una cita con autor, año, título y DOI."); }
  };
  // The words that the site builder writes only in English.
  var words = {
    "Checklist": "Hoja de verificación", "Learn": "Aprender", "Reference": "Funciones",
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
    judge();
  }
  // The checklist. What is essential decides; the rest is said in the work.
  function judge() {
    var no = [], must = 0, boxes = document.querySelectorAll(".v-check li input"), say = document.getElementById("c-say");
    boxes.forEach(function (b) {
      if (b.checked) return;
      if (b.hasAttribute("data-must")) must++;
      no.push(b);
    });
    var none = no.length === boxes.length, one = must === 1;
    say.className = "v-verdict" + (must ? "" : " yes");
    say.innerHTML = "<strong></strong><span></span>";
    say.firstChild.textContent = none ? t("Nothing ticked yet", "Aún no hay nada marcado") :
      must ? t("Not yet: " + must + (one ? " essential point is" : " essential points are") + " missing", "Todavía no: " + (one ? "falta 1 punto imprescindible" : "faltan " + must + " puntos imprescindibles")) :
      no.length ? t("Yes, with care", "Sí, con cautela") : t("Yes, they can be reused", "Sí, se pueden reutilizar");
    say.lastChild.textContent = none ? t("Five of the twelve points are essential. Without them, the data should not be reused.", "Cinco de los doce puntos son imprescindibles. Sin ellos, los datos no se deberían reutilizar.") :
      must ? t("Look for it on the page of the data or ask whoever publishes them. If there is no answer, look for other data.", "Búscalo en la página de los datos o pregunta a quien los publica. Si no hay respuesta, busca otros datos.") :
      no.length ? t("The essential is there. Say in your work what is missing (" + no.length + ") and how it affects your conclusions.", "Está lo imprescindible. Di en tu trabajo qué falta (" + no.length + ") y cómo afecta a tus conclusiones.") :
      t("Keep the original file and the date of the download, and cite the source.", "Guarda el archivo original y la fecha de descarga, y cita la fuente.");
  }
  document.querySelector(".v-check").addEventListener("change", judge);
  // The sheet as a PDF of one page, written here, without any library or service.
  function sheet() {
    var out = [], y = 794, pen = document.createElement("canvas").getContext("2d"), L = 48, R = 547;
    var signs = { "\u20ac": 128, "\u2026": 133, "\u2018": 145, "\u2019": 146, "\u201c": 147, "\u201d": 148, "\u2013": 150, "\u2014": 151 };
    function bytes(s) { return Array.from(s).map(function (c) { var k = c.charCodeAt(0); return signs[c] ? String.fromCharCode(signs[c]) : c.length > 1 || k > 255 || k < 32 ? "?" : c; }).join(""); }
    function wide(s, size, bold) { pen.font = (bold ? "bold " : "") + size + "px Helvetica, Arial, sans-serif"; return pen.measureText(s).width; }
    function put(x, y, s, size, bold, ink) { out.push((ink || "0.067 0.086 0.369") + " rg BT /F" + (bold ? 2 : 1) + " " + size + " Tf " + x.toFixed(1) + " " + y.toFixed(1) + " Td (" + bytes(s).replace(/[\\()]/g, "\\$&") + ") Tj ET"); }
    function lines(s, size, bold, room) {
      var all = [], line = "";
      s.split(/\s+/).forEach(function (w) {
        while (wide(w, size, bold) > room) { var n = w.length; while (wide(w.slice(0, n), size, bold) > room) n--; if (line) all.push(line); line = ""; all.push(w.slice(0, n)); w = w.slice(n); }
        if (line && wide(line + " " + w, size, bold) > room) { all.push(line); line = w; } else line = line ? line + " " + w : w;
      });
      return line ? all.concat(line) : all;
    }
    function text(s, size, bold, x, ink) { lines(s, size, bold, R - x).forEach(function (l) { put(x, y, l, size, bold, ink); y -= size * 1.32; }); }
    function own(box, what) { var e = box.querySelector(":scope > " + what + "[lang=" + lang + "]"); return e ? e.textContent.trim() : ""; }
    var name = document.getElementById("c-name").value.trim(), say = document.getElementById("c-say"), blue = "0.11 0.153 0.769";
    text(own(document.querySelector(".v-check-top"), "h2"), 20, true, L);
    y -= 4;
    text(t("Data: ", "Datos: ") + (name.slice(0, 240) || "_".repeat(60)), 10.5, false, L);
    text(t("Checked on: ", "Comprobado el: ") + new Date().toLocaleDateString(lang === "es" ? "es-ES" : "en-GB", { day: "numeric", month: "long", year: "numeric" }), 10.5, false, L);
    document.querySelectorAll(".v-check fieldset").forEach(function (f, k) {
      y -= 10;
      text(own(f.querySelector("legend"), "span"), 14, true, L);
      text(k ? t("Filled: checked that it is not there.", "Relleno: se ha comprobado que no está.") : t("Filled: checked that it is there.", "Relleno: se ha comprobado que está."), 9, false, L);
      f.querySelectorAll("li").forEach(function (li) {
        var on = li.querySelector("input").checked, box = li.querySelector("label > span"), title = own(box, "strong"), must = own(box, "em");
        y -= 3;
        out.push(blue + " RG " + blue + " rg 1.2 w " + L + " " + (y - 1) + " 15 9 re " + (on ? "B" : "S"));
        put(L + 24, y, title, 10.5, true);
        if (must) put(L + 32 + wide(title, 10.5, true), y, must, 8.5, false, blue);
        y -= 12.5;
        text(own(box, "span"), 9, false, L + 24);
      });
    });
    y -= 16;
    text(say.firstChild.textContent, 13, true, L);
    text(say.lastChild.textContent, 10, false, L);
    put(L, 34, "https://pablosancheznunez.com/datareuseR/#checklist", 8.5, false);
    var body = out.join("\n"), title = bytes(t("Checklist to reuse data", "Hoja de verificaci\u00f3n para reutilizar datos"));
    var parts = ["<</Type/Catalog/Pages 2 0 R/Lang(" + lang + ")/ViewerPreferences<</DisplayDocTitle true>>>>", "<</Type/Pages/Kids[3 0 R]/Count 1>>",
      "<</Type/Page/Parent 2 0 R/MediaBox[0 0 595 842]/Resources<</Font<</F1 4 0 R/F2 5 0 R>>>>/Contents 6 0 R>>",
      "<</Type/Font/Subtype/Type1/BaseFont/Helvetica/Encoding/WinAnsiEncoding>>", "<</Type/Font/Subtype/Type1/BaseFont/Helvetica-Bold/Encoding/WinAnsiEncoding>>",
      "<</Length " + body.length + ">>\nstream\n" + body + "\nendstream", "<</Title(" + title + ")>>"], file = "%PDF-1.4\n", at = [];
    parts.forEach(function (p, i) { at.push(file.length); file += (i + 1) + " 0 obj\n" + p + "\nendobj\n"; });
    var end = file.length;
    file += "xref\n0 " + (parts.length + 1) + "\n0000000000 65535 f \n" + at.map(function (n) { return String(n).padStart(10, "0") + " 00000 n \n"; }).join("") +
      "trailer\n<</Size " + (parts.length + 1) + "/Root 1 0 R/Info 7 0 R>>\nstartxref\n" + end + "\n%%EOF\n";
    return new Blob([Uint8Array.from(file, function (c) { return c.charCodeAt(0); })], { type: "application/pdf" });
  }
  document.getElementById("c-pdf").onclick = function () {
    var a = document.createElement("a");
    a.href = URL.createObjectURL(sheet());
    a.download = t("data-checklist.pdf", "hoja-de-verificacion.pdf");
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(function () { URL.revokeObjectURL(a.href); }, 60000);
  };
  document.getElementById("c-clear").onclick = function () {
    document.querySelectorAll(".v-check li input").forEach(function (b) { b.checked = false; });
    document.getElementById("c-name").value = "";
    judge();
  };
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

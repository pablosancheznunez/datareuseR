// The front page: one table that changes with each step, a question in each one, and
// the sheet to assess some data, which is written and saved here, without any service.
document.addEventListener("DOMContentLoaded", function () {
  "use strict";
  var hero = document.getElementById("verbs");
  if (!hero) return;
  var root = document.documentElement, lang = "en", now = "check", said = {}, start = false;
  function $(k) { return document.getElementById(k); }
  function all(q, box) { return Array.from((box || document).querySelectorAll(q)); }
  function t(en, es) { return lang === "es" ? es : en; }
  function own(box, tag) { var e = box.querySelector(tag + "[lang=" + lang + "]"); return e ? e.textContent.trim() : ""; }

  function show(k) {
    now = k;
    if (start) try { history.replaceState(null, "", "#" + k); } catch (e) { /* the address stays as it was */ }
    all(".v-b").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.verb === k); });
    all(".v-cap").forEach(function (c) { c.hidden = c.id !== "v-" + k; });
    $("v-said").textContent = "";
    var a = said[k], cap = $("v-" + k);
    all(".v-op", cap).forEach(function (b, j) {
      b.setAttribute("aria-pressed", j === a);
      b.classList.toggle("ok", a !== undefined && j === +cap.querySelector(".v-ask").dataset.ok);
    });
    all(".v-re", cap).forEach(function (p, j) { p.hidden = j !== a; });
    all(".v-next", cap).forEach(function (b) { b.hidden = a === undefined; });
  }
  // The words that the site builder writes only in English.
  var words = {
    "Assessment sheet": "Hoja de verificación", "Learn": "Aprender", "Reference": "Funciones",
    "A complete example": "Un caso completo, en inglés", "Un caso completo (Spanish)": "Un caso completo", "Exercises with solutions (Spanish)": "Ejercicios con soluciones", "What changed in each version": "Cambios de cada versión, en inglés",
    "Links": "Enlaces", "Browse source code": "Ver el código", "Report a bug": "Avisar de un error", "Open the application": "Abrir la aplicación",
    "License": "Licencia", "Full license": "Licencia completa", "+ file": "+ archivo", "Community": "Comunidad", "Contributing guide": "Cómo colaborar",
    "Citation": "Cita", "Citing datareuseR": "Cómo citar datareuseR", "Developers": "Autoría", "Author, maintainer, copyright holder": "Autoría, mantenimiento y derechos", "More about authors...": "Más sobre la autoría",
    "Developed by Pablo Sánchez-Núñez.": "Desarrollado por Pablo Sánchez-Núñez.", "Site built with": "Web hecha con"
  }, items = [];
  document.querySelectorAll(".navbar,.template-home aside,footer").forEach(function (box) {
    var walk = document.createTreeWalker(box, NodeFilter.SHOW_TEXT), n;
    while ((n = walk.nextNode())) { var k = n.nodeValue.trim(); if (words[k]) items.push([n, n.nodeValue, n.nodeValue.replace(k, words[k])]); }
  });
  var search = $("search-input"), langs = document.querySelector(".v-lang"), nav = document.querySelector(".navbar>.container");
  if (nav) nav.appendChild(langs);
  function speak(l) {
    items.forEach(function (z) { z[0].nodeValue = l === "es" ? z[2] : z[1]; });
    if (search) { search.placeholder = l === "es" ? "Buscar" : "Search"; search.setAttribute("aria-label", l === "es" ? "Buscar en la web, en inglés" : "Search this site"); }
    lang = l;
    root.setAttribute("data-l", l);
    root.lang = l;
    all("option[data-en]").forEach(function (o) { o.textContent = o.dataset[l]; });
    all(".v-lang button").forEach(function (b) { b.setAttribute("aria-pressed", b.dataset.lang === l); });
    show(now);
    judge();
  }

  // The sheet. What is written stays in this browser.
  var fields = all(".v-check :is(input,textarea,select)"), points = all(".crit>li");
  function val(id) { return $(id).value.trim(); }
  function doc() { return $("c-kind").value === "doc"; }
  // The words of a criterion: those of the data or those of a document.
  function part(li) { return li.querySelector(doc() ? ".k-doc" : ".k-data") || li; }
  function read() {
    return points.map(function (li) { var k = li.dataset.k; return { k: k, name: own(part(li), "h3"), text: val("c-a-" + k), says: $("c-j-" + k).value }; });
  }
  // What does not fit: answers without evidence, or a decision against them.
  function pending() {
    var p = read(), d = $("c-decision").value, out = [];
    function names(f) { return p.filter(f).map(function (z) { return z.name; }).join(", "); }
    function add(en, es, list) { if (list === undefined || list) out.push(t(en, es) + (list ? ": " + list + "." : "")); }
    if (!val("c-question")) add("Write the question first: whether the information is suitable depends on it.", "Formula primero la pregunta: la adecuación de la información depende de ella.");
    if (!all("[id^=c-u-]").some(function (b) { return b.checked; })) add("State the intended use.", "Indica el uso previsto.");
    add("Not judged yet", "Sin valorar", names(function (z) { return !z.says; }));
    add("Judged without evidence", "Valorados sin pruebas", names(function (z) { return z.says && z.says !== "gone" && !z.text; }));
    if (!d) add("The decision is missing.", "Falta la decisión.");
    if (d && d !== "no") {
      add("You decide to reuse the information, but you have marked as not suitable", "Has decidido reutilizar la información, pero has marcado como no adecuado", names(function (z) { return z.says === "no"; }));
      add("Ask the publisher before going on, because it is not stated", "Pregunta a quien publica la información antes de seguir, porque no consta", names(function (z) { return z.says === "gone" && (z.k === "licence" || z.k === "people"); }));
    }
    if (d === "yes") add("You see no limits, but there are conditions or things not stated in", "No has indicado límites, pero hay condiciones o información que no consta en", names(function (z) { return z.says === "if" || z.says === "gone"; }));
    if (d === "no" && !p.some(function (z) { return z.says && z.says !== "yes"; })) add("You decide not to reuse the information, but no criterion explains it.", "Has decidido no reutilizar la información, pero ningún criterio lo explica.");
    if (d && !val("c-reasons")) add("The decision has no reasons.", "La decisión no está justificada.");
    return out;
  }
  function judge() {
    document.querySelector(".v-check").classList.toggle("doc", doc());
    var out = pending(), say = $("c-say"), b = document.createElement("strong");
    say.textContent = "";
    say.className = "v-verdict" + (out.length ? "" : " yes");
    b.textContent = out.length ? t("Still pending", "Queda pendiente") : t("The assessment is complete", "La verificación está completa");
    say.appendChild(b);
    var box = document.createElement(out.length ? "ul" : "p");
    if (out.length) out.forEach(function (s) { box.appendChild(document.createElement("li")).textContent = s; });
    else box.textContent = t("All the criteria have an answer and the decision is consistent with them. The strength of the evidence is for the author and the readers to judge.", "Todos los criterios tienen respuesta y la decisión es coherente con ellos. La solidez de las pruebas debe valorarla quien firma la verificación y quien la lee.");
    say.appendChild(box);
  }
  function keep() {
    var o = {};
    fields.forEach(function (f) { var v = f.type === "checkbox" ? f.checked : f.value; if (v) o[f.id] = v; });
    try { if (Object.keys(o).length) localStorage.setItem("dr-sheet", JSON.stringify(o)); else localStorage.removeItem("dr-sheet"); } catch (e) { /* not kept */ }
  }
  function fill(o) { fields.forEach(function (f) { if (f.type === "checkbox") f.checked = !!o[f.id]; else f.value = o[f.id] || ""; }); }
  try { fill(JSON.parse(localStorage.getItem("dr-sheet") || "{}")); } catch (e) { /* nothing kept */ }
  var wait;
  document.querySelector(".v-check").addEventListener("input", function () { keep(); clearTimeout(wait); wait = setTimeout(judge, 400); });

  // The sheet as a PDF, page by page. Without answers it has lines to write on.
  function sheet() {
    var pages = [], out, y, pen = document.createElement("canvas").getContext("2d"), L = 56, R = 539, blue = "0.11 0.153 0.769", grey = "0.333 0.333 0.333";
    var signs = { "\u20ac": 128, "\u2026": 133, "\u2018": 145, "\u2019": 146, "\u201c": 147, "\u201d": 148, "\u2022": 149, "\u2013": 150, "\u2014": 151 };
    function page() { out = []; pages.push(out); y = 780; }
    function room(n) { if (y - n < 62) page(); }
    function bytes(s) { return Array.from(s).map(function (c) { var k = c.charCodeAt(0); return signs[c] ? String.fromCharCode(signs[c]) : c.length > 1 || k > 255 || k < 32 ? "?" : c; }).join(""); }
    function esc(s) { return bytes(s).replace(/[\\()]/g, "\\$&"); }
    function wide(s, size, bold) { pen.font = (bold ? "bold " : "") + size + "px Helvetica, Arial, sans-serif"; return pen.measureText(s).width; }
    function put(o, x, y, s, size, bold, ink) { o.push((ink || "0.067 0.067 0.067") + " rg BT /F" + (bold ? 2 : 1) + " " + size + " Tf " + x.toFixed(1) + " " + y.toFixed(1) + " Td (" + esc(s) + ") Tj ET"); }
    function rule(h, ink) { out.push((ink || "0.067 0.067 0.067") + " RG " + h + " w " + L + " " + y.toFixed(1) + " m " + R + " " + y.toFixed(1) + " l S"); }
    function lines(s, size, bold) {
      var got = [], line = "";
      s.split(/\s+/).forEach(function (w) {
        while (wide(w, size, bold) > R - L) { var n = w.length; while (wide(w.slice(0, n), size, bold) > R - L) n--; if (line) got.push(line); line = ""; got.push(w.slice(0, n)); w = w.slice(n); }
        if (line && wide(line + " " + w, size, bold) > R - L) { got.push(line); line = w; } else line = line ? line + " " + w : w;
      });
      return line ? got.concat(line) : got;
    }
    function text(s, size, bold, ink) { s.normalize("NFC").split("\n").forEach(function (z) { lines(z, size, bold).forEach(function (l) { room(size); put(out, L, y, l, size, bold, ink); y -= size * 1.38; }); }); }
    function answer(s, n) { if (s) return text(s, 10.5, false); for (; n > 0; n--) { y -= 9; room(4); rule(0.5, "0.7 0.7 0.7"); y -= 11; } }
    function label(s, v) { text(s, 9, true, grey); answer(v, 1); y -= 6; }
    function chosen(id) { var f = $(id); return f.value ? f.selectedOptions[0].textContent : ""; }
    // Empty boxes to tick by hand.
    function boxes(list) {
      var x = L;
      room(12);
      list.forEach(function (s) {
        var w = wide(s, 10, false) + 14;
        if (x > L && x + w > R) { x = L; y -= 17; room(12); }
        out.push("0.067 0.067 0.067 RG 0.8 w " + x.toFixed(1) + " " + (y - 1).toFixed(1) + " 8.5 8.5 re S");
        put(out, x + 14, y, s, 10, false);
        x += w + 16;
      });
      y -= 17;
    }
    function options(id) { return all("option", $(id)).slice(1).map(function (o) { return o.textContent; }); }
    var blank = !fields.some(function (f) { return f.id === "c-kind" ? false : f.type === "checkbox" ? f.checked : f.value.trim(); });
    var title = doc() ? t("Assessment of a document for reuse", "Verificación de un documento para su reutilización") : t("Assessment of data for reuse", "Verificación de datos para su reutilización");
    page();
    text(title, 20, true);
    y += 6; rule(2.5); y -= 20;
    label(doc() ? t("Document", "Documento") : t("Data", "Datos"), val("c-data"));
    label(t("Question", "Pregunta que se quiere responder"), val("c-question"));
    var uses = all("[id^=c-u-]").filter(function (b) { return blank || b.checked; }).map(function (b) { return own(b.parentNode, "span"); }), doing = t("Intended use", "Uso previsto");
    if (blank) { text(doing, 9, true, grey); y -= 3; boxes(uses); y -= 4; } else label(doing, uses.join("; "));
    if (blank || val("c-by")) label(t("Assessed by", "Quién hace la verificación"), val("c-by"));
    label(t("Date", "Fecha"), blank ? "" : new Date().toLocaleDateString(lang === "es" ? "es-ES" : "en-GB", { day: "numeric", month: "long", year: "numeric" }));
    points.forEach(function (li, i) {
      var k = li.dataset.k, says = chosen("c-j-" + k);
      room(blank ? 168 : 105);
      y -= 4; rule(0.75); y -= 19;
      text((i + 1) + ". " + own(part(li), "h3"), 13, true);
      text(own(part(li), "p:not(.where)"), 9.5, false, grey);
      if (blank) text(own(part(li), ".where"), 9, false, grey);
      y -= 4;
      answer(val("c-a-" + k), blank ? 4 : 1);
      y -= 2;
      room(12);
      if (blank) boxes(options("c-j-" + k));
      else text(t("Judgement: ", "Valoración: ") + (says || t("not judged", "sin valorar")), 10.5, !!says, says ? blue : grey);
      y -= 6;
    });
    room(120);
    y -= 4; rule(2.5); y -= 22;
    text(t("Decision", "Decisión"), 14, true);
    text(t("Can it be reused for this purpose? ", "¿Se puede reutilizar para este fin? ") + (blank ? "" : chosen("c-decision") || t("Not decided", "Sin decidir")), 10.5, !blank);
    if (blank) { y -= 3; boxes(options("c-decision")); }
    y -= 4;
    label(t("Reasons and limits", "Razones y límites"), val("c-reasons"));
    if (blank) answer("", 4);
    var left = pending();
    if (!blank && left.length) { room(50); text(t("Still pending", "Queda pendiente"), 10.5, true); left.forEach(function (s) { text("\u2022 " + s, 9.5, false); }); }
    pages.forEach(function (o, i) { put(o, L, 34, "https://pablosancheznunez.com/datareuseR/#checklist", 8, false, grey); put(o, R - 24, 34, (i + 1) + " / " + pages.length, 8, false, grey); });

    var n = pages.length, parts = ["<</Type/Catalog/Pages 2 0 R/Lang(" + lang + ")/ViewerPreferences<</DisplayDocTitle true>>>>",
      "<</Type/Pages/Kids[" + pages.map(function (o, i) { return (6 + 2 * i) + " 0 R"; }).join(" ") + "]/Count " + n + ">>",
      "<</Type/Font/Subtype/Type1/BaseFont/Helvetica/Encoding/WinAnsiEncoding>>", "<</Type/Font/Subtype/Type1/BaseFont/Helvetica-Bold/Encoding/WinAnsiEncoding>>",
      "<</Title(" + esc(title) + ")>>"], file = "%PDF-1.4\n", at = [];
    pages.forEach(function (o, i) {
      var body = o.join("\n");
      parts.push("<</Type/Page/Parent 2 0 R/MediaBox[0 0 595 842]/Resources<</Font<</F1 3 0 R/F2 4 0 R>>>>/Contents " + (7 + 2 * i) + " 0 R>>", "<</Length " + body.length + ">>\nstream\n" + body + "\nendstream");
    });
    parts.forEach(function (p, i) { at.push(file.length); file += (i + 1) + " 0 obj\n" + p + "\nendobj\n"; });
    var end = file.length;
    file += "xref\n0 " + (parts.length + 1) + "\n0000000000 65535 f \n" + at.map(function (z) { return String(z).padStart(10, "0") + " 00000 n \n"; }).join("") +
      "trailer\n<</Size " + (parts.length + 1) + "/Root 1 0 R/Info 5 0 R>>\nstartxref\n" + end + "\n%%EOF\n";
    return new Blob([Uint8Array.from(file, function (c) { return c.charCodeAt(0); })], { type: "application/pdf" });
  }
  $("c-pdf").onclick = function () {
    var a = document.createElement("a");
    a.href = URL.createObjectURL(sheet());
    a.download = t("reuse-assessment.pdf", "hoja-de-verificacion.pdf");
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(function () { URL.revokeObjectURL(a.href); }, 60000);
  };
  $("c-clear").onclick = function () {
    if (!window.confirm(t("Delete everything written in the sheet?", "¿Borrar todo lo escrito en la hoja?"))) return;
    fill({});
    keep();
    judge();
  };

  all(".v-b").forEach(function (b) { b.onclick = function () { show(b.dataset.verb); }; });
  all(".v-cap").forEach(function (c) {
    var k = c.id.slice(2);
    all(".v-op", c).forEach(function (b, j) {
      b.onclick = function () {
        said[k] = j;
        show(k);
        $("v-said").textContent = own(all(".v-re", c)[j], "span");
      };
    });
    all("button.v-next", c).forEach(function (b) {
      b.onclick = function () {
        show(b.dataset.verb);
        $("v-" + b.dataset.verb).querySelector("details").open = true;
        $("q-" + b.dataset.verb).focus({ preventScroll: true });
        if (document.querySelector(".steps").getBoundingClientRect().top < 60) document.querySelector(".steps").scrollIntoView({ block: "center" });
      };
    });
  });
  all(".v-lang button").forEach(function (b) {
    b.onclick = function () { try { localStorage.setItem("dr-lang", b.dataset.lang); } catch (e) { /* not kept */ } speak(b.dataset.lang); };
  });
  var kept = null, asked = location.hash.slice(1);
  try { kept = localStorage.getItem("dr-lang"); } catch (e) { /* not kept */ }
  if ($("v-" + asked) && asked !== "said") now = asked;
  speak(kept === "es" || kept === "en" ? kept : /^(es|ca|gl|eu)/i.test(navigator.language || "") ? "es" : "en");
  start = true;
});

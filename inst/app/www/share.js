// The figures of the people, in the part of the application to share data.
(function () {
  "use strict";
  var working = false;
  function plaza(m) {
    var box = document.getElementById("plaza"), all = document.createDocumentFragment();
    (m.groups || []).forEach(function (g) {
      var e = document.createElement("span"), many = Math.min(g.n, 400);
      e.className = g.n < m.k ? "g out" : "g";
      e.style.gridTemplateColumns = "repeat(" + Math.ceil(Math.sqrt(many * 1.6)) + ",auto)";
      e.dataset.tip = g.label + (g.n > 1 ? " (" + g.n + " " + m.tip + ")" : "");
      for (var i = 0; i < many; i++) e.appendChild(document.createElement("i"));
      all.appendChild(e);
    });
    box.setAttribute("aria-hidden", "true");
    box.replaceChildren(all);
    hide();
  }
  var tip;
  function hide() { if (tip) tip.hidden = true; }
  document.addEventListener("mousemove", function (ev) {
    var g = ev.target.closest && ev.target.closest("#plaza .g");
    if (!g) return hide();
    if (!tip) { tip = document.createElement("div"); tip.className = "who-tip"; document.body.appendChild(tip); }
    tip.textContent = g.dataset.tip;
    tip.hidden = false;
    tip.style.left = Math.max(8, Math.min(ev.clientX + 14, window.innerWidth - tip.offsetWidth - 8)) + "px";
    tip.style.top = Math.max(8, ev.clientY - tip.offsetHeight - 12) + "px";
  });

  window.addEventListener("beforeunload", function (ev) { if (working) ev.preventDefault(); });
  $(function () {
    window.Shiny.addCustomMessageHandler("plaza", plaza);
    window.Shiny.addCustomMessageHandler("inputs", function (m) { for (var k in m) window.Shiny.setInputValue(k, m[k]); });
    window.Shiny.addCustomMessageHandler("work", function (m) { working = m; });
  });
})();

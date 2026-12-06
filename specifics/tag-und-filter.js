<script>
/* Mehrfachauswahl (UND) fuer die Kategorien/Tags im Quarto-Listing der Startseite.
   Aktiv nur, wenn die Checkbox "Tags kombinieren (UND)" gesetzt ist; sonst
   verhaelt sich die Seite wie gewohnt (ein Tag pro Klick). */
window.addEventListener("DOMContentLoaded", function () {
  var catBox = document.querySelector(".quarto-listing-category");
  if (!catBox || !document.querySelector("#listing-listing .list")) return;

  var selected = [];                       // ausgewaehlte Tags (dekodiert)
  var decode = function (b64) { return decodeURIComponent(atob(b64)); };
  var list = function () {
    return window["quarto-listings"] && window["quarto-listings"]["listing-listing"];
  };

  // Checkbox einfuegen
  var label = document.createElement("label");
  label.className = "tag-und-switch";
  label.innerHTML = '<input type="checkbox" id="tag-und"> Tags kombinieren (UND)';
  catBox.parentNode.insertBefore(label, catBox);
  var box = label.querySelector("input");

  function apply() {
    var l = list();
    if (!l) return;
    catBox.querySelectorAll(".category").forEach(function (el) {
      var cat = decode(el.getAttribute("data-category"));
      el.classList.toggle("active", selected.length === 0 ? cat === "" : selected.indexOf(cat) >= 0);
    });
    if (selected.length === 0) { l.filter(); return; }
    l.filter(function (item) {
      var c = item.values().categories;
      if (!c) return false;
      var cats = decode(c).split(",");
      return selected.every(function (t) { return cats.indexOf(t) >= 0; });
    });
  }

  box.addEventListener("change", function () {
    if (!box.checked) { selected = []; apply(); }
  });

  // Capture-Phase: laeuft vor dem Quarto-Handler
  document.addEventListener("click", function (ev) {
    var el = ev.target.closest && ev.target.closest(".quarto-listing-category .category");
    if (!el) return;
    var cat = decode(el.getAttribute("data-category"));
    if (cat === "") { selected = []; return; }           // "All": Standardverhalten
    if (!box.checked) return;                            // Einzelauswahl wie bisher
    ev.stopImmediatePropagation();
    var i = selected.indexOf(cat);
    if (i >= 0) selected.splice(i, 1); else selected.push(cat);
    apply();
  }, true);
});
</script>
<style>
.tag-und-switch { display: block; margin: .5rem 0; font-size: .9rem; cursor: pointer; }
.tag-und-switch input { margin-right: .35rem; }
</style>

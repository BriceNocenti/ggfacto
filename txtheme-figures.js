// PURPOSE: inline a txtheme chart's SVG in a pkgdown page, so that its colours follow the light-switch.
// ROLE: the pkgdown twin of _extensions/txtheme/figures.lua, which pkgdown cannot run (it has no
//   Lua filter). Shipped as a pkgdown asset and pulled in by inst/pkgdown/BS5/templates/in-header.html.
//   A chunk drawn under txtheme::tx_knitr_figures() (or a file written by tx_save_svg()) is an SVG
//   whose colours are `var(--tx-fig-*, #literal)`, marked `class="tx-fig"` on its root; pkgdown shows
//   it as an <img>, which inherits no custom property and so keeps the light literals. This script
//   fetches each SVG image and puts the MARKED ones in the page itself, where they read the
//   `--tx-fig-*` properties that extra.scss declares under `html[data-bs-theme="dark"]`.
//
// KEY CONSTRAINTS:
//   - fetch() needs a served page: a site opened from disk (file:) keeps its <img>, light and
//     readable on white -- the script does nothing there rather than fail.
//   - An unmarked SVG (a logo, a badge) is fetched and left alone: it was drawn for one ground.
//   - The <img>'s alternative text becomes the inline SVG's aria-label, so a screen reader keeps it.
//   - Clip ids are already unique per file (tx_save_svg() / the knitr hook prefix them): two charts
//     of one size inlined in one page do not clip each other.
// See: dev/design.md section 8.7.
(function () {
  if (!/^https?:$/.test(location.protocol) || !window.fetch || !window.DOMParser) return;

  function inline(img) {
    fetch(img.currentSrc || img.src)
      .then(function (r) { return r.ok ? r.text() : Promise.reject(r.status); })
      .then(function (text) {
        var svg = new DOMParser().parseFromString(text, "image/svg+xml").documentElement;
        if (!svg || svg.nodeName !== "svg" || !svg.classList.contains("tx-fig")) return;
        svg = document.importNode(svg, true);
        svg.setAttribute("role", "img");
        var alt = img.getAttribute("alt");
        if (alt) svg.setAttribute("aria-label", alt);
        // DESIGN: the chart keeps its own size and never grows wider than the column -- the rule an
        //   <img> gets from pkgdown, written inline because no txtheme stylesheet is sure to be there.
        svg.style.display = "block";
        svg.style.maxWidth = "100%";
        svg.style.height = "auto";
        img.replaceWith(svg);
      })
      .catch(function () { /* left as an image: still readable, in light colours */ });
  }

  function run() {
    document.querySelectorAll('img[src$=".svg"]').forEach(inline);
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", run);
  else run();
})();

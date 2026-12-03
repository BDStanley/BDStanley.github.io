// The apps' layout for benstanley.eu (Ben's house style, APPS.md): the tab row,
// ribbon and status bar are drawn by the theme's partials (site-nav.html,
// site-footer.html); this script finishes them for each page.
//
//  - marks the tab of the section a page belongs to (sub-pages included);
//  - moves a page's own ribbon groups (.page-ribbon > .grp) into the ribbon in
//    place of the default ones, and its status note (.page-status) into the
//    status bar, so a page keeps its controls in its own source;
//  - wires the ribbon's filters and sort orders (data-filter / data-sort) and
//    view switch (data-set-view);
//  - measures the tab row, ribbon and status bar so an analysis app's frame
//    fills the space between them (--chrome in css/95_shell.css).
(() => {
  const path = location.pathname.replace(/index\.html$/, "");

  // ---- The active tab --------------------------------------------------------
  const tabs = [...document.querySelectorAll("#tabrow a:not(.brand)")];
  tabs.forEach(a => a.classList.add("tab"));
  if (!tabs.some(a => a.classList.contains("active"))) {
    const section =
      path === "/" ? "/" :
      /\/pages\/teaching\//.test(path) ? "teaching" :
      /\/pages\/(polish-political-analyses\/|pooling-the-poles)/.test(path) ? "polish-political-analyses" :
      /\/pages\/(citation|policy|media)-reach/.test(path) ? "publications" : null;
    const hit = section && tabs.find(a => section === "/" ? a.classList.contains("tab-home")
      : new URL(a.href).pathname.endsWith(`/${section}.html`));
    if (hit) { hit.classList.add("active"); hit.setAttribute("aria-current", "page"); }
  }

  // ---- A page's own ribbon and status note -----------------------------------
  const ribbon = document.getElementById("ribbon");
  const own = document.querySelector(".page-ribbon");
  if (ribbon && own) {
    ribbon.querySelectorAll(".grp-default").forEach(g => g.remove());
    [...own.children].forEach(g => ribbon.appendChild(g));
    own.remove();
  }
  const note = document.querySelector(".page-status");
  const slot = document.querySelector("#status .st-page");
  if (note && slot) { slot.append(...note.childNodes); note.remove(); }
  if (document.querySelector(".embed-frame--app")) document.documentElement.classList.add("has-app");

  // ---- Filters and sort orders -----------------------------------------------
  // A filter: buttons with data-filter="<key>" and data-value; "all" shows
  // everything. Items carry data-<key>="v1 v2"; a [data-filter-section] whose
  // items are all hidden is hidden too.
  const pressed = (btns, b) => btns.forEach(x => x.setAttribute("aria-pressed", x === b ? "true" : "false"));
  const groups = {};
  document.querySelectorAll("[data-filter]").forEach(b => (groups[b.dataset.filter] ??= []).push(b));
  Object.entries(groups).forEach(([key, btns]) => btns.forEach(b => b.addEventListener("click", () => {
    pressed(btns, b);
    const v = b.dataset.value;
    document.querySelectorAll(`[data-${key}]`).forEach(el => {
      if (el.matches("[data-filter]")) return;
      el.hidden = v !== "all" && !el.dataset[key].split(" ").includes(v);
    });
    document.querySelectorAll("[data-filter-section]").forEach(sec => {
      sec.hidden = ![...sec.querySelectorAll(`[data-${key}]`)].some(el => !el.hidden);
    });
  })));
  // A sort: buttons with data-sort="<key>" (or "default"); every [data-sortable]
  // list orders its children by data-<key>, largest first, or back to source order.
  const sorts = [...document.querySelectorAll("[data-sort]")];
  document.querySelectorAll("[data-sortable]").forEach(list =>
    [...list.children].forEach((li, i) => (li.dataset.order = i)));
  sorts.forEach(b => b.addEventListener("click", () => {
    pressed(sorts, b);
    const key = b.dataset.sort;
    document.querySelectorAll("[data-sortable]").forEach(list => {
      const items = [...list.children];
      items.sort((x, y) => key === "default" ? x.dataset.order - y.dataset.order
        : (Number(y.dataset[key]) || 0) - (Number(x.dataset[key]) || 0) || x.dataset.order - y.dataset.order);
      list.append(...items);
    });
  }));

  // ---- A page with two views (Teaching course pages) -------------------------
  // Buttons with data-set-view switch the data-view of the page's [data-view]
  // container; the choice is remembered, as on the Netlify teaching site.
  const viewed = document.querySelector(".desk[data-view]");
  const viewBtns = [...document.querySelectorAll("[data-set-view]")];
  if (viewed && viewBtns.length) {
    const setView = v => {
      viewed.dataset.view = v;
      viewBtns.forEach(b => b.setAttribute("aria-pressed", b.dataset.setView === v ? "true" : "false"));
    };
    try { if (localStorage.getItem("landing-view") === "session") setView("session"); } catch (e) {}
    viewBtns.forEach(b => b.addEventListener("click", () => {
      setView(b.dataset.setView);
      try { localStorage.setItem("landing-view", b.dataset.setView); } catch (e) {}
    }));
  }

  // ---- Room for an app frame -------------------------------------------------
  const fit = () => {
    const top = document.querySelector(document.documentElement.dataset.public ? ".public-topbar" : "#app-top");
    const st = document.getElementById("status");
    document.documentElement.style.setProperty("--chrome",
      ((top ? top.offsetHeight : 0) + (st ? st.offsetHeight : 0)) + "px");
  };
  fit();
  addEventListener("resize", fit);
})();

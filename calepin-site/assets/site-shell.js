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

  // ---- An analysis page's ribbon ---------------------------------------------
  // Under polish-political-analyses (not in the ?public view, which has no
  // ribbon): "All analyses", the Polling tracker's pages, and the app's own
  // View switch, drawn here as the site's segmented buttons. A click goes to
  // the app's (now hidden) button, and the ribbon follows the app's state.
  // An app's switch is found by aria-label="View", or a label reading "View".
  const frame = document.querySelector("iframe.embed-frame--app");
  const ribbonEl = document.getElementById("ribbon");
  if (frame && ribbonEl && !document.documentElement.dataset.public &&
      /\/pages\/polish-political-analyses\//.test(path)) {
    document.documentElement.classList.add("analysis-ribbon");
    ribbonEl.querySelectorAll(".grp-default").forEach(g => g.remove());
    const group = (cap, el) => {
      const g = document.createElement("div"); g.className = "grp";
      const b = document.createElement("div"); b.className = "btns"; b.append(el);
      const c = document.createElement("div"); c.className = "cap"; c.textContent = cap;
      g.append(b, c); ribbonEl.append(g);
    };
    const home = document.createElement("a");
    home.className = "big";
    home.href = "/pages/polish-political-analyses.html";
    home.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true" class="ico-svg"><path d="M4 4h7v7H4zM13 4h7v7h-7zM4 13h7v7H4zM13 13h7v7h-7z"/></svg><span class="lbl">All analyses</span>';
    group("Analyses", home);

    const nav = document.querySelector(".tracker-nav");
    if (nav) {
      const s = document.createElement("div"); s.className = "seg"; s.setAttribute("role", "group"); s.setAttribute("aria-label", "Page");
      nav.querySelectorAll("a").forEach(x => {
        const a = x.cloneNode(true); a.className = x.classList.contains("on") ? "on" : ""; s.append(a);
      });
      group("Page", s);
    }

    const isView = (seg, d) => seg.getAttribute("aria-label") === "View" ||
      (seg.getAttribute("aria-labelledby") && (d.getElementById(seg.getAttribute("aria-labelledby")) || {}).textContent === "View");
    // The app may redraw its toolbar, so the switch is looked up afresh on every
    // click and change, matched by its buttons' text, and each copy is hidden.
    const findView = d => [...d.querySelectorAll(".seg")].find(s => isView(s, d));
    const hide = (v, d) => {
      const lab = v.getAttribute("aria-labelledby") && d.getElementById(v.getAttribute("aria-labelledby"));
      (v.closest(".ctl") || (lab && v.closest(".group")) || v).style.display = "none";
    };
    const on = ib => ib.getAttribute("aria-pressed") === "true" || ib.getAttribute("aria-selected") === "true";
    let tries = 0, obs = null;
    const hook = () => {
      let d = null;
      try { d = frame.contentDocument; } catch (e) { return; }
      const v = d && d.body && findView(d);
      if (!v) { if (tries++ < 75) setTimeout(hook, 200); return; }
      ribbonEl.querySelectorAll(".grp-view").forEach(g => g.remove());
      const s = document.createElement("div"); s.className = "seg"; s.setAttribute("role", "group"); s.setAttribute("aria-label", "View");
      const btns = [...v.querySelectorAll("button")].map(ib => {
        const b = document.createElement("button"); b.type = "button"; b.textContent = ib.textContent;
        b.addEventListener("click", () => {
          const cur = findView(d);
          const target = cur && [...cur.querySelectorAll("button")].find(x => x.textContent === b.textContent);
          if (target) target.click();
        });
        s.append(b); return b;
      });
      const sync = () => {
        const cur = findView(d);
        if (!cur) return;
        hide(cur, d);
        const pressed = [...cur.querySelectorAll("button")].filter(on).map(x => x.textContent);
        btns.forEach(b => b.setAttribute("aria-pressed", pressed.includes(b.textContent) ? "true" : "false"));
      };
      sync();
      if (obs) obs.disconnect();
      obs = new MutationObserver(sync);
      obs.observe(d.body, { subtree: true, childList: true, attributes: true, attributeFilter: ["aria-pressed", "aria-selected"] });
      group("View", s);
      ribbonEl.lastElementChild.classList.add("grp-view");
    };
    frame.addEventListener("load", () => { tries = 0; hook(); });
    hook();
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

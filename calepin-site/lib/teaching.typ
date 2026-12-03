// A Teaching course page, drawn as the course's landing page on the Netlify
// teaching site (https://bdstanley.netlify.app) is: the same panels and rows,
// from the same data. data/teaching.json is the Teaching repo's landing.json,
// copied by scripts/sync-teaching.py, which also writes one stub per course in
// pages/teaching/ calling course-page(slug). The page's own ribbon groups (View,
// In class, the course code) and status note are moved into place by
// assets/site-shell.js, which also switches the view and remembers it. Styles:
// "Teaching course pages" in themes/site-theme/css/95_shell.css.

#let course-page(slug) = {
  let model = json("/data/teaching.json")
  let c = model.courses.at(slug)
  let w = c.words
  let url(h) = if h.starts-with("http") { h } else { model.site + h }
  let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
  let icon(cls, d) = html.elem("svg", attrs: (class: cls, viewBox: "0 0 24 24", "aria-hidden": "true"), html.elem("path", attrs: (d: d)))
  let kind-icon = (
    slides: "M3 5h18v12H3zM12 17v3M8 20h8",
    handouts: "M6 3h9l4 4v14H6zM15 3v4h4M9 12h7M9 16h5",
    exercises: "M4 20l4-1 11-11-3-3L5 16zM14 7l3 3",
  )
  let chips(list) = if list.len() > 0 {
    el("span", "chips", list.map(((label, href)) => html.elem("a", attrs: (class: "chip", href: url(href)), label)).join())
  }
  let num(n) = el("span", "n", str(n))

  // One row of a by-type panel.
  let type-row(r) = if not r.released {
    el("div", "row soon")[#num(r.n)#el("span", "t", r.text)]
  } else if r.chips.len() > 0 {
    el("div", "row")[#num(r.n)#el("span", "t")[#html.elem("a", attrs: (href: url(r.href)), r.label)#chips(r.chips)]]
  } else {
    html.elem("a", attrs: (class: "row", href: url(r.href)))[#num(r.n)#el("span", "t", r.label)]
  }
  // A row of the Resources or Assessment panel.
  let extra-row(r) = if "subheading" in r {
    html.elem("h3", r.subheading)
  } else if "href" in r {
    html.elem("a", attrs: (class: "row", href: url(r.href)), el("span", "t", r.label))
  } else {
    el("div", "row", el("span", "t")[#r.label#chips(r.at("chips", default: ()))])
  }
  let panel(title, note, rows, cls: "panel") = html.elem("section", attrs: (class: cls))[
    #html.elem("h2")[#title#if note != "" { html.elem("small", note) }]
    #rows.join()
  ]
  let extra = c.extra.map(p => panel(p.title, "", p.rows.map(extra-row)))

  // The page's own ribbon groups and status note.
  el("div", "page-ribbon")[
    #el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": w.view))[
      #html.elem("button", attrs: (type: "button", "data-set-view": "type", "aria-pressed": "true"), w.by_type)
      #html.elem("button", attrs: (type: "button", "data-set-view": "session", "aria-pressed": "false"), w.by_session)
    ]]#el("div", "cap", w.view)]
    #if c.quiz or c.syllabus != none {
      el("div", "grp")[#el("div", "btns")[
        #if c.quiz { html.elem("a", attrs: (class: "big", href: model.site + "/vote"))[#icon("ico-svg", "M3 4h18v16H3zM7 16v-3M12 16V8M17 16v-5")#el("span", "lbl", w.quiz)] }
        #if c.syllabus != none { html.elem("a", attrs: (class: "big", href: url(c.syllabus)))[#icon("ico-svg", "M6 3h9l4 4v14H6zM15 3v4h4M9 12h7M9 16h7")#el("span", "lbl", w.syllabus)] }
      ]#el("div", "cap", w.in_class)]
    }
    #if c.info != none {
      el("div", "grp info")[#html.elem("div")[#html.elem("b", c.info.at(0)) · #c.info.at(1)]#el("div", "muted", c.info.at(2))]
    }
  ]
  el("span", "page-status")[#c.status.files#if c.status.next != none [ · #c.status.next]]

  html.elem("div", attrs: (class: "desk teach", "data-view": "type", lang: c.lang))[
    #el("div", "teach-head")[#html.elem("a", attrs: (href: "../teaching.html"))[← #w.courses]#html.elem("h1", c.title)]
    #el("div", "cols view-type")[
      #if c.empty != none {
        html.elem("section", attrs: (class: "panel"), el("p", "empty", c.empty))
      } else {
        (c.by_type.map(p => panel(p.title, p.note, p.rows.map(type-row))) + extra).join()
      }
    ]
    #el("div", "cols view-session")[
      #(c.sessions.map(s => {
        let eyebrow = el("div", "eyebrow")[#w.session #s.n]
        if not s.released {
          html.elem("section", attrs: (class: "panel session soon"))[#eyebrow#html.elem("h2", s.text)]
        } else {
          html.elem("section", attrs: (class: "panel session"))[
            #eyebrow#html.elem("h2", s.lesson)
            #s.rows.map(r => {
              let kicker = if r.kind == "exercises" { el("span", "k", r.word) }
              let ico = icon("ki", kind-icon.at(r.kind))
              if r.chips.len() > 0 {
                el("div", "row")[#ico#el("span", "t")[#kicker#html.elem("a", attrs: (href: url(r.href)), r.label)#chips(r.chips)]]
              } else {
                html.elem("a", attrs: (class: "row", href: url(r.href)))[#ico#el("span", "t")[#kicker#r.label]]
              }
            }).join()
          ]
        }
      }) + extra).join()
    ]
  ]
}

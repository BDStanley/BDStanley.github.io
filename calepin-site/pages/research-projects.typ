#set document(title: [Research projects])
#metadata((title: "Research projects")) <website-metadata>

// In the apps' layout (Ben's house style; themes/site-theme/css/95_shell.css),
// laid out like the Publications page: a side panel with the counts, and the
// projects in one panel, one row each (dates, title, funder, details, role).
// The page's own ribbon (.page-ribbon, moved into place by
// assets/site-shell.js) filters by current/previous and by role.
//
// Read straight from cv/cv.yml, the same source as the CV PDF: editing a
// project in the CV updates the CV and this page. Sections and order follow
// the CV (Current research projects, then Previous research projects). An
// entry's optional `url:` links its title here; the CV's timeline layout
// ignores it. The role (PI / Co-I) is read from the start of the description.
#let cv = yaml("/cv/cv.yml")

#let fmt-range(e) = {
  let s = str(e.at("start-date", default: ""))
  let en = if "end-date" in e { str(e.end-date) } else { "" }
  if en != "" and en != s { s + "–" + en } else { s }
}
#let role-of(desc) = {
  let d = lower(desc)
  if d.starts-with("principal investigator") { "pi" } else if d.starts-with("co-investigator") { "coi" } else { "other" }
}

// A section can have `entries:` empty/removed in cv.yml (-> none); such a
// section is left out.
#let groups = (
  (key: "projects_current", when: "current", short: "Current"),
  (key: "projects_previous", when: "previous", short: "Previous"),
).map(g => {
  let sec = cv.sections.find(x => x.key == g.key)
  let entries = if sec == none { () } else { sec.at("entries", default: ()) }
  if entries == none { entries = () }
  (..g, title: if sec == none { "" } else { sec.title }, entries: entries)
}).filter(g => g.entries.len() > 0)
#let all = groups.map(g => g.entries).flatten()
#let total = all.len()
#let n-role(r) = all.filter(e => role-of(e.at("description", default: "")) == r).len()

#let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
#let icon(d) = html.elem("svg", attrs: (class: "ico-svg", viewBox: "0 0 24 24", "aria-hidden": "true"), html.elem("path", attrs: (d: d)))
#let big(href, d, label, cls: "big") = html.elem("a", attrs: (class: cls, href: href))[#icon(d)#html.elem("span", attrs: (class: "lbl"))[#label]]
#let seg-button(attrs, label) = html.elem("button", attrs: (type: "button", ..attrs), label)
#let seg(label, key, opts) = el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": label))[
  #seg-button(("data-filter": key, "data-value": "all", "aria-pressed": "true"))[All]
  #for (v, t) in opts { seg-button(("data-filter": key, "data-value": v, "aria-pressed": "false"), t) }
]]#el("div", "cap")[#label]]

#el("div", "page-ribbon")[
  #seg("Show", "when", groups.map(g => (g.when, g.short)))
  #seg("Role", "role", (("pi", "Principal investigator"), ("coi", "Co-investigator")))
  #el("div", "grp")[#el("div", "btns")[
    #big("../cv/cv.pdf", "M12 4v11M7 10l5 5 5-5M5 20h14", "CV (PDF)", cls: "big primary")
  ]#el("div", "cap")[Download]]
]
#el("span", "page-status")[#total research projects]

#el("div", "desk desk-pubs")[
  #el("div", "side")[
    #el("section", "panel")[
      #el("div", "panel-title")[Projects]
      #for g in groups { html.elem("a", attrs: (class: "kv", href: "#" + g.key))[#html.elem("span")[#g.short]#html.elem("b")[#g.entries.len()]] }
      #el("div", "kv")[#html.elem("span")[As principal investigator]#html.elem("b")[#n-role("pi")]]
      #el("div", "kv")[#html.elem("span")[As co-investigator]#html.elem("b")[#n-role("coi")]]
    ]
  ]
  #el("section", "panel")[
    #el("div", "panel-title")[Research projects #html.elem("small")[#total projects]]
    #for g in groups {
      html.elem("div", attrs: (class: "pub-section", id: g.key, "data-filter-section": ""))[
        #html.elem("h3")[#g.title#el("span", "n")[#g.entries.len()]]
        #el("ol", "pubs rows")[
          #for e in g.entries {
            let desc = e.at("description", default: "").trim()
            let r = role-of(desc)
            html.elem("li", attrs: ("data-when": g.when, "data-role": r))[
              #el("span", "y")[#fmt-range(e)]
              #el("span", "t")[#if "url" in e { html.elem("a", attrs: (class: "ttl", href: e.url))[#e.title] } else { el("span", "ttl")[#e.title] }#el("span", "sub")[#e.at("institution", default: "")]#el("span", "det")[#desc]]
              #el("span", "c")[#if r == "pi" { el("span", "chip")[PI] } else if r == "coi" { el("span", "chip grey")[Co-I] }]
            ]
          }
        ]
      ]
    }
  ]
]

#set document(title: [Publications])
#metadata((title: "Publications")) <website-metadata>

// In the apps' layout (Ben's house style; themes/site-theme/css/95_shell.css):
// a side column with the citation counts and the list of sections, and the
// publications in one panel. The page's own ribbon (the .page-ribbon below,
// moved into place by assets/site-shell.js) filters the list by type, orders it
// newest first (the CV's order) or by citations, and links the three reach
// pages and the CV.

// Citations. Academic: Academic: the counts in data/citations.json, which scripts/update-citations.py
// refreshes from Scopus, Google Scholar and OpenAlex on every build. Policy:
// the totals in data/policy-reach.json (scripts/update-policy-reach.py), the
// policy documents from Sage Policy Profiles and the research from policy
// organisations in OpenAlex. Media: the totals in data/media-reach.json
// (scripts/update-media-reach.py), from Google News and Google Alerts.
// "Updated" is the most recent month; a source whose numbers are older (one a
// script couldn't read) names its own month. The OpenAlex line links to the
// Citation reach page (pages/citation-reach.typ), the Policy line to the Policy
// reach page (pages/policy-reach.typ) and the Media line to the Media reach
// page (pages/media-reach.typ); none of them is in the navigation bar.
// The Stanford–Elsevier line reads stanford_elsevier in data/citations.json,
// entered by hand once a year from the dataset's single-year table; it names
// its edition instead of a month, so it plays no part in "Updated".
#let cites = json("/data/citations.json")
#let scopus = cites.scopus
#let gs = cites.google_scholar
#let oa = cites.openalex
#let se = cites.stanford_elsevier
#let pr = json("/data/policy-reach.json")
#let policy = (as_of: pr.as_of.values().sorted().last(), ..pr.totals)
#let md = json("/data/media-reach.json")
#let media = (as_of: md.as_of, ..md.totals)
#let latest = (scopus, gs, oa, policy, media).map(s => s.as_of).sorted().last()
#let month(ym) = datetime(year: int(ym.slice(0, 4)), month: int(ym.slice(5, 7)), day: 1).display("[month repr:long] [year]")
#let when(s) = if s.as_of != latest [ (#month(s.as_of))]
// 4044 -> "4,044"
#let num(n) = {
  let s = str(n)
  let out = ""
  for (i, c) in s.clusters().enumerate() {
    if i > 0 and calc.rem(s.len() - i, 3) == 0 { out += "," }
    out += c
  }
  out
}
// 816 -> "816th", 1 -> "1st", 12 -> "12th"
#let ordinal(n) = {
  let suffix = if calc.rem(n, 100) in (11, 12, 13) { "th" } else {
    ("th", "st", "nd", "rd", "th", "th", "th", "th", "th", "th").at(calc.rem(n, 10))
  }
  num(n) + suffix
}

// ============================================================================
// Single source of truth: the CV. These lists are read straight from
// cv/cv.yml (the same file that builds cv/cv.pdf), so editing a publication in
// the CV updates the CV PDF *and* this page. Sections appear in the same order
// as in the CV (Monographs first), with the CV's own section titles.
//
// Entry strings use the academicv markup convention (`*...*` = bold, as in the
// CV); we additionally turn `doi:...` and bare URLs into clickable links.
// ============================================================================
#let cv = yaml("/cv/cv.yml")

#let render-entry(s) = {
  // bare URLs first (so the doi links injected below aren't reprocessed)
  let t = s.replace(regex("(https?://[^\s]+)"), m => {
    let u = m.captures.at(0)
    let tr = ""
    if u.ends-with(".") { tr = "."; u = u.slice(0, -1) }
    "#link(\"" + u + "\")" + tr
  })
  // then bare DOIs: doi:10.xxxx -> https://doi.org/10.xxxx
  t = t.replace(regex("doi:(10\.[^\s]+)"), m => {
    let d = m.captures.at(0)
    let tr = ""
    if d.ends-with(".") { tr = "."; d = d.slice(0, -1) }
    "#link(\"https://doi.org/" + d + "\")[doi:" + d + "]" + tr
  })
  eval(t, mode: "markup")
}

// OpenAlex's citation count at the end of each entry, before its full stop:
// "… doi:10.xxx (12 citations).", linked to OpenAlex's list of the works citing
// it; "(0 citations)", unlinked, when nothing cites it yet; and "(no citation
// count available)" when OpenAlex doesn't have the publication. From
// data/publication-citations.json (scripts/update-citations.py), keyed by the
// entry's DOI, or by the whole entry for those without one.
#let pub-cites = json("/data/publication-citations.json")
#let count-of(s) = {
  let m = s.match(regex("doi:(10\.[^\s]+)"))
  if m != none {
    pub-cites.by_doi.at(lower(m.captures.at(0).trim(".", at: end)), default: none)
  } else {
    pub-cites.by_entry.at(s, default: none)
  }
}
#let year-of(s) = {
  let m = s.match(regex("\b(19|20)\d{2}\b"))
  if m == none { "" } else { m.text }
}

#let pub-keys = ("monographs", "journal_articles", "book_chapters", "datasets")
#let short = (monographs: "Books", journal_articles: "Articles", book_chapters: "Chapters", datasets: "Datasets")
#let sections = cv.sections.filter(sec => pub-keys.contains(sec.key)).map(sec => {
  let entries = sec.at("entries", default: ())
  if entries == none { entries = () }
  (key: sec.key, title: sec.title, entries: entries)
}).filter(sec => sec.entries.len() > 0)
#let total = sections.map(sec => sec.entries.len()).sum(default: 0)

#let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
#let icon(d) = html.elem("svg", attrs: (class: "ico-svg", viewBox: "0 0 24 24", "aria-hidden": "true"), html.elem("path", attrs: (d: d)))
#let big(href, d, label, cls: "big") = html.elem("a", attrs: (class: cls, href: href))[#icon(d)#html.elem("span", attrs: (class: "lbl"))[#label]]
#let seg-button(attrs, label) = html.elem("button", attrs: (type: "button", ..attrs), label)

// The page's own ribbon groups and status note (moved into place by site-shell.js).
#el("div", "page-ribbon")[
  #el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": "Show"))[
    #seg-button(("data-filter": "type", "data-value": "all", "aria-pressed": "true"))[All]
    #for sec in sections { seg-button(("data-filter": "type", "data-value": sec.key, "aria-pressed": "false"), short.at(sec.key)) }
  ]]#el("div", "cap")[Show]]
  #el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": "Order"))[
    #seg-button(("data-sort": "default", "aria-pressed": "true"))[Newest]
    #seg-button(("data-sort": "cites", "aria-pressed": "false"))[Most cited]
  ]]#el("div", "cap")[Order]]
  #el("div", "grp")[#el("div", "btns")[
    #big("citation-reach.html", "M12 3a9 9 0 1 0 0 18 9 9 0 0 0 0-18zM3 12h18M12 3c2.5 2.6 3.7 5.6 3.7 9s-1.2 6.4-3.7 9c-2.5-2.6-3.7-5.6-3.7-9S9.5 5.6 12 3z", "Citation reach")
    #big("policy-reach.html", "M4 21V9l8-5 8 5v12M9 21v-6h6v6", "Policy reach")
    #big("media-reach.html", "M3 5h18v14H3zM7 9h6M7 13h10M7 16h8", "Media reach")
  ]#el("div", "cap")[Reach]]
  #el("div", "grp")[#el("div", "btns")[
    #big("../cv/cv.pdf", "M12 4v11M7 10l5 5 5-5M5 20h14", "CV (PDF)", cls: "big primary")
  ]#el("div", "cap")[Download]]
]
#el("span", "page-status")[#total publications · citation counts from OpenAlex, #month(oa.as_of)]

#el("div", "desk desk-pubs")[
  #el("div", "side")[
    #el("section", "panel")[
      #el("div", "panel-title")[Citations #html.elem("small")[#month(latest)]]
      #html.elem("a", attrs: (class: "kv", href: "https://scholar.google.com/citations?user=8AO7H9gAAAAJ&hl=en"))[#html.elem("span")[Google Scholar#when(gs) · h #gs.h_index]#html.elem("b")[#num(gs.citations)]]
      #html.elem("a", attrs: (class: "kv", href: "citation-reach.html"))[#html.elem("span")[OpenAlex#when(oa) · h #oa.h_index]#html.elem("b")[#num(oa.citations)]]
      #html.elem("a", attrs: (class: "kv", href: "https://www.scopus.com/authid/detail.uri?authorId=23493968300"))[#html.elem("span")[Scopus#when(scopus) · h #scopus.h_index]#html.elem("b")[#num(scopus.citations)]]
      #html.elem("a", attrs: (class: "kv", href: "policy-reach.html"))[#html.elem("span")[Policy documents and works#when(policy)]#html.elem("b")[#num(policy.documents + policy.works)]]
      #html.elem("a", attrs: (class: "kv", href: "media-reach.html"))[#html.elem("span")[News articles#when(media)]#html.elem("b")[#num(media.articles)]]
      #el("div", "side-note")[#link("https://doi.org/" + se.doi)[Stanford–Elsevier top 2% list] (single-year citation impact, from Scopus): listed in #se.editions_listed.map(str).join(", ", last: " and ")\; in the #se.edition edition, #ordinal(se.subfield_rank) of #num(se.subfield_authors) authors in #se.subfield (#link("https://topcitedscientists.com/scientist/728337/")[profile]). Policy: #num(policy.documents) policy documents and #num(policy.works) research works from #num(policy.organisations) organisations in #num(policy.countries) countries (#link("https://policyprofiles.sagepub.com/profile/21087/ben-stanley")[Sage Policy Profiles] and OpenAlex). Media: #num(media.articles) articles in #num(media.outlets) outlets in #num(media.countries) countries and #num(media.languages) languages (Google News and Google Alerts).]
    ]
    #el("section", "panel toc")[
      #el("div", "panel-title")[Sections]
      #for sec in sections { html.elem("a", attrs: (href: "#" + sec.key))[#sec.title#html.elem("span")[#sec.entries.len()]] }
    ]
  ]
  #el("section", "panel")[
    #el("div", "panel-title")[Publications #html.elem("small")[#total items]]
    #for sec in sections {
      html.elem("div", attrs: (class: "pub-section", id: sec.key, "data-filter-section": ""))[
        #html.elem("h3")[#sec.title]
        #html.elem("ol", attrs: (class: "pubs", "data-sortable": ""))[
          #for e in sec.entries {
            let rec = count-of(e)
            let n = if rec == none { 0 } else { rec.citations }
            html.elem("li", attrs: ("data-type": sec.key, "data-cites": str(n)))[
              #el("span", "y")[#year-of(e)]
              #el("span", "t")[#render-entry(e)]
              #el("span", "c")[#if rec == none [–] else if n == 0 [#html.elem("b")[0]citations] else [#link("https://openalex.org/works?filter=cites:" + rec.openalex)[#html.elem("b")[#num(n)]#if n == 1 [citation] else [citations]]]]
            ]
          }
        ]
      ]
    }
  ]
]

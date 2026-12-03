#import "/.calepin/calepin.typ" as calepin
#set document(title: [Media])
#metadata((title: "Media")) <website-metadata>

// In the apps' layout (Ben's house style; themes/site-theme/css/95_shell.css),
// laid out like the Publications page: a side panel with the counts, and the
// pieces in one panel, one row each, grouped by outlet. The page's own ribbon
// (.page-ribbon, moved into place by assets/site-shell.js) filters by outlet
// and links the Media reach page and the CV.
//
// Kultura Liberalna: the full archive lives in data/kultura-liberalna.yml and is
// refreshed by scripts/update-kl.py on every build (build.sh). It is NOT scraped
// from this page, for two reasons:
//   * Calepin caches chunk output against a fingerprint of the page source, so
//     the R scraper this replaced only re-ran when media.typ itself changed --
//     it had been serving a snapshot frozen on 21 June 2026.
//   * The author page only exposes the 15 most recent pieces (it is a single
//     `autor` post, not a paginated archive), so a pure scrape can never show
//     more than 15. The YAML accumulates instead, and only ever grows.
// To add a piece the scraper missed, or fix a title, edit the YAML by hand --
// the script keys on url and never overwrites an existing entry.
//
// Polityka.pl and Other: data/media.yml, edited by hand. An entry's optional
// `note` (Typst markup) appears in grey under its title.
//
// The "News articles" count is the one on the Publications page, from
// data/media-reach.json (scripts/update-media-reach.py).

#let kl = yaml("/data/kultura-liberalna.yml").articles
#let other = yaml("/data/media.yml")
#let groups = (
  (key: "kl", title: "Kultura Liberalna", items: kl),
  (key: "polityka", title: "Polityka.pl", items: other.polityka),
  (key: "other", title: "Other", items: other.other),
).filter(g => g.items != none and g.items.len() > 0)
#let total = groups.map(g => g.items.len()).sum(default: 0)
#let news = json("/data/media-reach.json").totals.articles

// 2026-11-30 -> 30.11.2026
#let dmy(iso) = {
  let p = str(iso).split("-")
  p.at(2) + "." + p.at(1) + "." + p.at(0)
}

#let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
#let icon(d) = html.elem("svg", attrs: (class: "ico-svg", viewBox: "0 0 24 24", "aria-hidden": "true"), html.elem("path", attrs: (d: d)))
#let big(href, d, label, cls: "big") = html.elem("a", attrs: (class: cls, href: href))[#icon(d)#html.elem("span", attrs: (class: "lbl"))[#label]]
#let seg-button(attrs, label) = html.elem("button", attrs: (type: "button", ..attrs), label)

#el("div", "page-ribbon")[
  #el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": "Show"))[
    #seg-button(("data-filter": "outlet", "data-value": "all", "aria-pressed": "true"))[All]
    #for g in groups { seg-button(("data-filter": "outlet", "data-value": g.key, "aria-pressed": "false"), g.title) }
  ]]#el("div", "cap")[Show]]
  #el("div", "grp")[#el("div", "btns")[
    #big("media-reach.html", "M3 5h18v14H3zM7 9h6M7 13h10M7 16h8", "Media reach")
  ]#el("div", "cap")[Reach]]
  #el("div", "grp")[#el("div", "btns")[
    #big("../cv/cv.pdf", "M12 4v11M7 10l5 5 5-5M5 20h14", "CV (PDF)", cls: "big primary")
  ]#el("div", "cap")[Download]]
]
#el("span", "page-status")[#total pieces]

#el("div", "desk desk-pubs")[
  #el("div", "side")[
    #el("section", "panel")[
      #el("div", "panel-title")[Summary]
      #for g in groups { html.elem("a", attrs: (class: "kv", href: "#" + g.key))[#html.elem("span")[#g.title]#html.elem("b")[#g.items.len()]] }
      #html.elem("a", attrs: (class: "kv", href: "media-reach.html"))[#html.elem("span")[News articles]#html.elem("b")[#news]]
    ]
  ]
  #el("section", "panel")[
    #el("div", "panel-title")[Media #html.elem("small")[#total pieces]]
    #for g in groups {
      html.elem("div", attrs: (class: "pub-section", id: g.key, "data-filter-section": ""))[
        #html.elem("h3")[#g.title#el("span", "n")[#g.items.len()]]
        #el("ol", "pubs rows")[
          #for a in g.items {
            html.elem("li", attrs: ("data-outlet": g.key))[
              #el("span", "y")[#dmy(a.date)]
              #el("span", "t")[#html.elem("a", attrs: (class: "plain", href: a.url))[#a.title]#if "note" in a { el("span", "det")[#eval(a.note, mode: "markup")] }]
            ]
          }
        ]
      ]
    }
  ]
]

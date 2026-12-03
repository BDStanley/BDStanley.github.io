#set document(title: [Polish political analyses])
#metadata((
  title: "Polish political analyses",
  description: "Interactive analyses of Polish politics: parties, elections and public opinion",
)) <website-metadata>

// Landing page for the analyses built from the Polish political analyses repo
// (BDStanley/Polish-political-analyses), in the apps' layout (Ben's house style;
// themes/site-theme/css/95_shell.css): one panel per subject, each analysis a
// card with its thumbnail, and the page's own ribbon (.page-ribbon, moved into
// place by assets/site-shell.js) to show one subject at a time.
// To add an analysis: a page in pages/polish-political-analyses/, a thumbnail
// in assets/analyses/ (480 × 300 px), and an entry in `subjects` below.

#let subjects = (
  (key: "elections", title: "Elections", items: (
    ("polling-tracker", "Polling tracker", "Poll-of-polls for the Sejm: seat projections, the constituencies since 1991 and scenarios."),
    ("election-results", "Election results", "Results of every Polish election since 1990."),
    ("voting-behaviour", "Voting behaviour", "Who votes for whom, and who stays at home."),
  )),
  (key: "parliament", title: "Parliament", items: (
    ("sejm", "Sejm", "How the Sejm votes: clubs, every MP's record, questions and the laws passed, 1997–2026."),
    ("senate", "Senate", "How the Senate votes: clubs and every senator's record, 2011–2026."),
    ("european-parliament", "European Parliament", "How Polish MEPs vote: groups and every member's record, 2004–2026."),
    ("party-genealogy", "Parties in the Sejm", "Every party in the Sejm and how they are linked."),
  )),
  (key: "parties", title: "Parties", items: (
    ("party-system-indicators", "Party system indicators", "Measures of the Polish party system since 1991."),
    ("party-ideology", "Party ideology", "Where Polish parties stand, compared with Europe."),
    ("party-manifestos", "Party manifestos", "What parties stressed in their manifestos."),
  )),
  (key: "institutions", title: "Institutions", items: (
    ("governments", "Governments", "Who sat in each cabinet since 1988, and how ministries changed."),
    ("presidents", "Presidents", "Every president since 1989: vetoes, bills, the Tribunal, appointments and pardons, compared."),
    ("constitutional-tribunal", "Constitutional Tribunal", "Its judges, rulings and activity, and the disputes since 2015."),
    ("quality-of-democracy", "Quality of democracy", "How Polish democracy has fared since 1990."),
  )),
  (key: "society", title: "Society", items: (
    ("political-attitudes", "Social and political trends", "Poles' attitudes and values since 1990."),
  )),
)
#let total = subjects.map(s => s.items.len()).sum()

#let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
#let seg-button(attrs, label) = html.elem("button", attrs: (type: "button", ..attrs), label)

#el("div", "page-ribbon")[
  #el("div", "grp")[#el("div", "btns")[#html.elem("div", attrs: (class: "seg", role: "group", "aria-label": "Show"))[
    #seg-button(("data-filter": "subject", "data-value": "all", "aria-pressed": "true"))[All]
    #for s in subjects { seg-button(("data-filter": "subject", "data-value": s.key, "aria-pressed": "false"), s.title) }
  ]]#el("div", "cap")[Show]]
]
#el("span", "page-status")[#total analyses]

#el("div", "desk")[
  #for s in subjects {
    html.elem("section", attrs: (class: "panel", "data-subject": s.key))[
      #html.elem("h2")[#s.title #el("span", "eyebrow")[#s.items.len() #if s.items.len() == 1 [analysis] else [analyses]]]
      #el("div", "cards")[
        #for (slug, name, desc) in s.items {
          html.elem("a", attrs: (class: "card", href: "polish-political-analyses/" + slug + ".html"))[
            #html.elem("img", attrs: (src: "../assets/analyses/" + slug + ".png", alt: "", width: "480", height: "300", loading: "lazy"))
            #html.elem("div")[#el("div", "ct")[#name]#el("div", "cd")[#desc]]
          ]
        }
      ]
    ]
  }
]

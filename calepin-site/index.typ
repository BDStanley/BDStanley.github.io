#set document(title: [Ben Stanley])

// Home page, in the apps' layout (Ben's house style; see
// themes/site-theme/css/95_shell.css): the bio in a large panel with the
// portrait floated left, and a column of panels beside it: citation counts
// (data/citations.json), the latest book, the three newest journal articles
// (cv/cv.yml) and four of the Polish political analyses. Built HTML-only
// (pdf = false), so html.elem is safe here. The bio is the first-person version
// of /bio.md at the repository root; change them together.

#let el(tag, cls, body) = html.elem(tag, attrs: (class: cls), body)
#let cites = json("/data/citations.json")
#let num(n) = {
  let s = str(n)
  let out = ""
  for (i, c) in s.clusters().enumerate() {
    if i > 0 and calc.rem(s.len() - i, 3) == 0 { out += "," }
    out += c
  }
  out
}
#let month(ym) = datetime(year: int(ym.slice(0, 4)), month: int(ym.slice(5, 7)), day: 1).display("[month repr:long] [year]")
#let cv = yaml("/cv/cv.yml")
#let articles = cv.sections.find(s => s.key == "journal_articles").entries
// "Surname, First, and … 2026. 'Title'. *Journal* …" -> (year, title, journal)
#let parts(e) = {
  let m = e.match(regex("(\d{4})\. '(.+)'\. \*([^*]+)\*"))
  if m == none { none } else { (year: m.captures.at(0), title: m.captures.at(1), journal: m.captures.at(2)) }
}
#let doi(e) = {
  let m = e.match(regex("doi:(10\.[^\s]+)"))
  if m == none { none } else { "https://doi.org/" + m.captures.at(0).trim(".", at: end) }
}

#html.elem("div", attrs: (class: "desk desk-home"))[
  #html.elem("section", attrs: (class: "panel bio-panel"))[
    #html.elem("img", attrs: (class: "portrait", src: "assets/profile.jpg", alt: "Ben Stanley"))
    #el("div", "eyebrow")[SWPS University, Warsaw]
    #el("div", "who")[Ben Stanley]
    #el("div", "role")[Associate Professor of Social Science · Faculty of Social Sciences]

    I am Associate Professor of Social Science in the Faculty of Social
    Sciences, SWPS University, Warsaw. A political scientist and sociologist, I
    study populism, illiberalism, democratic backsliding and electoral behaviour
    in Central and Eastern Europe, especially Poland.

    My most recent book,
    #link("pages/good-change.html")[_Good Change: The Rise and Fall of Poland's Illiberal Revolution_]
    (Stanford University Press, 2025), written with Stanley Bill, explains how
    the Law and Justice government won and lost power, and what its eight years
    reveal about the illiberal challenge to liberal democracy. I am also a
    co-author of _External Voting_ (Palgrave Macmillan, 2023), on the electoral
    participation of Central European emigrants. My articles have appeared in
    _Comparative Political Studies_, _Perspectives on Politics_, the _Journal of
    Democracy_, _Party Politics_ and _East European Politics_, and my 2008
    article "The Thin Ideology of Populism" is widely cited.

    My current research examines how firmly citizens hold to liberal democracy
    when partisan polarisation runs high, the rise of postliberal attitudes, and
    the difficulties of rebuilding democracy after illiberal rule. I led the
    National Science Centre project "Partisan Bias or a Climate of
    Indifference?" (2021–2026) and was a co-investigator on AUTHLIB, a Horizon
    Europe project on neo-authoritarianism in Europe. I now lead the work package
    on the economic dimensions of enlargement in CitiSense, a Horizon Europe
    project on EU enlargement (2026–2029).

    I hold a PhD in Government from the University of Essex and a habilitation
    in sociology from the Polish Academy of Sciences. I previously worked at the
    Institute for Public Affairs in Bratislava, Cardinal Stefan Wyszyński
    University in Warsaw and the University of Sussex, where I was a Marie Curie
    Fellow. I am deputy editor of the _Polish Sociological Review_ and a regular
    contributor to _Kultura Liberalna_.
  ]
  #el("div", "side")[
    #el("section", "panel")[
      #el("div", "panel-title")[Citations #html.elem("small")[#month(cites.openalex.as_of)]]
      #el("div", "stats")[
        #html.elem("a", attrs: (class: "stat", href: "https://scholar.google.com/citations?user=8AO7H9gAAAAJ&hl=en"))[#html.elem("b")[#num(cites.google_scholar.citations)]#html.elem("span")[Google Scholar · h #cites.google_scholar.h_index]]
        #html.elem("a", attrs: (class: "stat", href: "pages/citation-reach.html"))[#html.elem("b")[#num(cites.openalex.citations)]#html.elem("span")[OpenAlex · h #cites.openalex.h_index]]
        #html.elem("a", attrs: (class: "stat", href: "https://www.scopus.com/authid/detail.uri?authorId=23493968300"))[#html.elem("b")[#num(cites.scopus.citations)]#html.elem("span")[Scopus · h #cites.scopus.h_index]]
      ]
      #html.elem("a", attrs: (class: "rowl", href: "pages/publications.html"))[Stanford–Elsevier top 2% list: #cites.stanford_elsevier.editions_listed.map(str).join(", ", last: " and ")]
    ]
    #el("section", "panel")[
      #el("div", "panel-title")[Latest book]
      #html.elem("a", attrs: (class: "book", href: "pages/good-change.html"))[
        #html.elem("img", attrs: (src: "assets/good-change.png", alt: ""))
        #html.elem("div")[_Good Change: The Rise and Fall of Poland's Illiberal Revolution_ #html.elem("p")[With Stanley Bill. Stanford University Press, 2025.]]
      ]
    ]
    #el("section", "panel")[
      #el("div", "panel-title")[Recent articles #html.elem("small")[#html.elem("a", attrs: (href: "pages/publications.html"))[All publications]]]
      #for e in articles.slice(0, calc.min(3, articles.len())) {
        let p = parts(e)
        let href = doi(e)
        if p != none {
          html.elem("a", attrs: (class: "rowl", href: if href == none { "pages/publications.html" } else { href }))[#el("div", "eyebrow")[#p.journal · #p.year]#p.title]
        }
      }
    ]
    #el("section", "panel")[
      #el("div", "panel-title")[Polish political analyses #html.elem("small")[#html.elem("a", attrs: (href: "pages/polish-political-analyses.html"))[All analyses]]]
      #el("div", "thumbs")[
        #for (slug, name) in (("polling-tracker", "Polling tracker"), ("election-results", "Election results"), ("sejm", "Sejm"), ("political-attitudes", "Social and political trends")) {
          html.elem("a", attrs: (href: "pages/polish-political-analyses/" + slug + ".html"))[#html.elem("img", attrs: (src: "assets/analyses/" + slug + ".png", alt: "", width: "480", height: "300", loading: "lazy"))#name]
        }
      ]
    ]
  ]
]

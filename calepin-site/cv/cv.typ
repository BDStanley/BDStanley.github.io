#import "@preview/academicv:1.0.0": *

// Or for local development
// #import "../cv.typ": *

// Import your CV data. The publication entries end with their DOIs, which the
// website's Publications page shows; the CV PDF leaves them out, except for the
// datasets, where the DOI is the only reference.
#let cv-data = {
  let data = yaml("cv.yml")
  data.sections = data.sections.map(section => {
    if section.at("layout", default: none) == "numbered-list" and section.key != "datasets" and type(section.at("entries", default: none)) == array {
      section.entries = section.entries.map(e => if type(e) == str { e.replace(regex("\s+doi:\S+"), "") } else { e })
    }
    section
  })
  data
}

// Validate that required fields exist in each section
#for section in cv-data.sections {
  if "key" not in section {
    panic("Missing 'key' in section: " + str(section))
  }
  if "layout" not in section {
    panic("Missing 'layout' in section with key: " + section.key)
  }
  if "title" not in section and section.key != "personal" {
    warn("Missing 'title' in section with key: " + section.key)
  }
}

// Get settings from YAML file
#let settings = cv-data.settings

// Define default settings if not present in YAML
#let default-settings = (
  font-heading: "Libertinus Serif",
  font-body: "Libertinus Serif",
  fontsize: 10pt, // Must be a string with unit
  spacing-section: 12pt, // Space between sections. Must be a string with unit
  spacing-entry: 0.1em, // Space between entries within a section. Must be a string with unit
  spacing-element: 3pt, // Space between elements within an entry. Must be a string with unit
  spacing-line: 5pt, // Space between lines within an element. Must be a string with unit
  color-hyperlink: rgb(128, 128, 128), // Can be either a colour string or a rgb() value
)

// Merge with defaults for any missing settings
#let settings = if settings != none {
  // First add any missing settings from defaults
  for (k, v) in default-settings {
    if k not in settings {
      settings.insert(k, v)
    }
  }

  // Convert length strings to actual length values
  let settings-length = ("fontsize", "spacing-line", "spacing-section", "spacing-entry", "spacing-element")

  // Page settings separately
  for setting in settings-length {
    settings.at(setting) = convert-string-to-length(settings.at(setting))
  }
  if "page" in settings and "margin" in settings.page {
    settings.page.margin = convert-string-to-length(settings.page.margin)
  }

  // Convert color strings to actual colors
  let settings-color = ("color-hyperlink",)
  for setting in settings-color {
    settings.at(setting) = convert-string-to-color(settings.at(setting))
  }

  settings
} else {
  default-settings
}

#let customrules(doc) = {
  // Get page settings from YAML if available
  set page(
    // https://typst.app/docs/reference/layout/page
    paper: if "page" in settings and "paper" in settings.page {
      settings.page.paper
    } else {
      "a4"
    },
    numbering: if "page" in settings and "numbering" in settings.page {
      settings.page.numbering
    } else {
      "1 / 1"
    },
    number-align: if "page" in settings and "number-align" in settings.page {
      // Convert string align values to actual Typst align values
      let align = settings.page.number-align
      if align == "center" { center } else if align == "left" { left } else if align == "right" { right } else {
        center
      } // Default
    } else {
      center
    },
    margin: if "page" in settings and "margin" in settings.page {
      settings.page.margin
    } else {
      3.5cm
    },
  )

  // Set hyperlink styling
  show link: it => {
    text(
      fill: if "color-hyperlink" in settings {
        settings.color-hyperlink
      } else {
        rgb(0, 0, 255) // Default blue
      },
    )[#it]
  }

  // set list(indent: 1em)
  doc
}


// ---- House style (as on benstanley.eu and in the apps; set December 2026) ----
// The CV's type follows the website's.
// Website -> CV, at a 9pt body: row text 15px -> 9pt ink, weight 400; row titles
// 500; sub-lines 14px soft grey -> 8.5pt; detail lines and year column 13px grey
// -> 8pt; section labels 11px, weight 500, uppercase, tracked 0.15em, dark red
// -> 6.8pt; the name light dark red like the home page's; bold in entries 600.
#let house-red = rgb("#8B0000")
#let house-ink = rgb("#141414")
#let house-soft = rgb("#4B4B4B")
#let house-grey = rgb("#767676")
#let house-rule = rgb("#D5D5D5")
#let house-line = rgb("#E4E4E4")

#let house-showrules(doc) = {
  set text(fill: house-ink, weight: 400)
  set strong(delta: 200)                         // 400 -> 600, as on the site
  show heading.where(level: 2): it => block(width: 100%, breakable: false, above: 0pt, below: 0pt)[
    #v(16pt)
    #set align(left)
    #text(font: settings.font-heading, size: 6.8pt, weight: 500, tracking: 0.15em, fill: house-red, upper(it.body))
    #v(-3pt)
    #line(length: 100%, stroke: 0.5pt + house-rule)
    #v(6pt)
  ]
  show heading.where(level: 1): it => block(width: 100%, below: 14pt)[
    #text(font: settings.font-heading, size: 24pt, weight: 300, fill: house-red, it.body)
  ]
  doc
}

#let house-page(doc) = {
  set page(footer: context align(center, text(size: 7.5pt, fill: house-grey,
    counter(page).display("1 / 1", both: true))))
  doc
}

#let cvinit(doc) = {
  doc = setrules(settings, doc)
  doc = house-showrules(doc)
  doc = customrules(doc)
  doc = house-page(doc)
  doc
}

#show: doc => cvinit(doc)

// academicv's header, timeline and numbered-list layouts hard-code bold,
// italics and an 8pt detail size, which show rules cannot reach, so the CV
// draws those layouts itself below from the same cv.yml fields. The package
// still supplies setrules() and get-section-data().

// The header: name, then role and place in grey, then the contact links in
// red at normal weight, separated by grey middle dots (as in the status bar).
#let house-header(data) = align(center)[
  = #data.personal.name
  #let p = data.personal
  #let place = p.location.pairs().filter(x => x.at(1) != none and str(x.at(1)) != "").map(x => str(x.at(1))).join(", ")
  #text(size: 8.5pt, fill: house-soft)[#p.titles.join(" · ") · #place]
  #v(-2pt)
  #let links = (
    link("mailto:" + p.contact.email),
    link("tel:" + p.contact.phone),
    link(p.contact.website)[#p.contact.website.split("//").at(1)],
    ..p.at("profiles", default: ()).map(x => link(x.url)[#x.url.split("//").at(1)]),
  )
  #text(size: 8.5pt)[#links.join(text(fill: house-grey)[#h(0.6em)·#h(0.6em)])]
]

// Dated entries: year column in grey (en dash in ranges), the first primary
// element at 500, location and other primaries at 400, the secondary line in
// soft grey (no italics), the tertiary line smaller in grey.
#let date-text(e) = {
  let s = e.at("start-date", default: none)
  let en = e.at("end-date", default: none)
  if en != none and s != none {
    if lower(str(en)) == "present" [#s–present]
    else if str(s) == str(en) [#s] else [#s–#en]
  } else if en != none [#en] else if s != none [#s] else []
}
#let pick(e, fields) = fields.filter(f => f in e and e.at(f) != none).map(f => e.at(f))
#let house-timeline(entries, primary, secondary, tertiary) = {
  for (i, e) in entries.enumerate() {
    let prim = pick(e, primary)
    let sec = pick(e, secondary)
    let ter = pick(e, tertiary)
    grid(
      columns: (6.5em, 1fr), column-gutter: 0.9em,
      align(right, text(size: 8pt, fill: house-grey)[#date-text(e)]),
      grid.vline(stroke: 0.5pt + house-rule),
      pad(left: 0.9em)[
        #if prim.len() > 0 {
          text(weight: 500)[#prim.at(0)]
          if "location" in e and e.location != none and primary.at(0) == "institution" [, #e.location]
          if prim.len() > 1 [, #prim.slice(1).join(", ")]
        }
        #if sec.len() > 0 { linebreak(); text(size: 8.5pt, fill: house-soft)[#sec.join(", ")] }
        #if ter.len() > 0 { linebreak(); text(size: 8pt, fill: house-grey)[#ter.map(t => str(t).trim()).join(", ")] }
      ]
    )
    if i < entries.len() - 1 { v(-2pt) }
  }
}
// Numbered lists: the numbers in grey, as the site's year column.
#let house-list(entries) = for (i, c) in entries.enumerate() {
  grid(columns: (2em, 1fr), column-gutter: 1em,
    align(right, text(size: 8pt, fill: house-grey)[#(i + 1)]),
    eval(c, mode: "markup"))
  if i < entries.len() - 1 { v(3pt) }
}
#let house-prose(entries) = for t in entries { pad(left: 0em, eval(t, mode: "markup")) }

#for section in cv-data.sections.filter(s => s.at("show", default: true)) {
  if section.key == "personal" { house-header(cv-data) } else {
    let entries = get-section-data(section, cv-data).entries
    if entries == none or entries.len() == 0 { continue }
    let body = if section.layout == "timeline" {
      house-timeline(entries, section.at("primary-element", default: ()), section.at("secondary-element", default: ()), section.at("tertiary-element", default: ()))
    } else if section.layout == "numbered-list" { house-list(entries) } else if section.layout == "prose" { house-prose(entries) }
    block(heading(level: 2, section.title) + body)
  }
}

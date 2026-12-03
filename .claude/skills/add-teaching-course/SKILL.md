---
name: add-teaching-course
description: Onboard new (or fix incomplete) Teaching courses on benstanley.eu after they appear in the Teaching repo. Use when the user says they added/updated a class in the Teaching repo (BDStanley/Classes, the local ../../Teaching checkout), asks to "sync the teaching page" / "add the new course(s) to the website", or when a build prints "[teaching] needs attention" or the landing shows a course with the placeholder hexsticker or no description. Reads the Teaching repo READ-ONLY, drafts a Polish/English description, creates a hexsticker SVG, then rebuilds and verifies the canonical Calepin site (calepin-site/ → docs/, the live website) and mirrors the change into the quarto-site/ backup to keep it current.
---

# Add a Teaching course to benstanley.eu

The Teaching section is generated from the Teaching repo (a Quarto site, `BDStanley/Classes`,
checked out locally at `../../Teaching` relative to `calepin-site/`) by
`calepin-site/scripts/sync-teaching.py`, which `calepin-site/build.sh` runs before the
Calepin compile. **The Teaching repo is the source of truth and must never be modified by
this site.** The primary work happens inside `calepin-site/` — the **canonical** build that
produces the live website — and a final step mirrors the two changed artifacts into the
`quarto-site/` **backup** (see *Two site builds* below).

A course's **slug** is its key in the Teaching repo's `landing.json` (the course-slug
convention there, e.g. `systemy-polityczne`). It is the key for every per-course value.

## Two site builds: Calepin is canonical, Quarto is a backup

The site has **two parallel builds** from the same content:

- **`calepin-site/` — canonical.** The live site at <https://benstanley.eu> is produced **only**
  by `calepin-site/build.sh` → `../docs` (GitHub Pages). This is the version that ships; if there
  is ever any doubt or divergence, **Calepin wins**.
- **`quarto-site/` — backup.** A functional twin built with Quarto, kept solely as a fallback in
  case the site is ever switched off Calepin. It does **not** deploy (it renders to
  `quarto-site/_site`, never to `../docs`).

**Rule: keep the Quarto backup current with Calepin.** Whenever this skill (or any site change)
edits content, mirror it into `quarto-site/` so the backup stays a faithful, switch-ready copy.
For a Teaching course that means the two artifacts this skill creates:

- the **description** → keep `COURSE_DESCRIPTIONS` identical in **both**
  `calepin-site/scripts/sync-teaching.py` **and** `quarto-site/scripts/sync-teaching.py`;
- the **hexsticker** → copy the SVG to **both** `calepin-site/assets/teaching/<slug>.svg` **and**
  `quarto-site/assets/teaching/<slug>.svg`.

This canonical-Calepin / Quarto-backup relationship applies to the **whole site**, not just
Teaching: only edit the Quarto version to mirror Calepin, never to lead it.

## What's automatic vs. what this skill supplies

Running `./build.sh` already handles, for any course listed under a term in
`../../Teaching/landing.json` (written from `TERMS` in the Teaching repo's `scripts/gen_landing.py`):
- the landing row and the per-course page (slide/handout links → the Netlify teaching site);
- the **term badge(s)** — Polish for `lang: pl` courses ("Zima 2025" / "Lato 2026"), English otherwise; a course relisted under another term just gains another badge;
- the course's **language** — read from the first slide deck's (`<slug>-1-slides.qmd`) `lang:` field — which sets whether the term badges render in Polish or English.

Two things are NOT auto-derivable; the build prints a `needs attention` line listing them
per course, and this skill supplies them:

1. **Description** — authored, one short sentence in the course's language → the
   `COURSE_DESCRIPTIONS` dict in `scripts/sync-teaching.py`.
2. **Hexsticker icon** → a per-course SVG at `assets/teaching/<slug>.svg` (otherwise the
   shared `assets/teaching/_placeholder.svg` is used).

## Procedure

1. **See what's needed.** From `calepin-site/`, run `python3 scripts/sync-teaching.py`
   (or `./build.sh`). Read the `[teaching] needs attention:` lines — each names a slug and
   what it's missing (`description`, `icon`). If the new course isn't listed at all,
   it isn't in `../../Teaching/landing.json` yet — tell the user to add it to `TERMS` in the
   Teaching repo's `scripts/gen_landing.py` (under the right term) and run its pipeline; the website never edits the Teaching repo.

2. **Description** (if flagged). Read the course's session titles in `../../Teaching/landing.json` (or its slide decks' `subtitle:` lines)
   and the first slide deck for `lang:`. Draft ONE concise sentence summarising the topics, in
   the course's language (Polish for `lang: pl`, English for `lang: en`), matching the tone of
   the existing `COURSE_DESCRIPTIONS` entries. Add it there keyed by slug. Tell the user it's a
   draft to review. **Mirror the identical entry into `../quarto-site/scripts/sync-teaching.py`**
   (same `COURSE_DESCRIPTIONS` key/value) so the backup stays current.

3. **Hexsticker** (if flagged). Pick a fitting Lucide icon (https://lucide.dev) — propose 1–2
   options and avoid duplicating an in-use icon unless the user wants it (see list below).
   Fetch its exact path data:
   `curl -s https://cdn.jsdelivr.net/npm/lucide-static@latest/icons/<icon>.svg`
   Create `assets/teaching/<slug>.svg` from the template below, pasting the icon's inner
   elements (the `<path>`/`<circle>`/`<rect>` lines, without their own stroke/fill — they
   inherit) into the `<g>`. Keep the hexagon geometry and `#8b0000`/white colours identical to
   `assets/teaching/_placeholder.svg`. **Copy the finished SVG to
   `../quarto-site/assets/teaching/<slug>.svg`** so the backup uses the same icon.

4. **Rebuild & verify.** Run `./build.sh`; confirm the course is no longer in `needs attention`.
   Then serve and screenshot the landing:
   `cd ../docs && (python3 -m http.server 8920 &) ; sleep 1` then headless Chrome
   `--screenshot` of `http://localhost:8920/pages/teaching.html` (use
   `--force-device-scale-factor=2` for a crisp shot); kill the server after. Check the new row:
   icon, name, description, badge(s). Do not commit unless asked.

5. **Keep the Quarto backup current.** With the description + SVG already mirrored (steps 2–3),
   run `../quarto-site/build.sh` to regenerate the backup's Teaching pages from the mirrored
   content. It renders to `quarto-site/_site` and never deploys, so it can't affect the live site;
   it just keeps the backup a faithful, switch-ready copy. A quick check that the new course
   appears is enough — the canonical screenshot/verification in step 4 is the one that matters.

## Hexsticker template

White hexagon, `#8b0000` border + red icon. Paste the Lucide inner elements into the `<g>`:

```svg
<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 100 115" role="img" aria-label="<Course title>">
  <!-- icon: lucide <name> · white hex, #8b0000 border + icon (matches _placeholder.svg) -->
  <polygon points="50,3 95,29 95,86 50,112 5,86 5,29"
           fill="#ffffff" stroke="#8b0000" stroke-width="6" stroke-linejoin="round"/>
  <g transform="translate(29.5,37) scale(1.71)" fill="none" stroke="#8b0000"
     stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
    <!-- PASTE Lucide inner <path>/<circle>/<rect> elements here -->
  </g>
</svg>
```

The `translate(29.5,37) scale(1.71)` centres any standard 24×24 Lucide icon inside the hex —
reuse it verbatim.

## Icons already in use (avoid accidental duplicates)

- `landmark` — Unia Europejska i jej instytucje
- `languages` — Język angielski w zastosowaniu zawodowym
- `newspaper` — both Podstawy dziennikarstwa danych & Dziennikarstwo danych (intentional)
- `users-round` — Social Psychology of Democracies in Transition
- `chart-column` — Wprowadzenie do metodologii badań społecznych
- `chart-scatter` — Introduction to Social Research Methodology
- `hand-fist` — Wyzwania życia publicznego: uprzedzenia
- `vote` — Systemy polityczne

## Notes

- Generator output is deterministic — rebuilding with an unchanged Teaching repo produces
  byte-identical pages (no spurious git churn).
- A course's **code and university are no longer rendered** on the landing — rows show
  icon · name · description · badge(s) only. `sync-teaching.py` still derives them (slide
  `footer:` `(CODE)` / the `COURSE_CODES` fallback / author `affiliation:`) but keeps them
  dormant, so you never need to ask the user for a code when onboarding a new course.
- The generated `pages/teaching.typ` + `pages/teaching/*.typ` and the `assets/teaching/*.svg`
  are committed as part of the normal flow; they are not hand-edited. The Quarto backup's
  equivalents (`quarto-site/pages/teaching.qmd` + `quarto-site/pages/teaching/*.qmd`, and the
  mirrored `quarto-site/assets/teaching/*.svg`) are committed the same way.
- Overrides for source/host exist if ever needed: env vars `TEACHING_SRC` (default
  `../../Teaching`) and `TEACHING_NETLIFY_BASE` (default `https://bdstanley.netlify.app`).

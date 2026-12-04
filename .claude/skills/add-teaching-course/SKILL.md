---
name: add-teaching-course
description: Bring new or changed Teaching courses onto benstanley.eu after they appear in the Teaching repo. Use when the user says they added or updated a class in the Teaching repo (BDStanley/Classes, the local ../../Teaching checkout), asks to "sync the teaching page" or "add the new course(s) to the website". Reads the Teaching repo READ-ONLY, rebuilds and checks the Calepin site (calepin-site/ → docs/, the live website), and mirrors the course into the quarto-site/ backup.
---

# Add a Teaching course to benstanley.eu

The Teaching section is generated from the Teaching repo (a Quarto site, `BDStanley/Classes`,
checked out locally at `../../Teaching` relative to `calepin-site/`) by
`calepin-site/scripts/sync-teaching.py`, which `calepin-site/build.sh` runs before the
Calepin compile. **The Teaching repo is the source of truth and must never be modified by
this site.** The primary work happens inside `calepin-site/`, the **canonical** build that
produces the live website, and a final step brings the `quarto-site/` **backup** up to date.

A course's **slug** is its key in the Teaching repo's `landing.json` (the course-slug
convention there, e.g. `systemy-polityczne`). It is the key for every per-course value.

## Two site builds: Calepin is canonical, Quarto is a backup

The site has **two parallel builds** from the same content:

- **`calepin-site/`: canonical.** The live site at <https://benstanley.eu> is produced **only**
  by `calepin-site/build.sh` → `../docs` (GitHub Pages). This is the version that ships; if there
  is ever any doubt or divergence, **Calepin wins**.
- **`quarto-site/`: backup.** A functional twin built with Quarto, kept solely as a fallback in
  case the site is ever switched off Calepin. It does **not** deploy (it renders to
  `quarto-site/_site`, never to `../docs`).

**Rule: keep the Quarto backup current with Calepin.** Whenever this skill (or any site change)
edits content, mirror it into `quarto-site/` so the backup stays a faithful, switch-ready copy.
This canonical-Calepin / Quarto-backup relationship applies to the **whole site**: only edit the Quarto version to mirror Calepin, never to lead it.

## What the build does

The Teaching landing is laid out as the Netlify teaching site's home page
(<https://bdstanley.netlify.app>): one panel per term, newest first, each course a row with its
title and a language tag (EN/PL). `sync-teaching.py` draws it entirely from
`../../Teaching/landing.json` (written from `TERMS` in the Teaching repo's
`scripts/gen_landing.py`), and writes one stub page per course in `pages/teaching/`. There are
no descriptions or icons to supply: a course listed under a term in `landing.json` appears after
the next build.

## Procedure

1. **Check the course is in `landing.json`.** If it is not, tell the user to add it to `TERMS` in
   the Teaching repo's `scripts/gen_landing.py` (under the right term) and run its pipeline. The
   website never edits the Teaching repo.

2. **Rebuild and check.** From `calepin-site/`, run `./build.sh`. Serve `../docs` and look at
   `pages/teaching.html`: the course should appear under each of its terms with the right
   language tag, and its row should open its course page. Do not commit unless asked.

3. **Quarto backup.** `quarto-site/` has its own `scripts/sync-teaching.py`, which still draws
   the older landing (hexsticker, description and term badges per course). Until it is brought
   in line with the Calepin layout, a new course there needs an entry in its
   `COURSE_DESCRIPTIONS` and an SVG in `quarto-site/assets/teaching/<slug>.svg` (otherwise it
   uses the placeholder). Run `../quarto-site/build.sh`; it renders to `quarto-site/_site` and
   never deploys.

## Notes

- Generator output is deterministic: rebuilding with an unchanged Teaching repo produces
  byte-identical pages.
- The generated `pages/teaching.typ` and `pages/teaching/*.typ` are committed as part of the
  normal flow and are not edited by hand.
- Overrides for source and host: env vars `TEACHING_SRC` (default `../../Teaching`) and
  `TEACHING_NETLIFY_BASE` (default `https://bdstanley.netlify.app`).

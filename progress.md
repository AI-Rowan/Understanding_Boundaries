# Progress Log

## 2026-06-12 — Verified render of `#| file:` refactor

### What was accomplished

- Ran `quarto render posts/counterfactual-explanations/index.qmd` (RStudio-bundled
  `quarto.exe`). Render completed with exit code 0, all 6 labeled chunks
  (`fig-plot-2d-Iris`, `fig-plot-3d-Iris`, `fig-plot-iris-db`, `glm-2d-summary`,
  `fig-plot-3d-PCA-Iris`, `glm-3d-fit`) executed without errors.
- Checked `_site/posts/counterfactual-explanations/index.html`:
  - No unresolved `?@fig-*` cross-references.
  - All 8 `id="fig-*"` anchors present (4 image-based + 4 R-generated).
  - 4 `html-widget` (plotly) divs rendered.
  - Both GLM summary tables print coefficient output correctly.
- **The `#| file:` approach is confirmed working** — the 2026-06-09 refactor is
  validated.

### Current status

- Working tree still has the full set of uncommitted changes from 2026-06-09
  (`.gitignore`, `Claude.md`, `_freeze/.../html.json`, `posts/.../index.qmd`,
  13 deleted root `R/` files, deleted `research-brief.md`, new
  `R/In-development/` and `R/counterfactual-explanations/`).
- Per CLAUDE.md, these are **not committed** — waiting for explicit user
  instruction to commit.

### Next step

1. Ask user whether to commit the verified refactor now.
2. Content work — decide on stub sections ("Improvements to the PCA biplot",
   "Global interpretation models") and how `R/In-development/` scripts
   (4-variable GAM, CVA, etc.) feed into them — second article vs. extending
   the current one.

---

## 2026-06-09 — Extracted inline R code to external scripts; fixed cross-reference rendering

### What was accomplished

- **Created `reference-materials/referencing-guide.md`** — full conventions
  document covering: PDF storage (`reference-materials/papers/author-year-slug.pdf`,
  gitignored), BibTeX in shared `export.bib`, `#| file:` vs `source()` options,
  `R/In-development/` for experimental scripts, path convention
  (`../../R/<slug>/script.R` from any article).

- **Updated `CLAUDE.md`** — added Section 6 "Referencing papers and scripts"
  (summary of both conventions), updated `R/` bullet in Section 4 to note
  one-file-per-chunk convention and `#| file:`, added explicit "Avoid:
  `knitr::read_chunk()`" note with reason.

- **Extracted all 6 inline R code chunks** from
  `posts/counterfactual-explanations/index.qmd` into individual scripts in
  `R/counterfactual-explanations/`:
  - `fig-plot-2d-Iris.R` — 3D plotly surface of 2-predictor logistic model
  - `fig-plot-iris-db.R` — 2D scatter with analytic decision boundary
  - `glm-2d-summary.R` — standardised 2-predictor GLM summary
  - `fig-plot-3d-Iris.R` — 3D plotly surface of 3-predictor logistic model
  - `glm-3d-fit.R` — standardised 3-predictor GLM summary (shown with `echo: true`)
  - `fig-plot-3d-PCA-Iris.R` — 3D PCA biplot with analytic decision hyperplane
    (~190 lines: data prep, SVD, projection, hyperplane transform, surface +
    intersection curve)

- **Updated `posts/counterfactual-explanations/index.qmd`** — replaced all 6
  inline chunks with `#| file:` references to the individual R scripts; removed
  the `setup` chunk that had `knitr::read_chunk()` calls. Article dropped from
  ~958 lines to ~460 lines.

### Key decisions made

- **One R file per chunk, named after the chunk label** — the filename IS the
  chunk label (`fig-plot-2d-Iris.R` feeds `{r fig-plot-2d-Iris}`). No numbered
  combined scripts; the `R/<slug>/` folder mirrors exactly what the article
  needs.

- **`#| file:` is the standard** for referencing external R code in Quarto.
  Quarto injects the file contents as the chunk body before knitr runs, so
  chunk options (`echo`, `fig-cap`, etc.) live in the QMD and code lives in
  the R file.

- **`knitr::read_chunk()` is explicitly avoided** — see dead end below.

### Dead ends

- **`knitr::read_chunk()` + empty labeled chunks does not work in Quarto 1.4+**
  (this project uses Quarto 1.9.36). The original plan used a setup chunk to
  load the three combined R scripts, then empty labeled chunks (`{r fig-plot-2d-Iris}`)
  to invoke each section. The render completed without R errors, but all figure
  chunks produced empty output — cross-references showed as `?@fig-*` in the
  HTML. Root cause: Quarto's updated knitr integration no longer triggers
  `knitr:::knit_code` lookups for empty chunks. Fix: switch to `#| file:` and
  individual files per chunk.

- **Stale `_freeze/` cache** — after the failed `read_chunk()` render, the
  cache stored the empty-chunk results against the new document hash, so
  subsequent renders used the cached empty output. Fixed by deleting
  `_freeze/posts/counterfactual-explanations/index/execute-results/html.json`
  before re-rendering.

### Current status

- `R/counterfactual-explanations/` contains 6 individual chunk scripts.
- `posts/counterfactual-explanations/index.qmd` references all 6 via `#| file:`.
- `_freeze/` cache for this article has been cleared; next render will
  re-execute and rebuild it.
- **Render not yet verified** — the user should run:
  ```
  "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe" render "posts/counterfactual-explanations/index.qmd"
  ```
  and confirm all 5 figures appear and `@fig-*` cross-references resolve.

### Blockers

- None — pending the verification render above.

### Next step

1. **Verify the render** — confirm figures and cross-references work with the
   `#| file:` approach.
2. Once verified, **commit** the new R scripts, updated QMD, updated
   `CLAUDE.md`, `referencing-guide.md`, and the cleared `_freeze/` cache.
3. **Content work** — the article still has stub sections at the end
   ("Improvements to the PCA biplot", "Global interpretation models") with
   placeholder images (`P4_1 visualise NN.png`, `P4_2 visualise SVM.png`).
   Decide whether these become a second article (`posts/<new-slug>/`) or are
   developed further within the current article.

---

## 2026-06-08 — Reorganised project as a Quarto blog/website + set up GitHub repo

### What was accomplished
- Converted the project from a flat working directory (one `.qmd` + ~25 loose
  R scripts + drafts + render artefacts) into a **Quarto website project**:
  - Added `_quarto.yml` (project type `website`) and a landing `index.qmd`
    with a `listing:` of articles.
  - Moved the working article `1_xAI quarto - DB.qmd` →
    `posts/counterfactual-explanations/index.qmd`, with its images moved to a
    local `images/` subfolder and its frontmatter trimmed to
    `title`/`author`/`date`/`categories` (shared settings — `bibliography`,
    `csl`, `css`, `lang`, `execute` — now live once in `_quarto.yml` and
    cascade to every article).
  - Sorted the rest of the project into purpose folders: `R/` (12 supporting
    analysis scripts), `reference-materials/` (thesis PDF + 3 slide decks),
    `archive/drafts/` + `archive/old/` (superseded `.qmd` drafts and 13
    earlier exploratory scripts), `archive/references.bib` (unused duplicate
    bibliography).
  - Deleted regenerable render artefacts (`*_files/` folders, loose `.html`
    outputs, `plot3d.html`).
  - Updated `Claude.md` with a new "Project organisation" section documenting
    the structure and the convention for adding future articles.
- **Set up version control**: `git init`, added `.gitignore`, committed
  66 files, connected to the existing (empty, public) GitHub repo
  `AI-Rowan/Understanding_Boundaries`, and pushed `main`.
  Repo: https://github.com/AI-Rowan/Understanding_Boundaries

### Key decisions made
- **Full Quarto website/blog**, not just a folder tidy-up — chosen so future
  articles slot into `posts/<slug>/index.qmd` and inherit shared nav, styling,
  bibliography, and citation formatting automatically.
- **`export.bib` is the one live, shared bibliography** for the whole site
  (wired in once via `_quarto.yml`); the near-duplicate `references.bib` was
  archived as unused. Both `.csl` files stay at root —
  `harvard-cite-them-right.csl` is the project-wide default,
  `harvard-stellenbosch-university.csl` is kept available for any future piece
  that needs different citation formatting.
- **`execute: freeze: auto`** added to `_quarto.yml`, and `_freeze/` is
  *committed* to the repo (not gitignored) — this lets the site rebuild
  (e.g. via GitHub Actions / Pages) without R or the `boundarylogic` package
  installed, and avoids re-running model fits on every render.
- **`reference-materials/` (thesis PDF + slide decks) is gitignored** — kept
  local only; the GitHub repo is public and the user chose not to publish
  these alongside the articles.
- Also gitignored: `.Rproj.user/`, `.Rhistory`, `_site/`, `.quarto/` (IDE
  state and regenerable build output).

### Dead ends / things that didn't work first try
- **First `quarto render` failed**: the website project recursively picked up
  `archive/drafts/hello example.qmd`, which requires the `palmerpenguins`
  package (not installed) → fixed by adding an explicit render allowlist to
  `_quarto.yml`:
  ```yaml
  project:
    render:
      - "*.qmd"
      - "posts/**"
      - "!archive/**"
  ```
  **Remember this when adding new top-level folders with `.qmd` files** — they
  need to be added to (or excluded from) this render list, or Quarto will try
  to build them as part of the site.
- `quarto` is not on PATH in this environment; had to locate the
  RStudio-bundled binary at
  `C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe`.

### Current status
- `quarto render` builds cleanly: landing page + article render, all 5 figures
  resolve, all 6 citations render, the listing links to the article correctly.
- Git repo initialised, initial commit pushed to `main` on
  `AI-Rowan/Understanding_Boundaries` (public). `main` tracks `origin/main`.

### Blockers
- None.

### Next step
- No specific content task was queued by the user. The natural next steps
  (offered but not yet actioned):
  1. **Set up GitHub Pages / Actions publishing** so the rendered site is
     served directly from the repo (the committed `_freeze/` cache makes this
     feasible without installing R in CI) — offer to do this when the user is
     ready to make the *site* (not just the source) publicly browsable.
  2. **Write the next article** — the two currently-unused images
     (`P4_1 visualise NN.png`, `P4_2 visualise SVM.png`) were moved into
     `posts/counterfactual-explanations/images/` because they look intended
     for the still-stub "Improvements to the PCA biplot" / "Global
     interpretation models" sections at the end of the current article —
     worth checking with the user whether those become part of this article or
     spin off into a new `posts/<slug>/` of their own.

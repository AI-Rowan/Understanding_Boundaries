# CLAUDE.md — [Research Project Name]

## 1. Scientific Background

This project is the research-writing companion to a PhD methodology for
**post-hoc interpretability of binary classification models**.

Modern ML classifiers (gradient-boosted trees, neural networks, SVMs, ...)
often predict well but explain poorly: a stakeholder cannot easily answer
*"why was this decision made?"* or *"what would have to change for the
decision to be different?"* Existing interpretability methods typically trade
off one desirable property against another — local vs. global explanations,
model-specific vs. model-agnostic, attributive ("why is the score what it
is?") vs. actionable ("what would change the outcome?"), and explanations
that live in high-dimensional feature space vs. ones a human can actually
visualise.

The methodology — called **Boundary Logic** — closes this gap by projecting
the classification problem into a **two-dimensional biplot** (via PCA or CVA),
in which the model's decision boundary can be approximated, drawn, and
inspected geometrically. From that picture it computes **counterfactuals**:
the minimal change to an observation's features that would flip the model's
prediction. This single geometric object supports both:

- **Global interpretation** — population-level patterns, per-variable
  importance, and surrogate-model fidelity checks, and
- **Local interpretation** — explaining and recommending changes for a single
  observation (e.g. one loan applicant, one patient), including
  **actionability constraints** (which variables can realistically change,
  and in which direction) and **Shapley attribution** of the counterfactual
  path.

A core methodological caveat that must be preserved in all writing: **the 2D
decision boundary is an approximation** of a boundary that truly lives in
p-dimensional feature space. The projection makes the boundary visible and
computationally tractable, but cannot capture all of a high-dimensional
model's curvature. Never imply exact equivalence with the full model's
boundary.

A companion research brief with fuller background, the methodology in detail,
and a glossary of domain terms (biplot, Z-space, CVA, counterfactual, sparse
counterfactual, Mahalanobis distance, within-class covariance, etc.) is
available — ask the user for its location if you need it, or request that it
be copied into this project.

---

## 2. Dependency: the `boundarylogic` R package

This project's analyses, figures, and worked examples are produced using the
**`boundarylogic`** R package — the reference implementation of the Boundary
Logic methodology.

- **Repository:** https://github.com/AI-Rowan/boundary_logic
- **Install:** `devtools::install_github("AI-Rowan/boundary_logic")`
- **Branches:** `main` (stable, public-facing) and `method_developments`
  (active development) — confirm with the user which branch this project
  should track before installing or re-installing.

### Main functions, by phase

**Phase 1 — Build the pipeline** (data → model → biplot → `bl_result`)

| Function | Role |
|---|---|
| `bl_prepare_data()` / `bl_wrap_data()` | Ingest data: encode classes as binary 0/1, train/test split, optional outlier removal |
| `bl_fit_model()` / `bl_wrap_model()` | Fit (GLM, SVM, NNET, RForest) or wrap (any externally trained model — GAM, XGBoost, custom) a binary classifier |
| `bl_build_projection()` | Compute the PCA or CVA loading matrix defining the 2D biplot plane |
| `bl_build_grid()` | Build the prediction grid and extract the approximate decision-boundary contour |
| `bl_build_result()` / `bl_assemble()` | Assemble everything into the central `bl_result` object (the reproducible anchor for all later steps; conventionally named `bl_results` in scripts) |
| `plot_biplotEZ()` / `plot(bl_result)` | Render the biplot: prediction surface, training points, variable axes, decision boundary |

**Phase 2 — Global interpretation**

| Function | Role |
|---|---|
| `bl_find_boundary()` | Nearest decision-boundary counterfactual for every observation |
| `plot(bl_boundary)` / `bl_robustness()` | Per-variable, population-level importance via distance-to-boundary decomposition |
| `bl_surrogate()` | Simple spatial stand-in classifier — a fidelity check on the 2D approximation |

**Phase 3 — Local interpretation** (single observation / applicant / patient)

| Function | Role |
|---|---|
| `bl_select_target()` | Designate one observation (or a brand-new external record) as the analysis subject |
| `set_filters()` | Encode actionability constraints (`"increase"`, `"decrease"`, `"fixed"`, or a bounded range) |
| `bl_find_local_cf()` | Find the nearest feasible, actionable counterfactual for the target |
| `bl_shapley()` | Shapley decomposition of the path to the counterfactual; classifies each variable as **Supports** or **Contradicts** the flip |
| `bl_find_sparse_cf()` | Produce a minimal, realistic **sparse counterfactual** (reverts "Contradicts" and "fixed" variables to observed values) |

When writing about these functions, preserve the package's own terminology
exactly (e.g. "counterfactual", "decision boundary", "Supports"/"Contradicts",
"sparse counterfactual", "actionability constraint") — these are the terms the
PhD methodology and the package documentation use consistently, and drifting
from them will create inconsistency between this project's writing and the
package's own vignettes and technical notes.

---

## 3. If a `boundarylogic` function behaves unexpectedly

**Always check the package's `NEWS.md` changelog first** — before assuming a
bug, before changing analysis code to work around it, and before writing about
unexpected behaviour as if it were a stable feature of the methodology.
`NEWS.md` records breaking changes, renamed parameters, default-value changes,
and bug fixes between versions; what looks like a bug locally may simply be a
documented change between the package version this project expects and the
one installed.

- Locate `NEWS.md` in the installed package: `system.file("NEWS.md", package = "boundarylogic")`,
  or view it directly in the GitHub repository linked above.
- Cross-check the installed version against the version this project was
  developed against (record that version here once established).
- If the changelog doesn't explain the behaviour, check the function's
  roxygen2 help (`?function_name`) for a changed contract before concluding
  it's a bug — then raise it with the user rather than silently working around
  it in analysis code.

---

## 4. Project organisation (Quarto blog/website)

This project is set up as a **Quarto website** (`_quarto.yml`, project type
`website`) so that it can grow from one article into an ongoing blog/research
site. Layout:

- **`posts/<slug>/index.qmd`** — one self-contained folder per article (e.g.
  `posts/counterfactual-explanations/`), with any article-specific images in
  a local `images/` subfolder. `index.qmd` lists them via a `listing:`.
- **Shared resources live at the project root** and are wired in *once*, at
  the project level, in `_quarto.yml` — `bibliography: export.bib`,
  `csl: harvard-cite-them-right.csl`, `format.html.css: styles.css`. Every
  article inherits these automatically; **a new article needs no bib/style/csl
  setup of its own**, only `title` / `date` / `categories` in its frontmatter.
  - `export.bib` is the *live*, actively-cited bibliography — add new
    references here. (`harvard-stellenbosch-university.csl` is kept at root as
    an available alternative citation style; override `csl:` in a document's
    own frontmatter only if a specific piece needs different formatting.)
- **`R/`** — analysis/sandbox scripts that underpin articles, organised in
  subfolders mirroring the `posts/` slug (e.g. `R/counterfactual-explanations/`).
  One file per chunk, named after the chunk label. Develop and test code here
  first; reference it from Quarto via `#| file:` (preferred) or `source()` —
  see section 6.
- **`reference-materials/`** — source material for writing: the PhD thesis PDF,
  slide decks, and `referencing-guide.md` (conventions for papers and scripts).
- **`archive/`** — superseded drafts, duplicated/unused files, and earlier
  exploratory scripts (`archive/drafts/`, `archive/old/`), preserved but out
  of the way of active work.

**To add a new article**: create `posts/<new-slug>/index.qmd` with
`title`/`date`/`categories` in its frontmatter (everything else — styling,
bibliography, citation style, TOC, code-execution defaults — cascades from
`_quarto.yml`); put any article-specific images in a local `images/`
subfolder; cite into the shared `export.bib`.

Render/preview the site with `quarto render` or `quarto preview` from the
project root (do not commit the generated `_site/` or `*_files/` output —
Quarto regenerates these). `quarto` is not on PATH in this environment; the
RStudio-bundled binary is at
`C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe`.

**Gotcha — the project-level render list.** `_quarto.yml` restricts which
`.qmd` files Quarto builds as part of the site:
```yaml
project:
  render:
    - "*.qmd"
    - "posts/**"
    - "!archive/**"
```
This exists because Quarto website projects otherwise render *every* `.qmd`
found recursively — including drafts in `archive/` that may reference
packages that aren't installed (this broke the first render: `archive/drafts/
hello example.qmd` requires `palmerpenguins`). **If you add a new top-level
folder containing `.qmd` files that should (or shouldn't) be part of the
site, update this list accordingly.**

---

## 6. Referencing papers and scripts

Full details are in [`reference-materials/referencing-guide.md`](reference-materials/referencing-guide.md).
Summary:

### Journal articles
- **PDFs** → `reference-materials/papers/author-year-slug.pdf` (gitignored, local only)
- **Citations** → `export.bib` (project root, shared by all articles, committed)
- Cite in any article with `[@citekey]`; no per-article `.bib` file needed

### R sandbox scripts
- **Location** → `R/<article-slug>/script.R` (mirrors `posts/` structure)
- **New ideas not yet tied to any article** → `R/In-development/` (free experimentation;
  move to a slug subfolder when an article adopts the script)
- **Develop and test** in the R script first; only reference from Quarto once working
- **Preferred: `#| file:`** — one R script per chunk, named after the chunk
  label. Reference with `#| file: ../../R/<slug>/chunk-label.R` in the chunk
  header. Code lives in one place; the article references it.
- **Alternative: `source()`** — for silent setup/computation where the code
  itself does not need to appear in the article
- **Avoid: `knitr::read_chunk()`** — broken in Quarto 1.4+; empty labeled
  chunks no longer pick up registered code
- Path from article to script: `../../R/<slug>/script.R`

---

## 7. Version control

The project is a git repo connected to the public GitHub repo
**`AI-Rowan/Understanding_Boundaries`** (https://github.com/AI-Rowan/Understanding_Boundaries),
tracking branch `main`. `gh` is already authenticated as `AI-Rowan` in this
environment.

`.gitignore` conventions — what's excluded and why:
- **`reference-materials/`** (thesis PDF + slide decks) — kept local-only;
  the repo is public and these aren't intended for publication alongside the
  articles. If that changes, remove this line.
- **`.Rproj.user/`, `.Rhistory`** — RStudio/IDE local state.
- **`_site/`, `.quarto/`** — regenerated build output and transient cache;
  Quarto recreates these on every render.
- **`_freeze/` is *not* ignored — it is committed.** This is deliberate
  (paired with `execute: freeze: auto` in `_quarto.yml`): committing the
  execution cache lets the site be rebuilt — e.g. via GitHub Pages/Actions —
  without R or the `boundarylogic` package installed, and avoids re-running
  model fits on every render.

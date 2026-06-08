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
- **`R/`** — supporting analysis/exploration scripts that underpin articles
  (kept separate from the articles themselves so the prose stays the focus).
- **`reference-materials/`** — source material for writing: the PhD thesis PDF
  and slide decks.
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
Quarto regenerates these).

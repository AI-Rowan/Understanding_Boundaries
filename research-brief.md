# Research Brief: `boundarylogic`

**Purpose of this document:** a self-contained primer for initialising a separate
research-writing project (papers, reports, presentations) about the methodology
behind the `boundarylogic` R package. It assumes no familiarity with the package's
internals — only a general machine-learning background.

---

## 1. The scientific problem this package solves

Modern machine-learning classifiers (gradient-boosted trees, neural networks,
SVMs, ...) are often highly predictive but **opaque**: a stakeholder cannot easily
answer *"why was this decision made?"* or *"what would have to change for the
decision to be different?"*

Existing post-hoc interpretability methods each cover part of this gap, but
typically trade off one property against another:

- **Local vs. global** — most methods explain either a single prediction or the
  whole model, rarely both within one consistent framework.
- **Model-specific vs. model-agnostic** — some methods only work for certain
  model families.
- **Explanatory vs. actionable** — attribution methods (e.g. SHAP) say *why* a
  score is what it is, relative to a baseline, but do not directly say *what to
  change* to alter the outcome.
- **Visualisable vs. high-dimensional** — explanations that live in the full
  feature space (often dozens of variables) are hard for a human to inspect
  geometrically.

`boundarylogic` operationalises a PhD methodology that addresses this gap by
**projecting the problem into a two-dimensional picture** (a *biplot*) in which
the model's decision boundary can be drawn, inspected, and used to compute
**counterfactuals** — the minimal change to an observation's features that would
flip the model's prediction. This single geometric object then supports both
local (single-applicant) and global (population-level) interpretation, and
yields *actionable* explanations rather than purely attributive ones.

A foundational caveat that the methodology insists on communicating clearly:
**the 2D decision boundary is an approximation** of a boundary that truly lives
in p-dimensional feature space. The projection makes the boundary visible and
tractable, but it cannot capture all of a high-dimensional model's curvature.
Every output of the package should be read with this in mind.

---

## 2. The core methodology and key functions

### 2.1 The central geometric idea

1. **Project** high-dimensional training data onto a 2D plane using either
   **PCA** (Principal Component Analysis — variance-preserving, unsupervised) or
   **CVA** (Canonical Variate Analysis — chosen to maximise *separation between
   classes*, i.e. it is supervised by the class labels). The result is a
   **biplot**: a scatter of the projected observations together with axes
   showing how each original variable maps into the 2D plane.
2. **Lay a fine prediction grid** over that 2D plane, **back-project** each grid
   point to the original feature space (an *inverse projection*), and **score**
   it through the fitted classifier. Colouring the grid by predicted probability
   reveals where the model would draw its decision surface — and tracing the
   contour at the classification cutoff (probability = 0.5) gives an
   approximate **decision boundary** directly on the biplot.
3. **Search that boundary** for the point nearest to any observation of
   interest, then **back-project that boundary point to feature space**. The
   result is a **counterfactual**: a hypothetical version of the observation,
   on the other side of the decision boundary, that the model would classify
   differently. The displacement between the observation and its counterfactual
   is the basis for every downstream explanation — both "why" (which features
   separate this point from the boundary) and "what if" (what would have to
   change to cross it).

### 2.2 The three-phase workflow

All Phase 1 outputs are consolidated into a single object, `bl_result` (named
`bl_results` in scripts/vignettes by convention), which acts as the
**reproducible anchor** for everything downstream. It stores the data, the
fitted model, the projection matrices, the prediction grid and contours, the
training feature ranges, and the within-class covariance metric — so every
later computation is traceable back to one well-defined pipeline run.

**Phase 1 — Build the pipeline** (data → model → biplot → `bl_result`)

| Function | Role |
|---|---|
| `bl_prepare_data()` / `bl_wrap_data()` | Bring in data: encode classes as binary 0/1, split into train/test, optionally remove outliers via a convex-hull filter (`hull_fraction`) |
| `bl_fit_model()` / `bl_wrap_model()` | Fit (GLM, SVM, NNET, RForest) or wrap (any externally trained model — GAM, XGBoost, custom) a binary classifier |
| `bl_build_projection()` | Compute the PCA or CVA loading matrix that defines the 2D biplot plane, plus the within-class covariance metric used for distance comparisons |
| `bl_build_grid()` | Lay the m × m prediction grid, score it through the model, extract the decision-boundary contour |
| `bl_build_result()` / `bl_assemble()` | Combine the above into the anchor `bl_result` object (one-call convenience wrapper, or step-by-step) |
| `plot_biplotEZ()` / `plot(bl_result)` | Render the biplot: coloured prediction surface, training points (coloured by correctness), variable axes, decision-boundary contour |

**Phase 2 — Global interpretation** (population-level patterns)

| Function | Role |
|---|---|
| `bl_find_boundary()` | For *every* observation, find its nearest decision-boundary point (its counterfactual) and the distance to it |
| `plot(bl_boundary)` / `bl_robustness()` | Decompose each observation's distance-to-boundary into per-variable contributions — a global, per-variable importance ranking. Used to prune weak variables and refit a leaner model |
| `bl_surrogate()` | A simple "spatial" stand-in classifier that assigns predictions purely from which side of the biplot contour an observation falls on — a sanity check on how much the 2D approximation explains of the full model's behaviour |

**Phase 3 — Local interpretation** (a single observation / applicant)

| Function | Role |
|---|---|
| `bl_select_target()` | Designate one observation (by row index, or an external new record) as the subject of analysis |
| `set_filters()` | Encode **actionability constraints** — which variables the subject can realistically change, and in which direction (e.g. "age is fixed", "interest rate can only increase") |
| `bl_find_local_cf()` | Rotate the biplot to the plane that best aligns with this specific observation, search for its nearest *feasible, actionable* counterfactual, and report the minimal feature changes that would flip its prediction |
| `bl_shapley()` | Decompose the path from the observation to its counterfactual into per-variable **Shapley** contributions, classifying each variable as **Supports** (helps cross the boundary) or **Contradicts** (works against it) |
| `bl_find_sparse_cf()` | Produce a **sparse counterfactual**: revert every "Contradicts" and "fixed" variable back to its observed value, leaving only the variables that genuinely need to change — a more realistic, minimal recommendation |

### 2.3 Why distances are measured the way they are (Mahalanobis)

Both the global importance measure (`bl_robustness()` / `plot(bl_boundary)`) and
the local cross-comparison inside `bl_find_local_cf()` need to compare distances
across variables and across different 2D rotations of the biplot on a common
scale. The package standardises these distances using the **within-class
covariance** (`W`) rather than the total variance of each variable — because the
"noise" that matters for a classification problem is the spread *within* each
class, not the total spread (which is partly inflated by the very between-class
separation we want to detect). This is the **squared Mahalanobis distance**,
`d² = vᵀ W⁻¹ v`, and it is the metric CVA itself optimises against, which keeps
the whole pipeline internally consistent. (See
`mahalanobis_technical_note.md` for the full derivation, the Cholesky-based
numerical implementation, and the deliberate diagonal-only approximation used
for per-variable attribution in Phase 2 — full Shapley decomposition of the
Mahalanobis distance would be theoretically ideal there but is computationally
infeasible at population scale.)

---

## 3. The intended user and use case

The package is aimed at **data scientists, analysts, and researchers** who have
already trained (or have access to) a binary classification model and need to
**explain it to a non-technical stakeholder** or **justify/audit individual
decisions**, in domains where:

- decisions affect individuals and must be explainable (credit/loan approval,
  clinical diagnosis, fraud flags, admissions, etc.);
- stakeholders want **actionable** answers — not just "why", but "what would
  need to change";
- some explanatory variables are not freely changeable (e.g. age, gender, a
  lender's own pricing decisions), so explanations must respect real-world
  constraints; and
- a visual, geometric explanation aids communication with non-technical
  audiences (regulators, loan officers, clinicians, applicants themselves).

Two worked examples ship with the package and illustrate the intended use:

- **Iris** (toy/teaching example, Phases 1–3 end to end).
- **Loan-default prediction** (`vignettes/Boundary_Logic_loan_default_workflow.Rmd`,
  45,000 personal-loan applications, an XGBoost model): a realistic
  credit-risk workflow that demonstrates domain filtering, feature pruning
  driven by Phase 2 importance, business-motivated actionability constraints
  (e.g. "age is fixed", "interest rate can only increase"), explanation of a
  brand-new external applicant, and — notably — a **side-by-side comparison
  with SHAP** on the very same model. That comparison crystallises the
  package's core positioning: *SHAP explains why the model's score is what it
  is relative to an average case; Boundary Logic locates the observation
  relative to the decision boundary and identifies the smallest, feasible
  change that would alter the decision.* The two are complementary, not
  competing.

---

## 4. Domain-specific terminology

A glossary for readers without prior exposure to this methodology or to biplot
geometry:

| Term | Meaning in this context |
|---|---|
| **Biplot** | A 2D scatter plot that simultaneously shows projected data points *and* axes representing the original variables — lets you read off both "where is this observation" and "which direction does each original feature point in" on the same picture. |
| **Projection / Z-space** | The act (and result) of mapping high-dimensional data down to the 2D biplot plane. "Z-space" = the 2D projected coordinate system; "X-space" = the original, full-dimensional feature space. |
| **PCA (Principal Component Analysis)** | An *unsupervised* projection method that finds the 2D plane preserving the most variance in the data — does not use the class labels. |
| **CVA (Canonical Variate Analysis)** | A *supervised* projection method that finds the 2D plane that best *separates the classes* — uses the class labels and the within-class covariance structure. |
| **Loading matrix (V)** and its **inverse (tV)** | The matrices that convert between X-space and Z-space (forward projection and back/inverse projection respectively). |
| **Decision boundary** | The surface in feature space where the classifier's predicted probability equals the cutoff (0.5). In this package it is *approximated* by a contour line drawn on the 2D prediction grid. |
| **Prediction grid / contour** | A fine m × m lattice of points across the biplot plane, each scored through the model; the contour line at probability = cutoff traces the approximate decision boundary. |
| **Counterfactual** | A hypothetical version of an observation — found by moving it to the nearest point on the decision boundary and back-projecting to feature space — that the model would classify *differently*. Answers "what would this observation have looked like if the prediction had flipped?" |
| **Back-projection / inverse projection** | Mapping a point from the 2D Z-space back to the original p-dimensional feature space, so a geometric finding (e.g. a boundary point) can be read as concrete feature values. |
| **Distance-to-boundary** | How far an observation sits from the (approximated) decision boundary — used as a proxy for "how confidently/robustly is this case classified" and, aggregated, as a global per-variable importance measure. |
| **Actionability constraint** | A real-world restriction on how a variable may change in a counterfactual search — e.g. `"increase"`, `"decrease"`, `"fixed"` (immovable, like age), or a bounded range. Encoded via `set_filters()`. |
| **Sparse counterfactual** | A pared-down counterfactual in which only the variables that *genuinely help* (the "Supports" set) are changed; variables that work against the flip ("Contradicts") or are fixed are reverted to their observed values — yielding a smaller, more realistic recommendation. |
| **Shapley value / Shapley attribution** | A method from cooperative game theory that fairly divides a quantity (here, the change needed to cross the boundary, or — in SHAP — the prediction itself) among the contributing variables, by averaging each variable's marginal contribution across all possible orderings/subsets. Classifies each variable as **Supports** or **Contradicts** the flip. |
| **SHAP (SHapley Additive exPlanations)** | The most widely used Shapley-based attribution method in ML practice; explains *why a model's score is what it is* relative to a baseline. Used in this package's vignette purely as an external comparison/yardstick — Boundary Logic is not built on SHAP. |
| **Mahalanobis distance** | A distance measure that accounts for the covariance structure of the data (here, the *within-class* covariance `W`), so that comparisons across variables — and across different 2D rotations of the biplot — are placed on a statistically meaningful common scale, rather than the naive Euclidean distance. |
| **Within-class covariance (W)** | The pooled covariance of the features *within* each class (as opposed to total variance, which is inflated by *between*-class separation). The "right" noise model for standardising classification-relevant distances; also the metric CVA itself optimises against. |
| **Convex hull / training envelope (`train_ranges`, `polygon`)** | The geometric and per-feature bounds of the training data, used to (a) keep the rendered biplot focused on the populated region and (b) flag/constrain counterfactuals that would fall outside realistic, observed feature combinations. |
| **Surrogate model** | A deliberately simple "stand-in" classifier that predicts purely from which side of the biplot's contour line an observation falls — used to gauge how much of the full model's decision behaviour the 2D approximation actually captures. |
| **Confusion categories (TP/TN/FP/FN)** | True Positive / True Negative / False Positive / False Negative — the four possible outcomes of comparing a binary prediction to the true label; used throughout the package's plots as a consistent colour scheme (red/blue/purple/orange) and to identify the most "interesting" cases to explain (e.g. False Negatives — missed positive cases — are often the most actionable to investigate). |
| **Local vs. global interpretation** | *Local* = explaining one specific observation/decision (Phase 3); *global* = characterising patterns across the whole population (Phase 2). |

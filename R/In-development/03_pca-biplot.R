############################################################
# 3D PCA biplot with analytic decision hyperplane
# Data: iris (built-in), binary outcome: Species == "versicolor"
# Predictors: Sepal.Length (x1), Sepal.Width (x2), Petal.Length (x3)
# Method: logistic GLM in original space; hyperplane transformed to PCA
#         space and rendered as a surface; intersection with PC3=0 plane
#         shown as a black curve (the 2D biplot boundary)
# Produces: figure used in
#           posts/counterfactual-explanations/index.qmd
############################################################


# --------------------------------------------------------------------------
# fig-plot-3d-PCA-Iris
# --------------------------------------------------------------------------

## ---- fig-plot-3d-PCA-Iris ----

if (!requireNamespace("plotly",   quietly = TRUE)) install.packages("plotly")
if (!requireNamespace("reshape2", quietly = TRUE)) install.packages("reshape2")
library(plotly)
library(reshape2)

# --------------------------------------------------------------------------
# 1) Prepare data and train/test split
# --------------------------------------------------------------------------

X  <- iris[, 1:3]                                 # Sepal.Length, Sepal.Width, Petal.Length
names(X) <- c("x1", "x2", "x3")
Y  <- as.integer(iris$Species == "versicolor")
df <- data.frame(X, Y)

set.seed(121)
train_idx  <- sample(nrow(X), floor(4 / 5 * nrow(X)))
train_data <- df[train_idx, ]
test_data  <- df[-train_idx, ]

# --------------------------------------------------------------------------
# 2) Logistic regression in original feature space
# --------------------------------------------------------------------------

fit    <- glm(Y ~ x1 + x2 + x3, data = df, family = binomial())
b      <- coef(fit)
n_orig <- c(b["x1"], b["x2"], b["x3"])  # normal vector to the GLM hyperplane

# --------------------------------------------------------------------------
# 3) PCA on standardised training data
# --------------------------------------------------------------------------

center <- apply(X[train_idx, ], 2, mean)
scalev <- apply(X[train_idx, ], 2, sd)
x_mean <- colMeans(X[train_idx, ])

svdx <- svd(scale(X[train_idx, ]))
V3   <- svdx$v[, 1:3]                             # all 3 PCA loading vectors

# Project all data into PCA space using training-set standardisation
X.st <- scale(X, center = center, scale = scalev)
Z    <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1", "PC2", "PC3")

# --------------------------------------------------------------------------
# 4) Colour points by predicted class (not true label)
# --------------------------------------------------------------------------

phat       <- predict(fit, type = "response", newdata = X)
pred_class <- ifelse(phat >= 0.5, 1, 0)
Z$col      <- ifelse(pred_class == 1, "red", "blue")

# --------------------------------------------------------------------------
# 5) Anchor point: orthogonal projection of the training mean onto the
#    GLM hyperplane — avoids the origin drifting off the visible surface
# --------------------------------------------------------------------------

dist_to_plane <- (b[1] + sum(n_orig * x_mean)) / sum(n_orig^2)
x0_orig       <- x_mean - dist_to_plane * n_orig

# --------------------------------------------------------------------------
# 6) Transform hyperplane normal and anchor point into PCA space
# --------------------------------------------------------------------------

n_pca  <- as.numeric(t(V3) %*% n_orig)
x0_st  <- (x0_orig - center) / scalev
Z0     <- as.numeric(x0_st %*% V3)
PC10   <- Z0[1]; PC20 <- Z0[2]; PC30 <- Z0[3]

# --------------------------------------------------------------------------
# 7) Build PC1 x PC2 grid; solve analytically for PC3 on the hyperplane
#    n1*(PC1-PC1_0) + n2*(PC2-PC2_0) + n3*(PC3-PC3_0) = 0
# --------------------------------------------------------------------------

PC1_seq <- seq(min(Z$PC1), max(Z$PC1), length.out = 80)
PC2_seq <- seq(min(Z$PC2), max(Z$PC2), length.out = 80)
grid    <- expand.grid(PC1 = PC1_seq, PC2 = PC2_seq)

n1 <- n_pca[1]; n2 <- n_pca[2]; n3 <- n_pca[3]

grid$PC3 <- PC30 - (n1 * (grid$PC1 - PC10) + n2 * (grid$PC2 - PC20)) / n3
surf_mat <- acast(grid, PC2 ~ PC1, value.var = "PC3")

PC1_rng <- range(Z$PC1)
PC2_rng <- range(Z$PC2)
PC3_rng <- range(Z$PC3 * 1.5)                     # expand z-range slightly for legibility

# --------------------------------------------------------------------------
# 8) Intersection curve: hyperplane ∩ PC3 = 0 plane
#    This is the decision boundary as seen in the 2D biplot (top-down view)
# --------------------------------------------------------------------------

PC1_line <- seq(min(Z$PC1), max(Z$PC1), length.out = 200)
PC2_line <- PC20 + (n3 * PC30 - n1 * (PC1_line - PC10)) / n2
valid    <- PC2_line >= min(Z$PC2) & PC2_line <= max(Z$PC2)

PC1_line <- PC1_line[valid]
PC2_line <- PC2_line[valid]
PC3_line <- rep(0, length(PC1_line))

# --------------------------------------------------------------------------
# 9) Build PCA biplot with analytic hyperplane
# --------------------------------------------------------------------------

p <- plot_ly()

# Data points coloured by predicted class
p <- p |> add_markers(
  data = Z,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 5, color = Z$col, opacity = 0.8),
  showlegend = FALSE
)

# Variable axes as vectors from the origin
vars <- colnames(iris[, 1:3])
for (i in seq_len(3)) {
  p <- p |> add_trace(
    x = c(0, V3[i, 1]),
    y = c(0, V3[i, 2]),
    z = c(0, V3[i, 3]),
    type = "scatter3d",
    mode = "lines+text",
    text = c("", vars[i]),
    textposition = "top center",
    line = list(color = "#5E88FC", width = 5, dash = "dashed"),
    marker = list(color = 0),
    showlegend = FALSE
  )
}

# Decision hyperplane surface
p <- p |> add_surface(
  x = PC1_seq,
  y = PC2_seq,
  z = surf_mat,
  opacity = 0.35,
  showscale = FALSE,
  colorscale = list(c(0, "green"), c(1, "green")),
  name = "Decision Hyperplane",
  showlegend = FALSE
)

# Intersection curve (the 2D boundary when viewed from above)
p <- p |> add_trace(
  x = PC1_line,
  y = PC2_line,
  z = PC3_line,
  type = "scatter3d",
  mode = "lines",
  line = list(color = "black", width = 6),
  name = "Hyperplane ∩ PC3=0",
  showlegend = FALSE
)

p <- p |> layout(
  title = "",
  scene = list(
    xaxis = list(title = "PC1", range = PC1_rng),
    yaxis = list(title = "PC2", range = PC2_rng),
    zaxis = list(title = "PC3", range = PC3_rng),
    camera = list(eye = list(x = 6.4, y = 6.4, z = 6.9)),
    aspectmode = "manual",
    aspectratio = list(
      x = diff(PC1_rng),
      y = diff(PC2_rng),
      z = diff(PC3_rng)
    )
  )
)

p

# htmlwidgets::saveWidget(p, "plot3d.html", selfcontained = TRUE)

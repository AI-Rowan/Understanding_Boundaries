# ==============================================================
# 1) Libraries
# ==============================================================

library(plotly)
library(reshape2)
library(gbm)
library(mgcv)     # used only to smooth the GBM boundary in PCA space

# ==============================================================
# 2) Prepare 4D iris data
# ==============================================================

X <- iris[, 1:4]
names(X) <- c("x1","x2","x3","x4")
Y <- as.integer(iris$Species == "versicolor")

df <- data.frame(X, Y)

# ==============================================================
# 3) Fit GBM in ORIGINAL 4D space
# ==============================================================

gbm_fit <- gbm(
  formula = Y ~ .,
  data    = df,
  distribution = "bernoulli",
  n.trees = 3000,
  interaction.depth = 3,
  shrinkage = 0.01,
  n.minobsinnode = 5,
  bag.fraction = 0.8,
  verbose = FALSE
)

# Function for prediction
gbm_pred <- function(newdata) {
  predict(gbm_fit, newdata = newdata, n.trees = gbm_fit$n.trees, type = "response")
}

# ==============================================================
# 4) PCA (4D -> 3D)
# ==============================================================

X.st   <- scale(X)
center <- attr(X.st, "scaled:center")
scalev <- attr(X.st, "scaled:scale")

svdx <- svd(X.st)
V3   <- svdx$v[, 1:3]

Z <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1","PC2","PC3")
Z$col <- ifelse(Y == 1, "red", "blue")

PC1_rng <- range(Z$PC1)
PC2_rng <- range(Z$PC2)
PC3_rng <- range(Z$PC3)

# ==============================================================
# 5) Build a dense 3D PCA grid
# ==============================================================

grid_PCA <- expand.grid(
  PC1 = seq(PC1_rng[1], PC1_rng[2], length.out = 25),
  PC2 = seq(PC2_rng[1], PC2_rng[2], length.out = 25),
  PC3 = seq(PC3_rng[1], PC3_rng[2], length.out = 25)
)

# ==============================================================
# 6) Convert PCA grid --> original 4D feature space
# ==============================================================

# PCA inverse: X.st = Z * t(V3)
Xst_grid <- as.matrix(grid_PCA) %*% t(V3)

# Undo standardization: X = X.st * scale + center
Xgrid <- sweep(Xst_grid, 2, scalev, "*")
Xgrid <- sweep(Xgrid,     2, center, "+")
colnames(Xgrid) <- c("x1","x2","x3","x4")

# ==============================================================
# 7) Predict GBM probabilities on the grid
# ==============================================================

p_grid <- gbm_pred(as.data.frame(Xgrid))

eps <- 0.03
idx <- which(abs(p_grid - 0.5) < eps)
Z_boundary <- grid_PCA[idx, ]    # boundary cloud in PCA space

# ==============================================================
# 8) Fit smooth surface PC3 = f(PC1,PC2)
# ==============================================================

smooth_fit <- gam(PC3 ~ s(PC1, PC2, k = 25), data = Z_boundary)

PC1_seq <- seq(PC1_rng[1], PC1_rng[2], length.out = 100)
PC2_seq <- seq(PC2_rng[1], PC2_rng[2], length.out = 100)

grid2D <- expand.grid(PC1 = PC1_seq, PC2 = PC2_seq)
grid2D$PC3 <- predict(smooth_fit, newdata = grid2D)

# reshape to matrix
surf_mat <- acast(grid2D, PC2 ~ PC1, value.var = "PC3")

# ==============================================================
# 9) Intersection curve: where PC3 = 0
# ==============================================================

cls <- contourLines(
  x = PC1_seq,
  y = PC2_seq,
  z = surf_mat,
  levels = 0.5
)

# ==============================================================
# 10) Build Plotly 3D PCA biplot + GBM surface + intersection
# ==============================================================
{
p <- plot_ly()

# PCA POINTS
p <- p |> add_markers(
  data = Z,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 5, color = Z$col, opacity = 0.8),
  showlegend = FALSE
)

# PCA VARIABLE VECTORS (4 variables → 4 arrows)
vars <- colnames(X)
for (i in 1:4) {
  p <- p |> add_trace(
    x = c(0, V3[i,1]),
    y = c(0, V3[i,2]),
    z = c(0, V3[i,3]),
    type = "scatter3d", mode = "lines+text",
    text = c("", vars[i]),
    textposition = "top center",
    line = list(color = "#5E88FC", width = 5, dash = "dash"),
    showlegend = FALSE
  )
}

# NONLINEAR DECISION SURFACE (smooth GAM fitted to GBM boundary)
p <- p |> add_surface(
  x = PC1_seq,
  y = PC2_seq,
  z = surf_mat,
  opacity = 0.45,
  showscale = FALSE,
  colorscale = list(c(0,"green"), c(1,"green")),
  name = "GBM Decision Surface"
)

# ADD INTERSECTION CURVE WHERE PC3 = 0
for (cl in cls) {
  p <- p |> add_trace(
    x = cl$y,
    y = cl$x,
    z = rep(0, length(cl$x)),
    type = "scatter3d",
    mode = "lines",
    line = list(color = "black", width = 7),
    name = "PC3 = 0 Boundary Line"
  )
}

# Layout
p <- p |> layout(
  title = "3D PCA Biplot with Smoothed GBM Decision Surface",
  scene = list(
    xaxis=list(title="PC1"),
    yaxis=list(title="PC2"),
    zaxis=list(title="PC3"),
    aspectmode="data"
  )
)

p
}

# ==============================================================
# 1) Libraries
# ==============================================================

library(plotly)
library(mgcv)
library(reshape2)

# ==============================================================
# 2) Prepare iris 4D data
# ==============================================================

X <- iris[, 1:4]   # all four flower measurements
names(X) <- c("x1","x2","x3","x4")
Y <- as.integer(iris$Species == "versicolor")

df <- data.frame(X, Y)

# ==============================================================
# 3) Fit a 4D binomial GAM in ORIGINAL space
# ==============================================================

gam_fit <- gam(
  Y ~ s(x1,k=4) + s(x2,k=4) + s(x3,k=5) + s(x4,k=4),
  data = df,
  family = binomial()
)

# ==============================================================
# 4) PCA(4D → 3D)
# ==============================================================

X.st   <- scale(X)
center <- attr(X.st, "scaled:center")
scalev <- attr(X.st, "scaled:scale")

svdx <- svd(X.st)
V3   <- svdx$v[, 1:3]   # first 3 principal axes, 4×3 matrix

# PCA scores of the data (4D → 3D)
Z <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1","PC2","PC3")
Z$col <- ifelse(Y == 1, "red", "blue")

PC1_rng <- range(Z$PC1) * 1.25
PC2_rng <- range(Z$PC2) * 1.25
PC3_rng <- range(Z$PC3) * 1.25

# ==============================================================
# 5) Build a 3D PCA grid (needed for nonlinear surface)
# ==============================================================

grid_PCA <- expand.grid(
  PC1 = seq(PC1_rng[1], PC1_rng[2], length.out=125),
  PC2 = seq(PC2_rng[1], PC2_rng[2], length.out=125),
  PC3 = seq(PC3_rng[1], PC3_rng[2], length.out=125)
)

# ==============================================================
# 6) Convert PCA grid → original 4D raw space
# ==============================================================

# Inverse PCA: X.st = Z * t(V3)
Xst_grid <- as.matrix(grid_PCA) %*% t(V3)     # gives 4 dims

# Undo scaling: X = X.st * scale + center
Xgrid <- sweep(Xst_grid, 2, scalev, "*")
Xgrid <- sweep(Xgrid, 2, center, "+")
colnames(Xgrid) <- c("x1","x2","x3","x4")

# ==============================================================
# 7) Predict GAM probabilities on the full 4D grid
# ==============================================================

p_grid <- predict(gam_fit, newdata=as.data.frame(Xgrid), type="response")

# keep points near decision boundary p ≈ 0.5
eps <- 0.05
idx <- which(abs(p_grid - 0.5) < eps)
Z_boundary <- grid_PCA[idx, ]   # in PCA-space

# ==============================================================
# 8) Fit smooth surface in PCA space: PC3 = f(PC1, PC2)
# ==============================================================

smooth_fit <- gam(PC3 ~ s(PC1,PC2,k=40), data=Z_boundary)

PC1_seq <- seq(PC1_rng[1], PC1_rng[2], length.out=80)
PC2_seq <- seq(PC2_rng[1], PC2_rng[2], length.out=80)

grid2D <- expand.grid(PC1=PC1_seq, PC2=PC2_seq)
grid2D$PC3 <- predict(smooth_fit, newdata=grid2D)

surf_mat <- acast(grid2D, PC2 ~ PC1, value.var = "PC3")


# ==============================================================
# 9) Intersection curve: where PC3 = 0  (contour level 0)
# ==============================================================

# Generate contour lines for the level PC3 = 0
cls <- contourLines(
  x = PC1_seq,
  y = PC2_seq,
  z = surf_mat,
  levels = 0.5
)

# ==============================================================
# 10) Plot in 3D PCA space
# ==============================================================

p <- plot_ly()

# data points
p <- p |> add_markers(
  data = Z,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 5, color = Z$col, opacity = 0.85),
  showlegend = FALSE
)

# PCA loading vectors (now 4 variables → 4 arrows)
vars <- colnames(iris[, 1:4])
for (i in 1:4) {
  p <- p |> add_trace(
    x = c(0, V3[i,1]),
    y = c(0, V3[i,2]),
    z = c(0, V3[i,3]),
    type = "scatter3d",
    mode = "lines+text",
    text = c("", vars[i]),
    textposition = "top center",
    line = list(color = "#5E88FC", width = 5, dash = "dashed"),
    marker = list(color = 0),
    showlegend = FALSE
  )
}

# smooth nonlinear decision surface
p <- p |> add_surface(
  x = PC1_seq,
  y = PC2_seq,
  z = surf_mat,
  opacity = 0.45,
  showscale = FALSE,
  colorscale = list(c(0,"green"), c(1,"green"))
)


# Add each contour line to the plot
for (cl in cls) {
  p <- p |> add_trace(
    x = cl$y,
    y = cl$x,
    z = rep(0, length(cl$x)),   # PC3 = 0 plane
    type = "scatter3d",
    mode = "lines",
    line = list(color = "black", width = 6),
    name = "Intersection PC3 = 0"
  )
}

p |> layout(
  title = "3D PCA Biplot with GAM Decision Surface (4D → 3D PCA)",
  scene = list(
    xaxis=list(title="PC1"),
    yaxis=list(title="PC2"),
    zaxis=list(title="PC3"),
    aspectmode="data"
  )
)



# ==============================================================
# 11) Plot just the boundary points (p ≈ 0.5) in PCA space
# ==============================================================

p <- plot_ly()

# PCA data points
p <- p |> add_markers(
  data = Z,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 5, color = Z$col, opacity = 0.85),
  showlegend = FALSE
)

# PCA variable loading axes
vars <- colnames(X)
for (i in 1:ncol(X)) {
  p <- p |> add_trace(
    x = c(0, V3[i,1]),
    y = c(0, V3[i,2]),
    z = c(0, V3[i,3]),
    type = "scatter3d",
    mode = "lines+text",
    text = c("", vars[i]),
    textposition = "top center",
    line = list(color = "#5E88FC", width = 5, dash = "dash"),
    showlegend = FALSE
  )
}

# GAM decision boundary point cloud (translucent green)
p <- p |> add_markers(
  data = Z_boundary,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(
    size = 2,
    color = "green",
    opacity = 0.35
  ),
  name = "Decision Boundary (GAM p≈0.5)"
)

# Layout
p <- p |> layout(
  title = "3D PCA Biplot with GAM Decision Boundary (Points Only)",
  scene = list(
    xaxis = list(title = "PC1"),
    yaxis = list(title = "PC2"),
    zaxis = list(title = "PC3"),
    aspectmode = "data"
  )
)

p


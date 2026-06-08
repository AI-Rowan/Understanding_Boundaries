# --------------------------------------------------------------
# 1) Load libraries
# --------------------------------------------------------------
library(plotly)

# --------------------------------------------------------------
# 2) Prepare the iris dataset
# --------------------------------------------------------------
X <- iris[, 1:3]   # Sepal.Length, Sepal.Width, Petal.Length
names(X) <- c("x1","x2","x3")
Y <- as.integer(iris$Species == "versicolor")

# --------------------------------------------------------------
# 3) Fit logistic regression in ORIGINAL space
# --------------------------------------------------------------
fit <- glm(Y ~ x1 + x2 + x3, data = X, family = binomial())
b <- coef(fit)

# --------------------------------------------------------------
# 4) PCA on standardised data
# --------------------------------------------------------------
X.st <- scale(X)
center <- attr(X.st, "scaled:center")
scalev <- attr(X.st, "scaled:scale")

svdx <- svd(X.st)
V <- svdx$v            # PCA loadings matrix
V3 <- V[, 1:3]         # only first 3 PCs

# PCA scores of original data
Z <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1","PC2","PC3")
Z$col <- ifelse(Y == 1, "red", "blue")

# PCA bounding box
PC1_rng <- range(Z$PC1)
PC2_rng <- range(Z$PC2)
PC3_rng <- range(Z$PC3)

# --------------------------------------------------------------
# 5) Generate hyperplane as POINT CLOUD in ORIGINAL space
# --------------------------------------------------------------

# pick a grid for x1 and x2
x1_seq <- seq(min(X$x1), max(X$x1), length.out = 180)
x2_seq <- seq(min(X$x2), max(X$x2), length.out = 180)
grid <- expand.grid(x1 = x1_seq, x2 = x2_seq)

# compute x3 from hyperplane equation
grid$x3 <- -(b[1] + b["x1"]*grid$x1 + b["x2"]*grid$x2) / b["x3"]

# this gives MANY points lying exactly on the decision hyperplane

# --------------------------------------------------------------
# 6) Transform hyperplane points → PCA space
# --------------------------------------------------------------
# standardise
grid_st <- sweep(grid, 2, center, "-")
grid_st <- sweep(grid_st, 2, scalev, "/")

# PCA projection
Z_hyp <- as.data.frame(as.matrix(grid_st) %*% V3)
names(Z_hyp) <- c("PC1","PC2","PC3")

# --------------------------------------------------------------
# 6b) *** KEEP ONLY POINTS INSIDE PCA DATA RANGE *** 
# --------------------------------------------------------------
Z_hyp_limited <- subset(
  Z_hyp,
  PC1 >= PC1_rng[1] & PC1 <= PC1_rng[2] &
    PC2 >= PC2_rng[1] & PC2 <= PC2_rng[2] &
    PC3 >= PC3_rng[1] & PC3 <= PC3_rng[2]
)


# --------------------------------------------------------------
# 7) Convert Z_hyp_limited from point cloud → surface
# --------------------------------------------------------------

library(reshape2)

# Sort unique axes for surface grid
PC1_surf <- sort(unique(Z_hyp_limited$PC1))
PC2_surf <- sort(unique(Z_hyp_limited$PC2))

# Reshape point cloud into a matrix: rows = PC2, cols = PC1
surf_mat <- acast(Z_hyp_limited, PC2 ~ PC1, value.var = "PC3")


# --------------------------------------------------------------
# 8) Build the PCA biplot
# --------------------------------------------------------------
p <- plot_ly()

# Add PCA data points
p <- p |> add_markers(
  data = Z,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 5, color = Z$col, opacity = 0.8),
  showlegend = FALSE
)

# Add PCA variable vectors
vars <- colnames(X)
for (i in 1:3) {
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

# Add hyperplane POINT CLOUD (tiny green points)
p <- p |> add_markers(
  data = Z_hyp_limited,
  x = ~PC1, y = ~PC2, z = ~PC3,
  marker = list(size = 2, color = "green", opacity = 0.4),
  name = "Decision hyperplane"
)

# Layout
p <- p |> layout(
  title = "3D PCA Biplot with Logistic Decision Hyperplane (as point cloud)",
  scene = list(
    xaxis = list(title = "PC1"),
    yaxis = list(title = "PC2"),
    zaxis = list(title = "PC3"),
    aspectmode = "data"
  )
)

p


# --------------------------------------------------------------
# 9) Add surface to PCA biplot
# --------------------------------------------------------------

library(geometry)
tri <- delaunayn(Z_hyp_limited)
s <- p |> add_mesh3d(
  x = Z_hyp_limited$PC1,
  y = Z_hyp_limited$PC2,
  z = Z_hyp_limited$PC3,
  i = tri[,1]-1,
  j = tri[,2]-1,
  k = tri[,3]-1,
  opacity = 0.4,
  color = "green"
)


s <- p |>
  add_surface(
    x = PC1_surf,
    y = PC2_surf,
    z = surf_mat,
    opacity = 0.4,
    showscale = FALSE,
    colorscale = list(c(0, "green"), c(1, "green")),
    name = "Decision Hyperplane"
  )

s

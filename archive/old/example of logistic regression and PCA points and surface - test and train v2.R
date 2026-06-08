# ==============================================================
# 1) Libraries
# ==============================================================

{
if (!requireNamespace("plotly", quietly = TRUE)) install.packages("plotly")
if (!requireNamespace("reshape2", quietly = TRUE)) install.packages("reshape2")
library(plotly)
library(reshape2)
}

# ==============================================================
# 2) Prepare iris data
# ==============================================================
{
X <- iris[, 1:3]   # Sepal.Length, Sepal.Width, Petal.Length
names(X) <- c("x1","x2","x3")
Y <- as.integer(iris$Species == "versicolor")

## split data into test and train
{
  set.seed(121)
  train_idx <- sample(nrow(X), 4/5* nrow(X))
}

X <- X[train_idx, ]
Y <- Y[train_idx]

df <- data.frame(X, Y)

}
# ==============================================================
# 3) Logistic regression in original feature space
# ==============================================================
{
  # fit model to train data
fit <- glm(Y ~ x1 + x2 + x3, data = df, family = binomial())
b <- coef(fit)

# normal vector in ORIGINAL feature space
n_orig <- c(b["x1"], b["x2"], b["x3"])
}
# ==============================================================
# 4) PCA on standardised data
# ==============================================================

{
  # PCA parameters with train data
center <- apply(X, 2, "mean")
scalev <- apply(X, 2, "sd")
x_mean <- colMeans(X)

svdx <- svd(scale(X))
V3 <- svdx$v[, 1:3]   # PCA loading vectors

# apply to test data
X.st <- scale(X, center = center, scale = scalev) # [-train_idx, ]
Y <- Y #[-train_idx]

# PCA scores (data points in PCA space)
Z <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1","PC2","PC3")

# ==============================================================
# 5) BETTER ANCHOR POINT:
#    Orthogonal projection of the mean X onto the logistic hyperplane
# ==============================================================
{
# signed distance from mean to plane
dist_to_plane <- (b[1] + sum(n_orig * x_mean)) / sum(n_orig^2)

# shadow of the mean onto the plane
x0_orig <- x_mean - dist_to_plane * n_orig
}
# ==============================================================
# 6) Transform hyperplane normal and anchor point into PCA space
# ==============================================================
{
# transform normal vector
n_pca <- as.numeric(t(V3) %*% n_orig)

# transform anchor point into PCA coordinates
x0_st <- (x0_orig - center) / scalev
Z0 <- as.numeric(x0_st %*% V3)

PC10 <- Z0[1]
PC20 <- Z0[2]
PC30 <- Z0[3]
}
# ==============================================================
# 7) Build PC1 × PC2 grid and solve for PC3 analytically
# ==============================================================
{
PC1_seq <- seq(min(Z$PC1), max(Z$PC1), length.out = 80)
PC2_seq <- seq(min(Z$PC2), max(Z$PC2), length.out = 80)

grid <- expand.grid(PC1 = PC1_seq, PC2 = PC2_seq)

n1 <- n_pca[1]
n2 <- n_pca[2]
n3 <- n_pca[3]

# Analytic PCA-space hyperplane equation:
# n1*(PC1-PC1_0) + n2*(PC2-PC2_0) + n3*(PC3-PC3_0) = 0
# Solve for PC3:
grid$PC3 <- PC30 - (n1*(grid$PC1 - PC10) + n2*(grid$PC2 - PC20)) / n3

# reshape into matrix for add_surface()
surf_mat <- acast(grid, PC2 ~ PC1, value.var = "PC3")

# PCA bounding box
PC1_rng <- range(Z$PC1)
PC2_rng <- range(Z$PC2)
PC3_rng <- range(Z$PC3*1.5)

}
# ==============================================================
# 8) Intersection curve: hyperplane ∩ (PC3 = 0) plane
# ==============================================================
{
# PC1 range where PC2 is valid
PC1_line <- seq(min(Z$PC1), max(Z$PC1), length.out = 200)

# Compute PC2 on the intersection line
PC2_line <- PC20 + (n3*PC30 - n1*(PC1_line - PC10)) / n2

# Keep only values within PCA bounding box
valid <- PC2_line >= min(Z$PC2) & PC2_line <= max(Z$PC2)

PC1_line <- PC1_line[valid]
PC2_line <- PC2_line[valid]
PC3_line <- rep(0, length(PC1_line))
}

# ==============================================================
# apply to test data
# ==============================================================

X <- iris[, 1:3]   # Sepal.Length, Sepal.Width, Petal.Length
names(X) <- c("x1","x2","x3")
Y <- as.integer(iris$Species == "versicolor")

X.st <- scale(X[-train_idx, ], center = center, scale = scalev) # 
Y <- Y[-train_idx]

# PCA scores (data points in PCA space)
Z <- as.data.frame(X.st %*% V3)
names(Z) <- c("PC1","PC2","PC3")


# ==============================================================
# NEW: colour points by predicted class instead of true species
# ==============================================================

#Z$col <- ifelse(Y == 1, "red", "blue")

# Predicted probabilities from logistic regression
phat <- predict(fit, type = "response", newdata = X[-train_idx, ])

# Predicted class: 1 = versicolor, 0 = not-versicolor
pred_class <- ifelse(phat >= 0.5 , 1, 0)

# Create logical colour vector
#Z$col <- ifelse(pred_class == 1, "red", "blue")

Z$col <- ifelse(pred_class == 1 & Y == 1, "red",
                ifelse(pred_class == 0 & Y == 0, "blue",
                       ifelse(pred_class == 0 & Y == 1, "orange","purple")))

# Optional: if you want a legend label for debugging
# table(True = Y, Predicted = pred_class)
}




# ==============================================================
# 9) Build PCA biplot with analytic hyperplane
# ==============================================================
{
  
  #Z <- Z[-train_idx, ]
  
  p <- plot_ly()
  
  # PCA data points
  p <- p |> add_markers(
    data = Z,
    x = ~PC1, y = ~PC2, z = ~PC3,
    marker = list(size = 5, color = Z$col, opacity = 0.8),
    showlegend = FALSE
  )
  
  # PCA variable axes
  vars <- colnames(iris[, 1:3])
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
  
  # Add smooth hyperplane surface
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
  
  # Layout
  p <- p |> layout(
    title = "",
    scene = list(
      xaxis = list(title="PC1", range=PC1_rng),
      yaxis = list(title="PC2", range=PC2_rng),
      zaxis = list(title="PC3", range=PC3_rng),
      aspectmode = "manual",
      aspectratio = list(
        x = diff(PC1_rng),
        y = diff(PC2_rng),
        z = diff(PC3_rng)
      )
      
    )
    
  )
  
  # Add the intersection curve to the plot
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
  
}

p

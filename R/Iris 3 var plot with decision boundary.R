if (!requireNamespace("plotly", quietly = TRUE)) install.packages("plotly")
library(plotly)

# --- 1) Prepare data ---------------------------------------------------
dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")

# Use first 3 features as predictors
dat <- dat[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Y")]
names(dat)[1:3] <- c("x1", "x2", "x3")
dat[,c(1,2,3)] <- scale(dat[,c(1,2,3)], T, T)

# --- 2) Fit logistic regression ---------------------------------------
fit <- glm(Y ~ x1 + x2 + x3, data = dat, family = binomial())
co  <- coef(fit)
#summary(fit)

# --- 3) Predicted probabilities and classes ----------------------------
dat$phat  <- predict(fit, type = "response")
dat$class <- ifelse(dat$phat >= 0.5, 1, 0)

# --- 4) Decision surface p = 0.5 --------------------------------------
# From b0 + b1*x1 + b2*x2 + b3*x3 = 0 → x3 = -(b0 + b1*x1 + b2*x2)/b3
xr <- range(dat$x1); yr <- range(dat$x2); zr <- range(dat$x3)
xs <- seq(xr[1], xr[2], length.out = 120)
ys <- seq(yr[1], yr[2], length.out = 120)

if (abs(co["x3"]) < 1e-8) stop("x3 coefficient near zero; cannot form plane reliably")

Zmat <- outer(ys, xs, function(yv, xv) {
  -(co["(Intercept)"] + co["x1"]*xv + co["x2"]*yv) / co["x3"]
})

# Mask out-of-range values
Zmat[Zmat < zr[1] | Zmat > zr[2]] <- NA

# --- 5) Colours by predicted class ------------------------------------
cols <- ifelse(dat$Y == 1, "red", "blue")
cols <- ifelse(dat$class == 1, "red", "blue")


# --- 6) Interactive 3D plot -------------------------------------------
p <- plot_ly() |>
  # Points in feature space
  add_markers(
    data = dat,
    x = ~x1, y = ~x2, z = ~x3,
    color = I(cols),
    marker = list(size = 4, opacity = 0.85),
    name = ""
  ) |>
  # Decision surface (p=0.5)
  add_surface(
    x = xs, y = ys, z = Zmat,
    colorscale = list(c(0, "green"), c(1, "green")),
    opacity = 0.35,
    showscale = FALSE,
    name = "Decision surface (p=0.5)"
  ) |>
  layout(
    scene = list(
      aspectmode = "manual",
      aspectratio = list(x = 1, y = 1, z = 1),  # <- Equal scaling
      xaxis = list(title = "Sepal.Length"),
      yaxis = list(title = "Sepal.Width"),
      zaxis = list(title = "Petal.Length"),
      camera = list(eye = list(x = 1.4, y = 1.4, z = 0.9))
    ),
    legend = list(orientation = "h", x = 0.25, y = 1.05),
    showlegend = FALSE
  )

p


# ==========================================================
# 7) Target point + orthogonal projection onto the hyperplane
#    Hyperplane: b0 + b1*x1 + b2*x2 + b3*x3 = 0  (p = 0.5)
# ==========================================================

# --- Choose a target data point (by row index) -------------
target_i <- 10  # <-- change this to whichever row you want
target_i <- 1:10  # <-- change this to whichever row you want

x_t <- as.numeric(dat[target_i, c("x1","x2","x3")])  # target point in scaled space
names(x_t) <- c("x1","x2","x3")

# --- Plane normal vector and signed margin -----------------
b0 <- unname(co["(Intercept)"])
b  <- unname(co[c("x1","x2","x3")])                  # normal vector to the plane
names(b) <- c("x1","x2","x3")

eta_t <- b0 + sum(b * x_t)                           # signed "logit margin" at target
b_norm2 <- sum(b^2)

# --- Orthogonal projection of target onto the plane --------
# x_proj = x - (eta / ||b||^2) * b
x_proj <- x_t - (eta_t / b_norm2) * b
names(x_proj) <- c("x1","x2","x3")

##
#x_proj
#Sepal.Length  Sepal.Width Petal.Length 
#-0.9963581   -0.6331484   -1.3932216 

# Sanity check: projected point should satisfy plane equation ~ 0
eta_proj <- b0 + sum(b * x_proj)
cat("Target eta:", eta_t, "\nProjected eta (should be ~0):", eta_proj, "\n")

# Optional: distance from target to plane (in scaled feature space)
dist_to_plane <- abs(eta_t) / sqrt(b_norm2)
cat("Orthogonal distance to plane:", dist_to_plane, "\n")

# --- Add target + projected point + connecting segment -----
p <- p |>
  add_markers(
    x = x_t["x1"], y = x_t["x2"], z = x_t["x3"],
    marker = list(size = 9, symbol = "diamond", color = "black"),
    name = "Target point",
    showlegend = FALSE
  ) |>
  add_markers(
    x = x_proj["x1"], y = x_proj["x2"], z = x_proj["x3"],
    marker = list(size = 8, symbol = "circle", color = "green"),
    name = "Projection on plane",
    showlegend = FALSE
  ) |>
  add_trace(
    x = c(x_t["x1"], x_proj["x1"]),
    y = c(x_t["x2"], x_proj["x2"]),
    z = c(x_t["x3"], x_proj["x3"]),
    type = "scatter3d", mode = "lines",
    line = list(width = 6, color = "black"),
    name = "Projection line",
    showlegend = FALSE
  )

p


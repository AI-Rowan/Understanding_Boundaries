# --- Setup -------------------------------------------------------------
# We'll use the first three iris variables as inputs:
# X1 = Sepal.Length (x-axis)
# X2 = Sepal.Width  (y-axis)
# X3 = Petal.Length (z-axis)
# Target: Y = 1 if Species == "versicolor", else 0.

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")

# Keep only the three inputs used on axes
dat <- dat[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Y")]
names(dat)[1:3] <- c("x1","x2","x3")

# --- Fit logistic regression (GLM binomial) ---------------------------
fit <- glm(Y ~ x1 + x2 + x3, data = dat, family = binomial())
co <- coef(fit)  # (Intercept), x1, x2, x3

# --- Build decision surface p = 0.5 -----------------------------------
# b0 + b1*x1 + b2*x2 + b3*x3 = 0  =>  x3 = -(b0 + b1*x1 + b2*x2) / b3
if (abs(co["x3"]) < 1e-10) stop("Decision surface is nearly vertical wrt x3 (coef x3 ~ 0).")

xr <- range(dat$x1); yr <- range(dat$x2); zr <- range(dat$x3)
xs <- seq(xr[1], xr[2], length.out = 120)
ys <- seq(yr[1], yr[2], length.out = 120)

Zmat <- outer(xs, ys, function(xx, yy) {
  -(co["(Intercept)"] + co["x1"]*xx + co["x2"]*yy) / co["x3"]
})

# Clip to observed z-range so the surface stays in frame
Zmat[Zmat < zr[1] | Zmat > zr[2]] <- NA

# --- Colour points by observed Y (red = 1, blue = 0) ------------------
cols <- ifelse(dat$Y == 1, "red", "blue")

# --- 3D Visualisation with rgl ----------------------------------------
if (!requireNamespace("rgl", quietly = TRUE)) install.packages("rgl")
library(rgl)

open3d()
bg3d("white")
par3d(windowRect = c(60, 60, 1000, 850))

# Scatter: inputs on axes, target as colours
spheres3d(dat$x1, dat$x2, dat$x3, radius = 0.05, color = cols)

# Decision surface (p=0.5): translucent green
surface3d(xs, ys, Zmat,
          color = rgb(0, 1, 0, alpha = 0.05),
          front = "fill", back = "fill", specular = "black")

# Axes & labels
axes3d(c('x','y','z'), cex = 1.1)
title3d(xlab = "Sepal.Length (x1)",
        ylab = "Sepal.Width (x2)",
        zlab = "Petal.Length (x3)")

# Simple legend
texts3d(rep(xr[2], 2), rep(yr[2], 2), zr[2] + c(0.1, 0.3),
        texts = c("Y=1 (versicolor)", "Y=0 (setosa/virginica)"),
        color = c("red","blue"), cex = 1.2)

rglwidget()

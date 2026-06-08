# ---- 1) Simulate a 2-feature classification dataset ----
set.seed(1)
n  <- 250
x1 <- rnorm(n, 0, 1.0)
x2 <- rnorm(n, 0, 1.0)

eta <- -0.5 + 1.2*x1 - 0.8*x2
p   <- 1/(1 + exp(-eta))
y   <- rbinom(n, size = 1, prob = p)

dat <- data.frame(x1, x2, y)

# ---- 2) Fit least-squares hyperplane (OLS on 0/1 outcome) ----
ols <- lm(y ~ x1 + x2, data = dat)
b0  <- coef(ols)[1]; b1 <- coef(ols)[2]; b2 <- coef(ols)[3]
summary(ols)

# Predicted probabilities and classes
dat$yhat  <- predict(ols)
dat$class <- ifelse(dat$yhat >= 0.5, 1, 0)

# ---- 3) Prepare plane grid ----
xr <- range(dat$x1); yr <- range(dat$x2)
xs <- seq(xr[1], xr[2], length.out = 60)
ys <- seq(yr[1], yr[2], length.out = 60)
Zmat <- outer(xs, ys, function(xx, yy) b0 + b1*xx + b2*yy)

# ---- 4) Decision boundary on the plane (ŷ = 0.5) ----
x_line <- seq(xr[1], xr[2], length.out = 200)
y_line <- (0.5 - b0 - b1*x_line) / b2
z_line <- rep(0.5, length(x_line))
keep <- y_line >= yr[1] & y_line <= yr[2]
x_line <- x_line[keep]; y_line <- y_line[keep]; z_line <- z_line[keep]

# ---- 5) 3D visualisation ----
if (!requireNamespace("rgl", quietly = TRUE)) install.packages("rgl")
library(rgl)

open3d()
bg3d("white")
par3d(windowRect = c(50, 50, 900, 800))

# Colours by predicted class
cols <- ifelse(dat$class == 1, "red", "blue")

# Plot points
spheres3d(dat$x1, dat$x2, dat$y, radius = 0.09, color = cols)

# Plot translucent green plane
surface3d(xs, ys, Zmat,
          color = rgb(0, 0.6, 0, alpha = 0.15),
          front = "fill", back = "fill", specular = "black")

# Decision boundary line
lines3d(x_line, y_line, z_line, color = "Red", lwd = 4)

# Axes and labels
axes3d(c('x','y','z'), cex = 1.0)
title3d(xlab = "X1", ylab = "X2", zlab = "Y (0/1)")
rglwidget()

if (!requireNamespace("plotly",   quietly = TRUE)) install.packages("plotly")
library(plotly)

# --------------------------------------------------------------------------
# 1) Prepare data
# --------------------------------------------------------------------------

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Sepal.Width", "Petal.Length", "Y")]
names(dat) <- c("x1", "x2", "Y")  # x1 = Sepal.Width, x2 = Petal.Length
dat[, c(1, 2)] <- scale(dat[, c(1, 2)], center = TRUE, scale = TRUE)

# --------------------------------------------------------------------------
# 2) Fit logistic regression
# --------------------------------------------------------------------------

fit <- glm(Y ~ x1 + x2, data = dat, family = binomial())
co  <- coef(fit)
dat$pred <- predict(fit, newdata = dat, type = "response")

# --------------------------------------------------------------------------
# 3) Prediction grid for the logistic surface
# --------------------------------------------------------------------------

xr <- range(dat$x1); yr <- range(dat$x2)
xs <- seq(xr[1], xr[2], length.out = 120)
ys <- seq(yr[1], yr[2], length.out = 120)

Zmat <- outer(ys, xs, function(yv, xv) {
  1 / (1 + exp(-(co["(Intercept)"] + co["x1"] * xv + co["x2"] * yv)))
})

# --------------------------------------------------------------------------
# 4) Analytic decision boundary line (p = 0.5 → linear equation in x1, x2)
# --------------------------------------------------------------------------

x_line <- seq(xr[1], xr[2], length.out = 200)
y_line <- -(co["(Intercept)"] + co["x1"] * x_line) / co["x2"]
z_line <- rep(0.5, length(x_line))
keep   <- y_line >= yr[1] & y_line <= yr[2]
x_line <- x_line[keep]; y_line <- y_line[keep]; z_line <- z_line[keep]

# --------------------------------------------------------------------------
# 5) Point colours by predicted class
# --------------------------------------------------------------------------

cols <- ifelse(dat$pred >= 0.5, "red", "blue")

# --------------------------------------------------------------------------
# 6) Build interactive 3D plot
# --------------------------------------------------------------------------

p <- plot_ly() |>
  add_markers(
    data = dat,
    x = ~x1, y = ~x2, z = ~Y,
    color = I(cols),
    marker = list(size = 4, opacity = 0.85),
    name = ""
  ) |>
  add_surface(
    x = xs, y = ys, z = Zmat,
    colorscale = list(c(0, "green"), c(1, "green")),
    opacity = 0.35,
    showscale = FALSE,
    name = "Logistic surface"
  ) |>
  add_trace(
    x = x_line, y = y_line, z = z_line,
    type = "scatter3d", mode = "lines",
    line = list(color = "black", width = 5),
    name = "Decision boundary (p=0.5)"
  ) |>
  layout(
    scene = list(
      aspectmode = "manual",
      aspectratio = list(x = 1, y = 1, z = 1),
      xaxis = list(title = "Sepal.Width"),
      yaxis = list(title = "Petal.Length"),
      zaxis = list(title = "Y / Predicted p"),
      camera = list(eye = list(x = 1.4, y = 1.4, z = 0.8))
    ),
    legend = list(orientation = "h", x = 0.2, y = 1.05),
    showlegend = FALSE
  )

p

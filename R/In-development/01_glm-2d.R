############################################################
# 2D GLM decision boundary visualisations
# Data: iris (built-in), binary outcome: Species == "versicolor"
# Predictors: Sepal.Width (x1), Petal.Length (x2)
# Produces: figures and model summary used in
#           posts/counterfactual-explanations/index.qmd
############################################################


# --------------------------------------------------------------------------
# fig-plot-2d-Iris
# 3D plotly surface showing the logistic probability surface and
# decision boundary for a 2-predictor GLM in the original feature space
# --------------------------------------------------------------------------

## ---- fig-plot-2d-Iris ----

if (!requireNamespace("plotly", quietly = TRUE)) install.packages("plotly")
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


# --------------------------------------------------------------------------
# fig-plot-iris-db
# 2D plotly scatter showing the analytic decision boundary for the same
# 2-predictor GLM, viewed in the feature plane
# --------------------------------------------------------------------------

## ---- fig-plot-iris-db ----

if (!requireNamespace("plotly", quietly = TRUE)) install.packages("plotly")
library(plotly)

# --------------------------------------------------------------------------
# 1) Prepare data
# --------------------------------------------------------------------------

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Petal.Length", "Sepal.Width", "Y")]
names(dat) <- c("x1", "x2", "Y")

# --------------------------------------------------------------------------
# 2) Fit logistic regression
# --------------------------------------------------------------------------

fit <- glm(Y ~ x1 + x2, data = dat, family = binomial())
co  <- coef(fit)

# --------------------------------------------------------------------------
# 3) Prediction grid (used for potential contour background)
# --------------------------------------------------------------------------

xr <- range(dat$x1); yr <- range(dat$x2)
grid <- expand.grid(
  x1 = seq(xr[1], xr[2], length.out = 200),
  x2 = seq(yr[1], yr[2], length.out = 200)
)
grid$pred <- predict(fit, newdata = grid, type = "response")

# --------------------------------------------------------------------------
# 4) Analytic decision boundary: solve x2 = -(b0 + b1*x1) / b2 at p = 0.5
# --------------------------------------------------------------------------

x_line <- seq(xr[1], xr[2], length.out = 400)
y_line <- -(co["(Intercept)"] + co["x1"] * x_line) / co["x2"]
keep   <- y_line >= yr[1] & y_line <= yr[2]
x_line <- x_line[keep]; y_line <- y_line[keep]

# --------------------------------------------------------------------------
# 5) Point colours by predicted class
# --------------------------------------------------------------------------

dat$pred  <- predict(fit, type = "response")
dat$class <- ifelse(dat$pred >= 0.5, 1, 0)
cols <- ifelse(dat$class == 1, "red", "blue")

# --------------------------------------------------------------------------
# 6) Build 2D interactive plot
# --------------------------------------------------------------------------

p <- plot_ly() |>
  # Contour background (commented out — adds visual noise at this scale)
  # add_trace(
  #   data = grid,
  #   x = ~x1, y = ~x2, z = ~pred,
  #   type = "contour",
  #   colorscale = list(
  #     c(0, "rgba(0,0,255,0.3)"),
  #     c(1, "rgba(255,0,0,0.3)")
  #   ),
  #   contours = list(showlabels = FALSE),
  #   showscale = FALSE,
  #   hoverinfo = "none",
  #   name = "Predicted p"
  # ) |>
  add_trace(
    x = x_line, y = y_line,
    type = "scatter", mode = "lines",
    line = list(color = "black", width = 3),
    name = "Decision boundary (p = 0.5)"
  ) |>
  add_markers(
    data = dat,
    x = ~x1, y = ~x2,
    color = I(cols),
    marker = list(size = 6, line = list(width = 0.5, color = "black")),
    name = "Data points"
  ) |>
  layout(
    title = list(text = ""),
    xaxis = list(title = "Petal.Length"),
    yaxis = list(title = "Sepal.Width"),
    showlegend = FALSE
  )

p


# --------------------------------------------------------------------------
# glm-2d-summary
# Standardised 2-predictor GLM summary — coefficients indicate direction
# and relative magnitude of variable influence on the boundary
# --------------------------------------------------------------------------

## ---- glm-2d-summary ----

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Petal.Length", "Sepal.Width", "Y")]
dat[, c(1, 2)] <- scale(dat[, c(1, 2)], center = TRUE, scale = TRUE)

fit <- glm(Y ~ Petal.Length + Sepal.Width, data = dat, family = binomial())

summary(fit)


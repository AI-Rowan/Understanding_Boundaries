############################################################
# 3D GLM decision boundary visualisations
# Data: iris (built-in), binary outcome: Species == "versicolor"
# Predictors: Sepal.Length (x1), Sepal.Width (x2), Petal.Length (x3)
# Produces: figures and model summary used in
#           posts/counterfactual-explanations/index.qmd
############################################################


# --------------------------------------------------------------------------
# fig-plot-3d-Iris
# 3D plotly surface showing the decision plane for a 3-predictor GLM
# The surface is the set of input combinations where p = 0.5
# --------------------------------------------------------------------------

## ---- fig-plot-3d-Iris ----

if (!requireNamespace("plotly", quietly = TRUE)) install.packages("plotly")
library(plotly)

# --------------------------------------------------------------------------
# 1) Prepare data
# --------------------------------------------------------------------------

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Sepal.Length", "Sepal.Width", "Petal.Length", "Y")]
names(dat)[1:3] <- c("x1", "x2", "x3")
dat[, c(1, 2, 3)] <- scale(dat[, c(1, 2, 3)], center = TRUE, scale = TRUE)

# --------------------------------------------------------------------------
# 2) Fit logistic regression
# --------------------------------------------------------------------------

fit <- glm(Y ~ x1 + x2 + x3, data = dat, family = binomial())
co  <- coef(fit)

# --------------------------------------------------------------------------
# 3) Predicted probabilities and classes
# --------------------------------------------------------------------------

dat$phat  <- predict(fit, type = "response")
dat$class <- ifelse(dat$phat >= 0.5, 1, 0)

# --------------------------------------------------------------------------
# 4) Decision surface: solve x3 from b0 + b1*x1 + b2*x2 + b3*x3 = 0
# --------------------------------------------------------------------------

xr <- range(dat$x1); yr <- range(dat$x2); zr <- range(dat$x3)
xs <- seq(xr[1], xr[2], length.out = 120)
ys <- seq(yr[1], yr[2], length.out = 120)

if (abs(co["x3"]) < 1e-8) stop("x3 coefficient near zero; cannot form plane reliably")

Zmat <- outer(ys, xs, function(yv, xv) {
  -(co["(Intercept)"] + co["x1"] * xv + co["x2"] * yv) / co["x3"]
})
Zmat[Zmat < zr[1] | Zmat > zr[2]] <- NA  # clip to observed x3 range

# --------------------------------------------------------------------------
# 5) Point colours by predicted class
# --------------------------------------------------------------------------

cols <- ifelse(dat$class == 1, "red", "blue")

# --------------------------------------------------------------------------
# 6) Build interactive 3D plot
# --------------------------------------------------------------------------

p <- plot_ly() |>
  add_markers(
    data = dat,
    x = ~x1, y = ~x2, z = ~x3,
    color = I(cols),
    marker = list(size = 4, opacity = 0.85),
    name = ""
  ) |>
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
      aspectratio = list(x = 1, y = 1, z = 1),
      xaxis = list(title = "Sepal.Length"),
      yaxis = list(title = "Sepal.Width"),
      zaxis = list(title = "Petal.Length"),
      camera = list(eye = list(x = 1.4, y = 1.4, z = 0.9))
    ),
    legend = list(orientation = "h", x = 0.25, y = 1.05),
    showlegend = FALSE
  )

p


# --------------------------------------------------------------------------
# glm-3d-fit
# Standardised 3-predictor GLM summary — shown with echo: true in the
# article because the coefficients are discussed explicitly in the prose
# --------------------------------------------------------------------------

## ---- glm-3d-fit ----

dat <- iris
dat$Y <- as.integer(dat$Species == "versicolor")
dat <- dat[, c("Petal.Length", "Sepal.Width", "Sepal.Length", "Y")]
dat[, c(1, 2)] <- scale(dat[, c(1, 2)], center = TRUE, scale = TRUE)

fit <- glm(Y ~ Petal.Length + Sepal.Width + Sepal.Length, data = dat, family = binomial())

summary(fit)

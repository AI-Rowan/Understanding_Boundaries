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

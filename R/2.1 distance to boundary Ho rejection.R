############################################################
# Distance-based H0/H1 testing vs classical GLM coefficient tests
# Example: Iris data, binomial GLM (logistic regression)
#
# Idea:
# - Classical test: H0: beta_j = 0 vs H1: beta_j != 0 (Wald z-test)
# - Distance test: use signed distance to the decision boundary (logit=0)
#   and decompose each point's margin into axis-specific contributions.
#   Reject H0^(j) if points are (i) mostly correctly classified and
#   (ii) far from the boundary along axis j.
############################################################

set.seed(1)

#############################
# 1) Prepare binary Iris task
#############################
{
data(iris)

# Use 2-class subset (cleanly separable-ish): setosa vs versicolor
dat <- iris
#dat <- subset(iris, Species %in% c("setosa", "versicolor"))
dat$y <- ifelse(dat$Species == "versicolor", 1L, 0L)

# Features matrix
X <- as.matrix(dat[, c("Sepal.Length", "Sepal.Width", "Petal.Length" )]) #"Petal.Width"

# Standardise predictors (recommended so "distance along axis" is comparable)
X_sc <- scale(X)
colnames(X_sc) <- colnames(X)

df <- data.frame(y = dat$y, X_sc)
}
#########################################
# 2) Fit binomial GLM and classical tests
#########################################

{
fit <- glm(y ~ ., data = df, family = binomial())

# Classical coefficient tests (Wald z-tests)
smry <- summary(fit)
coef_tab <- smry$coefficients
# rows: (Intercept), Sepal.Length, Sepal.Width, Petal.Length, Petal.Width
pvals <- coef_tab[-1, "Pr(>|z|)"]  # exclude intercept
alpha <- 0.05

classic_decision <- ifelse(pvals < alpha, "Reject H0 (keep var)", "Fail to reject H0 (drop var)")

}
#############################################
# 3) Decision boundary distance + projection
#############################################
# For logistic regression: decision boundary for p=0.5 is:
#   eta(x) = beta0 + x^T beta = 0   (on logit scale)
# This is a hyperplane in feature space.
{
beta0 <- unname(coef(fit)[1])
beta  <- unname(coef(fit)[-1])                # length p
names(beta) <- names(coef(fit))[-1]

beta_norm <- sqrt(sum(beta^2))                # ||beta||
beta_norm2 <- sum(beta^2)                     # ||beta||^2

# Linear predictor (margin on logit scale)
eta <- as.vector(beta0 + X_sc %*% beta)

# Signed orthogonal distance to boundary (positive = predicted class 1 region)
# Distance is measured in the standardised feature space.
d_signed <- eta / beta_norm
d_abs    <- abs(d_signed)

# Closest-point projection of each x onto boundary hyperplane:
# x_proj = x - (eta / ||beta||^2) * beta
# (beta is the normal vector of the hyperplane)
X_proj <- X_sc - (eta / beta_norm2) %*% t(beta)  # n x p

X_proj[10,]
# sanity check: projected points should lie on boundary (eta ~ 0)
eta_proj <- as.vector(beta0 + X_proj %*% beta)
max_abs_eta_proj <- max(abs(eta_proj))  # should be close to 0 numerically

cat("Max |eta| after projection (should be near 0):", format(max_abs_eta_proj, digits = 6), "\n\n")
}
############################################################
# 4) Correct-side indicator (classification correctness)
############################################################
# Predicted class using boundary at eta=0 (equiv p=0.5)
y_hat <- ifelse(eta >= 0, 1L, 0L)
correct <- as.integer(y_hat == df$y)

# (Optional) Also require "on correct side" relative to true class sign:
# true_sign = +1 for y=1, -1 for y=0
true_sign <- ifelse(df$y == 1L, 1, -1)
on_correct_side <- as.integer(sign(eta) == true_sign)  # treat eta=0 as not correct-side
# note: if eta==0, sign(eta)=0, so on_correct_side=0; reasonable in this framing

############################################################
# 5) Axis-specific distance contributions
############################################################
# Decompose signed distance by variable axis:
# d_ij = (x_ij * beta_j) / ||beta||
# so that eta/||beta|| = (beta0/||beta||) + sum_j d_ij
D_axis <- sweep(X_sc, 2, beta, `*`) / beta_norm  # n x p matrix of d_ij

# Your proposed statistic (one simple implementation):
# T_j = mean( |d_ij| * I(correct side overall) )
# You can choose I(correct) or I(on_correct_side). We'll use "correct" for robustness.
T_obs <- colMeans(abs(D_axis) * correct)

############################################################
# 6) Calibrate a rejection threshold via permutation
############################################################
# Goal: build a "null" distribution where variable j has no association
# with the outcome, but other structure is kept.
# A clean way: permute x_j across observations (breaks its link to y
# while leaving marginal distribution intact).
#
# For each variable j:
# - Permute column j of X_sc
# - Recompute eta_perm and correctness under the same fitted beta
# - Recompute T_j under this null
#
# Then reject H0^(j) if T_obs[j] is larger than the (1-alpha) quantile.

B <- 999
p <- ncol(X_sc)
T_perm <- matrix(NA_real_, nrow = B, ncol = p,
                 dimnames = list(NULL, colnames(X_sc)))

for (b in 1:B) {
  Xp <- X_sc
  for (j in 1:p) {
    Xp[, j] <- sample(Xp[, j], replace = FALSE)
  }
  
  eta_p <- as.vector(beta0 + Xp %*% beta)
  yhat_p <- ifelse(eta_p >= 0, 1L, 0L)
  correct_p <- as.integer(yhat_p == df$y)
  
  Dp <- sweep(Xp, 2, beta, `*`) / beta_norm
  T_perm[b, ] <- colMeans(abs(Dp) * correct_p)
}

# Variable-specific critical values
crit <- apply(T_perm, 2, quantile, probs = 1 - alpha, na.rm = TRUE)

dist_decision <- ifelse(T_obs > crit, "Reject H0^(j) (important via distance)",
                        "Fail to reject H0^(j)")

############################################################
# 7) Compare classical vs distance-based decisions
############################################################
out <- data.frame(
  variable = names(pvals),
  glm_p_value = as.numeric(pvals),
  glm_decision = unname(classic_decision),
  T_distance = as.numeric(T_obs[names(pvals)]),
  T_crit_95 = as.numeric(crit[names(pvals)]),
  dist_decision = unname(dist_decision[names(pvals)]),
  row.names = NULL
)

# Print nicely
print(out, digits = 4)

############################################################
# 8) Optional: show a per-point "distance to boundary" summary
############################################################
cat("\nSummary of per-point orthogonal distance |d_i| to boundary:\n")
print(summary(d_abs))

cat("\nClassification accuracy (boundary at p=0.5):\n")
print(mean(correct))

############################################################
# Notes:
# - Classical GLM test is about "parameter differs from 0" given model assumptions.
# - Distance test here is about "geometric stability": points are correctly classified
#   and far from the boundary specifically due to axis j contributions.
# - You can tighten the link by recalibrating nulls in other ways (e.g., refitting the
#   model with beta_j constrained to 0), but the above keeps the geometry explicit.
############################################################


############################################################
# 9) Bar plot: side and distance to decision boundary
############################################################

# Order points by signed distance for readability
dist_plot <- d_signed
dist_plot <- D_axis[,3]
summary(fit)

ord <- order(dist_plot)

d_plot <- dist_plot #[ord]
y_plot <- df$y #[ord]

# Colours by true class
cols <- ifelse(y_plot == 1L, "red", "blue")

# Bar plot
op <- par(mar = c(5, 4, 4, 2) + 0.1)
barplot(
  height = d_plot,
  col = cols,
  border = NA,
  ylab = "Signed distance to decision boundary",
  xlab = "Ordered data points",
  main = "Signed distance to GLM decision boundary\n(red = class 1, blue = class 0)"
)

# Decision boundary reference line
abline(h = 0, lty = 2, lwd = 2)

# Legend
legend(
  "topright",
  legend = c("Class 1 (versicolor)", "Class 0 (setosa)", "Decision boundary"),
  fill = c("red", "blue", NA),
  border = c(NA, NA, NA),
  lty = c(NA, NA, 2),
  lwd = c(NA, NA, 2),
  bty = "n"
)

par(op)


eps <- 0.2 * sd(dist_plot)

abline(h = c(-eps, eps), lty = 3, col = "darkgrey")
text(
  x = 2,
  y = eps,
  labels = expression(paste("|d| < ", epsilon)),
  pos = 3,
  cex = 0.8,
  col = "darkgrey"
)


############################################################
# Classical H0 illustration for a GLM coefficient:
# Plot the sampling distribution of beta_j (approx t),
# centred at beta_hat with spread = SE(beta_hat),
# and show whether the (1-alpha) CI crosses 0.
#
# Uses Iris (setosa vs versicolor) with a binomial GLM.
############################################################


#-----------------------------------------------------------
# Function to plot "t-based" sampling distribution of beta_j
#-----------------------------------------------------------
plot_coef_t <- function(fit, var, alpha = 0.05, df_override = NULL) {
  
  sm <- summary(fit)
  ct <- sm$coefficients
  
  if (!var %in% rownames(ct)) {
    stop("var must be one of: ", paste(rownames(ct), collapse = ", "))
  }
  
  beta_hat <- unname(ct[var, "Estimate"])
  se_hat   <- unname(ct[var, "Std. Error"])
  
  # For GLM, summary uses asymptotic Normal (z). For illustration we use a t distribution
  # with residual df similar to linear models (n - p). You can override if preferred.
  n <- nobs(fit)
  p <- length(coef(fit))  # includes intercept
  df_t <- if (is.null(df_override)) max(n - p, 1) else df_override
  
  tcrit <- qt(1 - alpha/2, df = df_t)
  
  ci_lo <- beta_hat - tcrit * se_hat
  ci_hi <- beta_hat + tcrit * se_hat
  
  reject <- !(ci_lo <= 0 && 0 <= ci_hi)
  
  # Density of beta implied by t distribution:
  # beta = beta_hat + se_hat * T, where T ~ t_df
  # So f_beta(b) = dt((b - beta_hat)/se_hat, df) / se_hat
  xlim <- range(c(beta_hat - 5*se_hat, beta_hat + 5*se_hat, 0, ci_lo, ci_hi))
  x <- seq(xlim[1], xlim[2], length.out = 2000)
  y <- dt((x - beta_hat)/se_hat, df = df_t) / se_hat
  
  # Regions to shade:
  # - 95% CI region (central mass)
  x_ci <- x[x >= ci_lo & x <= ci_hi]
  y_ci <- y[x >= ci_lo & x <= ci_hi]
  
  # - Part of the CI that crosses zero (if any)
  crosses0 <- (ci_lo <= 0 && 0 <= ci_hi)
  if (crosses0) {
    x_cross <- x_ci[x_ci <= 0]
    y_cross <- y_ci[x_ci <= 0]
  } else {
    x_cross <- numeric(0)
    y_cross <- numeric(0)
  }
  
  # Plot
  plot(x, y, type = "l", lwd = 2,
       xlab = expression(beta[j]),
       ylab = "Density",
       main = paste0("Classical H0 illustration for ", var, "\n",
                     "Sampling distribution of ", expression(hat(beta)[j]), " (t-approx)"))
  
  # Shade the CI region (grey)
  if (length(x_ci) > 1) {
    polygon(c(ci_lo, x_ci, ci_hi), c(0, y_ci, 0),
            border = NA, col = "grey85")
    lines(x, y, lwd = 2)  # redraw line on top
  }
  
  # Shade the portion of CI on the <=0 side (pink-ish) to show “crossing zero”
  if (length(x_cross) > 1) {
    polygon(c(min(x_cross), x_cross, max(x_cross)), c(0, y_cross, 0),
            border = NA, col = "mistyrose")
    lines(x, y, lwd = 2)
  }
  
  # Reference lines
  abline(v = 0, lty = 2, lwd = 2)                  # H0 value
  abline(v = beta_hat, lty = 3, lwd = 2)           # estimate
  abline(v = c(ci_lo, ci_hi), lty = 3)             # CI endpoints
  
  # Labels
  legend("topright",
         legend = c("t-based density of beta", paste0(100*(1-alpha), "% CI"),
                    "CI portion <= 0 (if any)", "H0: beta = 0", "beta_hat"),
         lty = c(1, NA, NA, 2, 3),
         lwd = c(2, NA, NA, 2, 2),
         pch = c(NA, 15, 15, NA, NA),
         pt.cex = c(NA, 2, 2, NA, NA),
         col = c("black", "grey85", "mistyrose", "black", "black"),
         bty = "n")
  
  mtext(paste0(
    "beta_hat = ", format(beta_hat, digits = 4),
    ", SE = ", format(se_hat, digits = 4),
    ", df = ", df_t,
    "\nCI = [", format(ci_lo, digits = 4), ", ", format(ci_hi, digits = 4), "]",
    "\nDecision (CI rule): ", if (reject) "Reject H0 (0 not in CI)" else "Fail to reject H0 (0 in CI)"
  ), side = 3, line = -2.5, adj = 0, cex = 0.85)
  
  invisible(list(beta_hat = beta_hat, se = se_hat, df = df_t,
                 ci = c(ci_lo, ci_hi), reject = reject))
}

#-----------------------------------------------------------
# Example: choose a variable to illustrate
# (try: "Petal.Length" or "Sepal.Width", etc.)
#-----------------------------------------------------------
plot_coef_t(fit, var = "Sepal.Length", alpha = 0.05)
plot_coef_t(fit, var = "Sepal.Width", alpha = 0.05)
plot_coef_t(fit, var = "Petal.Length", alpha = 0.05)
plot_coef_t(fit, var = "Petal.Width", alpha = 0.05)


classic_decision
summary(fit)

############################################################
# H1 illustration: show the sampling distribution under an
# assumed alternative (beta_j = beta_alt != 0), and overlay:
# - acceptance region for H0 (central 1-alpha around 0)
# - rejection region (tails)
#
# This is the “power” picture: under H1, how much probability
# mass falls in the H0 rejection region?
############################################################

#-----------------------------------------------------------
# Plot H1 sampling distribution, with H0 rejection/acceptance
#-----------------------------------------------------------
plot_H1 <- function(fit, var, alpha = 0.05, beta_alt = NULL, df_override = NULL) {
  
  sm <- summary(fit)
  ct <- sm$coefficients
  
  if (!var %in% rownames(ct)) {
    stop("var must be one of: ", paste(rownames(ct), collapse = ", "))
  }
  
  beta_hat <- unname(ct[var, "Estimate"])
  se_hat   <- unname(ct[var, "Std. Error"])
  
  # Choose an alternative mean:
  # default: use fitted beta_hat as a concrete H1 effect size
  if (is.null(beta_alt)) beta_alt <- beta_hat
  
  # t reference df (illustrative for GLM)
  n <- nobs(fit)
  p <- length(coef(fit))
  df_t <- if (is.null(df_override)) max(n - p, 1) else df_override
  
  # H0 critical values on beta-scale:
  # reject H0 if |beta| > tcrit * SE, where H0 is centred at 0.
  tcrit <- qt(1 - alpha/2, df = df_t)
  beta_crit <- tcrit * se_hat
  lo_reject <- -beta_crit
  hi_reject <-  beta_crit
  
  # Under H1, we assume beta ~ beta_alt + SE * T, T ~ t_df
  # density on beta-scale:
  xlim <- range(c(beta_alt - 6*se_hat, beta_alt + 6*se_hat, lo_reject, hi_reject, 0))
  x <- seq(xlim[1], xlim[2], length.out = 3000)
  y <- dt((x - beta_alt)/se_hat, df = df_t) / se_hat
  
  # Shade H0 acceptance region (central) UNDER H1
  x_acc <- x[x >= lo_reject & x <= hi_reject]
  y_acc <- y[x >= lo_reject & x <= hi_reject]
  
  # Shade H0 rejection region (tails) UNDER H1
  x_left <- x[x < lo_reject]
  y_left <- y[x < lo_reject]
  x_right <- x[x > hi_reject]
  y_right <- y[x > hi_reject]
  
  # Approximate power under H1 = P(reject H0 | H1 true)
  # = P(beta < lo_reject) + P(beta > hi_reject)
  # using the assumed t shift model:
  # If beta = beta_alt + SE*T, then:
  # P(beta > hi) = P(T > (hi - beta_alt)/SE)
  # P(beta < lo) = P(T < (lo - beta_alt)/SE)
  z_hi <- (hi_reject - beta_alt) / se_hat
  z_lo <- (lo_reject - beta_alt) / se_hat
  power <- (1 - pt(z_hi, df = df_t)) + pt(z_lo, df = df_t)
  beta_type2 <- 1 - power
  
  # Plot
  plot(x, y, type = "l", lwd = 2,
       xlab = expression(beta[j]),
       ylab = "Density",
       main = paste0("H1 illustration for ", var, "\n",
                     "Sampling distribution under alternative ", expression(beta[j] == beta[alt])))
  
  # Shade acceptance region (H0 fail-to-reject region) under H1 (light grey)
  if (length(x_acc) > 1) {
    polygon(c(lo_reject, x_acc, hi_reject), c(0, y_acc, 0),
            border = NA, col = "grey88")
    lines(x, y, lwd = 2)
  }
  
  # Shade rejection tails under H1 (pink)
  if (length(x_left) > 1) {
    polygon(c(min(x_left), x_left, lo_reject), c(0, y_left, 0),
            border = NA, col = "mistyrose")
  }
  if (length(x_right) > 1) {
    polygon(c(hi_reject, x_right, max(x_right)), c(0, y_right, 0),
            border = NA, col = "mistyrose")
  }
  lines(x, y, lwd = 2)
  
  # Reference lines
  abline(v = 0, lty = 2, lwd = 2)                    # H0 centre
  abline(v = beta_alt, lty = 3, lwd = 2)             # H1 mean
  abline(v = c(lo_reject, hi_reject), lty = 3)       # H0 acceptance bounds
  
  # Legend
  legend("topright",
         legend = c("Density under H1",
                    paste0("Fail-to-reject region for H0 (|beta| ≤ ", format(beta_crit, digits = 3), ")"),
                    "Reject H0 region (tails)",
                    "H0: beta = 0",
                    "H1 mean (beta_alt)"),
         lty = c(1, NA, NA, 2, 3),
         lwd = c(2, NA, NA, 2, 2),
         pch = c(NA, 15, 15, NA, NA),
         pt.cex = c(NA, 2, 2, NA, NA),
         col = c("black", "grey88", "mistyrose", "black", "black"),
         bty = "n")
  
  mtext(paste0(
    "Assumed H1: beta_alt = ", format(beta_alt, digits = 4),
    ", SE = ", format(se_hat, digits = 4),
    ", df = ", df_t,
    "\nH0 acceptance bounds: [", format(lo_reject, digits = 4), ", ", format(hi_reject, digits = 4), "]",
    "\nPower = P(reject H0 | H1) = ", format(power, digits = 4),
    "   (Type II error = ", format(beta_type2, digits = 4), ")"
  ), side = 3, line = -2.5, adj = 0, cex = 0.85)
  
  invisible(list(beta_alt = beta_alt, se = se_hat, df = df_t,
                 accept_bounds = c(lo_reject, hi_reject),
                 power = power, type2 = beta_type2))
}

#-----------------------------------------------------------
# Example usage:
# - var: choose a coefficient name
# - beta_alt: choose an effect size under H1 (default = fitted beta_hat)
#-----------------------------------------------------------

plot_coef_t(fit, var = "Sepal.Length", alpha = 0.05)
plot_coef_t(fit, var = "Sepal.Width", alpha = 0.05)
plot_coef_t(fit, var = "Petal.Length", alpha = 0.05)
plot_coef_t(fit, var = "Petal.Width", alpha = 0.05)

plot_H1(fit, var = "Sepal.Length", alpha = 0.05)
plot_H1(fit, var = "Sepal.Width", alpha = 0.05)
plot_H1(fit, var = "Petal.Length", alpha = 0.05)
plot_H1(fit, var = "Petal.Width", alpha = 0.05)

summary(fit)

# If you want a *smaller* alternative than beta_hat, try e.g.:
# plot_H1(fit, var = "Petal.Length", alpha = 0.05, beta_alt = 0.5 * coef(fit)["Petal.Length"])



############################################################
# Distance-based distribution along a single variable axis
# Empirical density vs fitted t density + boundary violations
############################################################



#-----------------------------------------------------------
# 3) Axis-specific signed distance
# Choose variable to analyse
#-----------------------------------------------------------

summary(fit)
pred <- ifelse(predict(fit)>0,1,0)
cbind(df$y, pred)

var <- "Sepal.Length"
var <- "Sepal.Width"
var <- "Petal.Length"
#var <- "Petal.Width"
var
{
j <- which(colnames(X_sc) == var)

# d_ij = x_ij * beta_j / ||beta||
#d_axis <- X_sc[, j] * beta[j] / beta_norm

# the distance along a variable axis to the DB/CF-point
d_axis <- X_proj[, j] - X_sc[, j]

# Split by true class
d0 <- d_axis[df$y == 0L]   # class 0
d1 <- d_axis[df$y == 1L]   # class 1


#
A0 <- mean((pred == df$y)[df$y == 0L])
A1 <- mean((pred == df$y)[df$y == 1L])
A <- mean((pred == df$y))


cbind(d_axis, df$y, pred, df$y == pred )

}


#-----------------------------------------------------------
# 4) Fit t distributions using mean & variance
# (df chosen as n-1 for illustration; asymptotically normal)
#-----------------------------------------------------------
{
fit_t_params <- function(d) {
  n  <- length(d)
  mu <- mean(d)
  sd <- sd(d)
  df <- max(n - 1, 1)
  list(mu = mu, sd = sd, df = df)
}

p0 <- fit_t_params(d0)
p1 <- fit_t_params(d1)

#-----------------------------------------------------------
# 5) Boundary violation rates
#-----------------------------------------------------------
# For class 1: negative distance = wrong side
# For class 0: positive distance = wrong side
viol_1 <- mean(d1 < 0)
viol_0 <- mean(d0 > 0)

#-----------------------------------------------------------
# 6) Plot empirical vs fitted t density
#-----------------------------------------------------------
dens0 <- density(d0)
dens1 <- density(d1)

xlim <- range(c(dens0$x, dens1$x))
ylim <- range(c(dens0$y, dens1$y))

plot(dens1, col = "red", lwd = 2,
     xlim = xlim, ylim = ylim,
     main = paste("Distance distribution along", var),
     xlab = "Signed distance to decision boundary",
     ylab = "Density")

lines(dens0, col = "blue", lwd = 2)

# Fitted t densities
xgrid <- seq(xlim[1], xlim[2], length.out = 2000)

# dt for t-dist 
t1 <- dt((xgrid - p1$mu) / p1$sd, df = p1$df) / p1$sd
t0 <- dt((xgrid - p0$mu) / p0$sd, df = p0$df) / p0$sd

lines(xgrid, t1, col = "red", lwd = 2, lty = 2)
lines(xgrid, t0, col = "blue", lwd = 2, lty = 2)

abline(v = 0, lty = 2, lwd = 2)

legend("topright",
       legend = c("Empirical class 1", "Fitted t (class 1)",
                  "Empirical class 0", "Fitted t (class 0)",
                  "Decision boundary"),
       col = c("red", "red", "blue", "blue", "black"),
       lwd = c(2, 2, 2, 2, 2),
       lty = c(1, 2, 1, 2, 2),
       bty = "n")

#-----------------------------------------------------------
# 7) Annotate results
#-----------------------------------------------------------
mtext(paste0(
  "Class 1: mean = ", round(p1$mu, 3),
  ", sd = ", round(p1$sd, 3),
  ", % wrong side = ", round(100 * viol_1, 2), "%\n",
  "Class 0: mean = ", round(p0$mu, 3),
  ", sd = ", round(p0$sd, 3),
  ", % wrong side = ", round(100 * viol_0, 2), "%"
), side = 3, line = -2.5, adj = 0, cex = 0.85)

}




## if you move one STD along a variable, how many of the predictions would change
# or if you change all the variables to the projected value except target, how many of the predictions would change
# if the hyperplane were to move one standard dev along, how many of the predictions would change
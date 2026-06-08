############################################################
# SHAP on iris with XGBoost (binary: versicolor vs other)
# - Efficient and thesis-suitable, with clear documentation
############################################################

# --- 0) Packages
suppressPackageStartupMessages({
  library(xgboost)
  library(dplyr)
  library(tibble)
  library(ggplot2)
})

# --- 1) Data prep: one-vs-rest classification for clarity
set.seed(42)
iris_bin <- iris %>%
  mutate(y = as.integer(Species == "versicolor")) %>%
  select(-Species)

# Train / test split (stratified-ish by simple sample here)
idx <- sample(seq_len(nrow(iris_bin)), size = 0.7 * nrow(iris_bin))
train <- iris_bin[idx, ]
test  <- iris_bin[-idx, ]

# Features as a numeric design matrix (no intercept)
X_train <- model.matrix(y ~ . - 1, data = train)
X_test  <- model.matrix(y ~ . - 1, data = test)
y_train <- train$y
y_test  <- test$y

# --- 2) Train a small XGBoost classifier (logistic)
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
params <- list(
  objective = "binary:logistic",
  eval_metric = "logloss",
  max_depth = 3,
  eta = 0.1,
  subsample = 0.9,
  colsample_bytree = 0.9
)
xgb_mod <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 200,
  verbose = 0
)

# --- 3) Pick a single case to interpret
i <- 3  # choose any row in the test set
x_i <- X_test[i, , drop = FALSE]

# --- 4) Get prediction (probability) and SHAP values (contributions)
# prob_hat is P(y=1 | x), using logistic link
prob_hat <- predict(xgb_mod, newdata = x_i)

# SHAP values (predcontrib=TRUE) return one row: feature SHAP + BIAS term
# They sum to the model's raw score (log-odds margin).
shap_i <- predict(xgb_mod, newdata = x_i, predcontrib = TRUE)
shap_tbl <- as_tibble(shap_i) |>
  mutate(obs_row = i)

# --- 5) Sanity check: SHAP additivity to the margin
# Margin = logit(prob) = log(p / (1-p))
margin      <- predict(xgb_mod, newdata = x_i, outputmargin = TRUE)
sum_shap    <- sum(shap_i) # includes BIAS term
stopifnot(all.equal(as.numeric(margin), as.numeric(sum_shap), tolerance = 1e-6))

# --- 6) Tidy for display: separate features and the BIAS term
feature_names <- colnames(X_test)
long_i <- shap_tbl |>
  select(all_of(feature_names), BIAS, obs_row) |>
  tidyr::pivot_longer(cols = c(all_of(feature_names), BIAS),
                      names_to = "term", values_to = "shap_value") |>
  arrange(desc(abs(shap_value)))

# --- 7) Print a compact textual explanation
cat("\n=== Local explanation for test row", i, "===\n")
cat("Predicted probability (versicolor):", round(prob_hat, 4), "\n")
cat("Log-odds (margin):", round(margin, 4), "== sum(SHAP + BIAS)\n\n")
print(head(long_i, 6))

# --- 8) Visual: SHAP bar chart for this one prediction
# Positive bars push towards versicolor, negative push away.
ggplot(long_i %>% filter(term != "BIAS"),
       aes(x = reorder(term, shap_value), y = shap_value)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste0("Local SHAP contributions – test row ", i),
    x = "Feature",
    y = "Contribution to log-odds (margin)"
  ) +
  theme_minimal(base_size = 12)

library(vip)
vip(xgb_mod)

################################################################################################


############################################################
# Shapley with iml::Shapley using a GLM (binomial) on iris
# - Target = P(versicolor)
# - Clear additivity check: baseline + sum(phi) = prediction
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(iml)
})

set.seed(42)

# --- 1) Prepare binary task: versicolor vs other (0/1 coding)
iris_bin <- iris %>%
  mutate(y01 = as.integer(Species == "versicolor")) %>%
  select(-Species)

# Train/test split
idx   <- sample(seq_len(nrow(iris_bin)), size = 0.7 * nrow(iris_bin))
train <- iris_bin[idx, ]
test  <- iris_bin[-idx, ]

X_train <- train %>% select(-y01)
X_test  <- test  %>% select(-y01)
y_train <- train$y01

# --- 2) Fit GLM (logistic regression) – predicts P(y=1) = P(versicolor)
glm_fit <- glm(y01 ~ ., data = bind_cols(X_train, y01 = y_train),
               family = binomial(link = "logit"))

# --- 3) Wrap GLM for iml
# Ensure predict.function returns a numeric probability vector
pred_fun <- function(model, newdata) {
  stats::predict(model, newdata = newdata, type = "response")
}

# Use a compact background dataset for E[f(X)] (speed/variance trade-off)
bg_idx <- sample(seq_len(nrow(X_train)), min(100, nrow(X_train)))
predictor <- Predictor$new(
  model            = glm_fit,
  data             = X_train[bg_idx, , drop = FALSE],
  y                = y_train[bg_idx],
  predict.function = pred_fun
)

# --- 4) Choose one observation to explain
i  <- 3
x_i <- X_test[i, , drop = FALSE]

# --- 5) Compute Shapley values (Monte Carlo over permutations)
# Increase sample.size for higher accuracy (slower)
shap <- Shapley$new(predictor, x.interest = x_i, sample.size = 300)

# --- 6) Extract results and check additivity on probability scale
res <- shap$results %>%
  as_tibble() %>%
  select(feature, feature.value, phi)

pred_hat <- as.numeric(shap$y.hat)      # f(x_i) = predicted P(versicolor)
baseline <- as.numeric(shap$y.hat.mean) # E[f(X)] over background
sum_phi  <- sum(res$phi)

# Additivity: baseline + Σphi == prediction (up to small numeric error)
stopifnot(all.equal(baseline + sum_phi, pred_hat, tolerance = 1e-6))

cat("\n=== Local explanation for test row", i, "===\n")
cat("Predicted P(versicolor):", round(pred_hat, 4), "\n")
cat("Baseline E[f(X)]       :", round(baseline, 4), "\n")
cat("Sum of Shapley phi     :", round(sum_phi, 4), "  (baseline + sum_phi == pred)\n\n")

print(res %>% arrange(desc(abs(phi))))

# --- 7) Visual: local contribution bar chart (probability scale)
ggplot(res, aes(x = reorder(feature, phi), y = phi)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste0("iml::Shapley (GLM) – local contributions, test row ", i),
    x = "Feature",
    y = "Contribution to predicted probability"
  ) +
  theme_minimal(base_size = 12)

summary(glm_fit)



############################################################
# Add global SHAP summary (probability scale) for GLM + iml
# Uses SHAPforxgboost::shap.plot.summary for the overview
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(iml)
  library(SHAPforxgboost) # for shap.prep + shap.plot.summary
})

# -- assume we already have: glm_fit, X_train, X_test, y_train from earlier code
#    and the pred_fun / predictor definition (same as the previous message)

# Re-create the predictor (uses a compact background set for E[f(X)])
pred_fun <- function(model, newdata) {
  stats::predict(model, newdata = newdata, type = "response")
}

bg_idx <- sample(seq_len(nrow(X_train)), min(100, nrow(X_train)))
predictor <- Predictor$new(
  model            = xgb_mod, #glm_fit,
  data             = X_train[bg_idx, , drop = FALSE],
  y                = y_train[bg_idx],
  predict.function = pred_fun
)

# -------- Choose which dataset you want the global SHAPs for ----------
# Options: X_train, X_test, or rbind(X_train, X_test)
X_all <- rbind(X_train, X_test)   # "entire dataset" for this example

# -------- Helper to compute a SHAP matrix (n × p) with iml ------------
compute_shap_matrix <- function(predictor, X, sample.size = 300) {
  # Returns a numeric matrix with columns in the same order as X
  p <- ncol(X)
  n <- nrow(X)
  out <- matrix(NA_real_, nrow = n, ncol = p, dimnames = list(NULL, colnames(X)))
  
  # Use lapply to keep memory footprint small; parallelize if needed
  for (i in seq_len(n)) {
    s <- Shapley$new(predictor, x.interest = X[i, , drop = FALSE], sample.size = sample.size)
    # s$results has columns: feature, feature.value, phi
    phis <- s$results[, c("feature", "phi")]
    # Ensure correct column order
    out[i, phis$feature] <- phis$phi
  }
  out
}

# -------- Compute SHAP values for the whole set (probability scale) ---
# Increase sample.size (e.g., 1000–5000) for publication-quality stability
shap_mat <- compute_shap_matrix(predictor, X_all, sample.size = 300)
shap_mat <- as.data.frame(shap_mat)
# -------- Global summary plot using SHAPforxgboost ---------------------
# shap.prep converts SHAP matrix + feature data to the expected long format
shap_long <- shap.prep(shap_contrib = shap_mat, X_train = X_all)

# Classic beeswarm-style summary: mean |SHAP| ranking, colored by feature value
shap.plot.summary(shap_long, scientific = FALSE)

# -------- Optional: global importance table (mean |SHAP|) -------------
global_imp <- as_tibble(shap_mat) |>
  summarise(across(everything(), ~ mean(abs(.x), na.rm = TRUE))) |>
  tidyr::pivot_longer(everything(), names_to = "feature", values_to = "mean_abs_shap") |>
  arrange(desc(mean_abs_shap))

print(head(global_imp, 10))

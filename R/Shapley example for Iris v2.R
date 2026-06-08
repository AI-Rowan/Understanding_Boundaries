############################################################
# XGBoost on iris + both SHAP visuals:
#  - iml::Shapley (local, probability scale)
#  - SHAPforxgboost::shap.plot.summary (global, margin scale)
# Thesis-suitable: efficient, documented, reproducible
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(ggplot2)
  library(tidyr)
  library(xgboost)
  library(iml)
  library(SHAPforxgboost)  # shap.prep, shap.plot.summary
})

set.seed(42)

#-----------------------------------------------------------
# 1) Data: binary task "versicolor" (1) vs "other" (0)
#-----------------------------------------------------------
iris_bin <- iris %>%
  mutate(y = as.integer(Species == "versicolor")) %>% dplyr::select(-Species)

# Split
# idx   <- sample(seq_len(nrow(iris_bin)), size = 0.8 * nrow(iris_bin))
idx <-  train_idx

# train <- iris_bin[idx, ]
# test  <- iris_bin[-idx, ]
train <- train_data %>% select(-Original_class)
test  <- test_data %>% select(-Original_class)

# XGBoost uses a numeric matrix; keep column names stable
X_train <- model.matrix(class ~ . - 1, data = train)
X_test  <- model.matrix(class ~ . - 1, data = test)
y_train <- train$class
y_test  <- test$class

# For plotting with SHAPforxgboost, a data.frame view of the same columns:
X_all_df <- rbind(as.data.frame(X_train), as.data.frame(X_test))

#-----------------------------------------------------------
# 2) Fit compact XGBoost model (binary logistic)
#-----------------------------------------------------------
dtrain <- xgb.DMatrix(X_train, label = y_train)
# params <- list(
#   objective = "binary:logistic",
#   eval_metric = "logloss",
#   max_depth = 3,
#   eta = 0.1,
#   subsample = 0.9,
#   colsample_bytree = 0.9
# )
# xgb_mod <- xgb.train(params = params, data = dtrain, nrounds = 200, verbose = 0)

xgb_mod <- model_use$model

#-----------------------------------------------------------
# 3) Local SHAP with iml::Shapley (probability scale)
#    - We explain P(y=1 | x) directly via a custom predict.function
#-----------------------------------------------------------
pred_fun_prob <- function(model, newdata) {
  # iml passes a data.frame; convert to matrix matching training columns
  new_mat <- as.matrix(newdata[, colnames(X_train), drop = FALSE])
  predict(model, newdata = new_mat)  # probability (binary:logistic)
}

# Use a compact background for E[f(X)] (variance/speed trade-off)
bg_idx <- sample(seq_len(nrow(X_train)), min(100, nrow(X_train)))
predictor <- Predictor$new(
  model            = xgb_mod,
  data             = as.data.frame(X_train[bg_idx, , drop = FALSE]),
  y                = y_train[bg_idx],
  predict.function = pred_fun_prob
)

# Choose one test point to explain
i_local <- 3
x_i <- as.data.frame(X_test[i_local, , drop = FALSE])

# Compute Shapley (Monte Carlo permutations)
shap_iml <- Shapley$new(predictor, x.interest = x_i, sample.size = 500)

# Additivity on probability scale: baseline + sum(phi) == prediction
res_iml <- shap_iml$results %>% as_tibble() %>% dplyr::select(feature, feature.value, phi)
baseline_prob <- as.numeric(shap_iml$y.hat.mean)
pred_prob     <- as.numeric(shap_iml$y.hat)
stopifnot(all.equal(baseline_prob + sum(res_iml$phi), pred_prob, tolerance = 1e-6))

# Plot: iml built-in (local contributions on probability scale)
plot(shap_iml)
cat(sprintf("\n[iml] Row %d: P(versicolor)=%.4f; baseline=%.4f; sum(phi)=%.4f\n",
            i_local, pred_prob, baseline_prob, sum(res_iml$phi)))

#-----------------------------------------------------------
# 4) Global SHAP with SHAPforxgboost (margin/log-odds scale)
#    - Exact TreeSHAP via predcontrib=TRUE (fast, vectorised)
#-----------------------------------------------------------
X_all <- rbind(X_train, X_test)
shap_all <- predict(xgb_mod, newdata = X_all, predcontrib = TRUE)
# Sanity: additivity on margin scale
margin_all <- predict(xgb_mod, newdata = X_all, outputmargin = TRUE)
stopifnot(all.equal(rowSums(shap_all), as.numeric(margin_all), tolerance = 1e-6))

# Drop BIAS for global summary plot
shap_mat <- shap_all[, setdiff(colnames(shap_all), "BIAS"), drop = FALSE]
shap_mat <- as.data.frame(shap_mat)
# Prepare long format and plot global beeswarm
shap_long <- shap.prep(shap_contrib = shap_mat, X_train = X_all_df)
shap.plot.summary(shap_long, scientific = FALSE)

# Optional: global importance table (mean |SHAP| on margin scale)
global_imp <- as_tibble(shap_mat) |>
  summarise(across(everything(), ~ mean(abs(.x), na.rm = TRUE))) |>
  pivot_longer(everything(), names_to = "feature", values_to = "mean_abs_shap") |>
  arrange(desc(mean_abs_shap))
print(global_imp)


# VIP comparison
library(vip)
vip(xgb_mod)

############################################################################


############################################################
# GLM on iris + both SHAP visuals:
#  - iml::Shapley (local, probability scale)
#  - SHAPforxgboost::shap.plot.summary (global, using iml SHAP)
# Efficient, thesis-suitable, reproducible
############################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(tidyr)
  library(ggplot2)
  library(iml)
  library(SHAPforxgboost)   # for shap.prep + shap.plot.summary (model-agnostic if you pass a SHAP matrix)
})

set.seed(42)

#-----------------------------------------------------------
# 1) Data: binary task "versicolor" (1) vs "other" (0)
#-----------------------------------------------------------
iris_bin <- iris %>%
  mutate(y = as.integer(Species == "versicolor")) %>%
  select(-Species)

# Split
idx   <- sample(seq_len(nrow(iris_bin)), size = 0.8 * nrow(iris_bin))
train <- iris_bin[idx, ]
test  <- iris_bin[-idx, ]

X_train <- train %>% select(-y)
X_test  <- test  %>% select(-y)
y_train <- train$y
y_test  <- test$y

# We'll plot a global summary on the entire feature set (train+test)
X_all <- bind_rows(X_train, X_test)

#-----------------------------------------------------------
# 2) Fit GLM (logistic). Explain P(y=1 | x) directly.
#-----------------------------------------------------------
glm_fit <- glm(y ~ ., data = bind_cols(X_train, y = y_train),
               family = binomial(link = "logit"))

#-----------------------------------------------------------
# 3) iml Predictor wrapper (probability scale)
#-----------------------------------------------------------
pred_fun_prob <- function(model, newdata) {
  stats::predict(model, newdata = newdata, type = "response")
}

# Use a compact background for E[f(X)] (variance/speed trade-off)
bg_idx <- sample(seq_len(nrow(X_train)), min(100, nrow(X_train)))
predictor <- Predictor$new(
  model            = glm_fit, ## select model
  data             = X_train[bg_idx, , drop = FALSE],
  y                = y_train[bg_idx],
  predict.function = pred_fun_prob
)

#-----------------------------------------------------------
# 4) Local Shapley for one row + plot (probability scale)
#-----------------------------------------------------------
i_local <- 3
x_i <- X_test[i_local, , drop = FALSE]

shap_iml <- Shapley$new(predictor, x.interest = x_i, sample.size = 500)

# Additivity on probability scale: baseline + sum(phi) == prediction
res_iml <- shap_iml$results %>% as_tibble() %>% select(feature, feature.value, phi)
baseline_prob <- as.numeric(shap_iml$y.hat.mean)
pred_prob     <- as.numeric(shap_iml$y.hat)
stopifnot(all.equal(baseline_prob + sum(res_iml$phi), pred_prob, tolerance = 1e-6))

# Built-in iml plot (local bar chart on probability scale)
plot(shap_iml)
cat(sprintf("\n[iml] Row %d: P(versicolor)=%.4f; baseline=%.4f; sum(phi)=%.4f\n",
            i_local, pred_prob, baseline_prob, sum(res_iml$phi)))

#-----------------------------------------------------------
# 5) Global SHAP with SHAPforxgboost using iml SHAP matrix
#    - We compute an n×p phi-matrix via iml (probability scale)
#    - Then feed it to shap.prep + shap.plot.summary
#-----------------------------------------------------------
compute_shap_matrix <- function(predictor, X, sample.size = 300) {
  # Returns numeric matrix (n × p) of Shapley phi values with colnames(X)
  p <- ncol(X); n <- nrow(X)
  out <- matrix(NA_real_, nrow = n, ncol = p,
                dimnames = list(NULL, colnames(X)))
  for (i in seq_len(n)) {
    s <- Shapley$new(predictor, x.interest = X[i, , drop = FALSE], sample.size = sample.size)
    phis <- s$results[, c("feature", "phi")]
    out[i, phis$feature] <- phis$phi
  }
  out
}

# Compute global SHAP matrix (probability scale)
# For larger n, consider subsampling rows or increasing sample.size for stability
shap_mat_prob <- compute_shap_matrix(predictor, X_all, sample.size = 300)
shap_mat_prob <- as.data.frame(shap_mat_prob)

# Prepare long format and plot global beeswarm
# NOTE: Even though the function name is "SHAPforxgboost", it only needs
#       (i) a SHAP matrix and (ii) the aligned feature data.
shap_long <- shap.prep(shap_contrib = shap_mat_prob, X_train = X_all)


shap.plot.summary(shap_long, scientific = FALSE)

# Optional: global importance table (mean |SHAP| on probability scale)
global_imp <- as_tibble(shap_mat_prob) |>
  summarise(across(everything(), ~ mean(abs(.x), na.rm = TRUE))) |>
  pivot_longer(everything(), names_to = "feature", values_to = "mean_abs_shap") |>
  arrange(desc(mean_abs_shap))
print(global_imp)

############################################################
# Notes
# - Scales: Local and global SHAP here are on the PROBABILITY scale
#   (because predict.function uses type="response"). If you prefer
#   log-odds, set type="link" in pred_fun_prob and recompute.
# - Performance: iml::Shapley uses Monte-Carlo permutations per row.
#   For big n, either:
#     * subsample rows for the global plot,
#     * raise sample.size (e.g., 1000–5000) for stability, and/or
#     * consider fastshap for vectorized Monte-Carlo with parallelism.
############################################################

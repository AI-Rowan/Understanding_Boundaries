


install.packages("shapr")
library(shapr)

# data(Pima.tr)
# data(Pima.te)

# Convert the outcome to binary (0/1)

model_gam


# Convert training and test data to data.table
X_train <- train_data[,1:num_vars]
X_test <- test_data[,1:num_vars]


# Custom prediction wrapper
predict_gam <- function(model, newdata) {
  predict(model, newdata = newdata, type = "response")
}


# Create explainer object
explainer <- shapr(X_train, model_gam, predict_function = predict_gam)

# Compute Shapley values using empirical approach
explanation <- explain(X_test,
                       explainer,
                       approach = "empirical",
                       prediction_zero = 0.5)


print(explanation$dt)
plot(explanation)


p <- mean(y_test)

explanation <- explain(
  x = x_train,
  #pred_class,
  approach = "copula",
  explainer = explainer,
  prediction_zero = cut_off #p
)
# 
plot(explanation, plot_phi0 = FALSE, index_x_test = c(tdp), top_k_features = 3)
plot(explanation, plot_type = "waterfall",index_x_test = c(tdp))





# ! Distance default is Gower!
# vra vir lime users hoe sal hulle die uitkoms interpreteer. Hoe vergelyk dit met my model
## >>>> Look at work by OM guy: https://scholar.google.com/citations?user=eterrTMAAAAJ&hl=en



######################

# https://uc-r.github.io/lime
# https://cran.r-project.org/web/packages/lime/vignettes/Understanding_lime.html

library(lime)
#citation(package = "lime")

{
lime_data <- train_data[,1:(num_vars+1)]
lime_data[,num_vars+1] <- as.factor(lime_data[,num_vars+1])
#lime_data[,num_vars+1] <- train_data[,(num_vars+1)]

library(caret) # Train the GLM model with binomial family
train_control <- trainControl(method = "none")
}

#?model_type
###############

### GLM

model_lime <- train(formula_data ,
                    data = lime_data, 
                    trControl = train_control,
                    method = "glm", 
                    family = binomial
                    )

## rpart
model_lime <- train(x = lime_data[,1:num_vars], 
                    y = lime_data[,num_vars+1],
                    trControl = train_control,
                    method = "rpart"
                    )

## xgboost
xgb_grid <- expand.grid(
  nrounds = 100,
  max_depth = 6,
  eta = 0.3,
  gamma = 0,
  colsample_bytree = 1,
  min_child_weight = 1,
  subsample = 1
)

model_lime <- train(formula_data, data = lime_data, 
                    trControl = train_control,
                    method = "xgbTree",
                    tuneGrid = xgb_grid
                    )



##############################
# GAM

model_lime <- train(formula_data, data = lime_data, 
                    trControl = train_control,
                    method = "gam", 
                    family = "binomial",
                    tuneGrid = data.frame(method = "GCV.Cp", select = FALSE)
                    )

###### compare the model calibration

summary(model_lime)
summary(model_use)

### VIP
library(vip)
#citation("vip")
vip(model_lime) + ggtitle("Variable Importance Plot")
#s <- vip(model_lime)
########

# Display the plot

# ### APPLY
tdp <- 115
lime_x_test <- test_data[tdp,1:num_vars]
lime_y_test <- test_data[tdp,num_vars+1]

predict(model_lime, newdata = lime_x_test, type = "prob")
#predict(model_lime, newdata = lime_x_test, type = "response")

        
explanation <- lime(lime_data, model_lime) #

explanationsl <- lime::explain(lime_x_test, explanation, 
                               n_labels = 2, # can be lables
                               n_features = num_vars,
                               n_permutations = 5000,
                               
                               # dist_fun = "gower",
                               # kernel_width = .75,
                               # feature_select = "highest_weights"
                               dist_fun = "manhattan",
                               kernel_width = 3,
                               feature_select = "lasso_path"
                               )

plot_features(explanationsl) 
# the data is class label 0. The prediction for class 0 is 0.998~1. 
plot_features(explanationsl[explanationsl$label == lime_y_test,])


plot_explanations(explanationsl)

#############################################################################



#The model whose predictions we want to explain. Run 
#x<-shapr:::get_supported_models()
#x$model_class


#vignette("understanding_shapr",package = "shapr")
# https://cran.r-project.org/web/packages/shapr/vignettes/understanding_shapr.html
# https://norskregnesentral.github.io/shapr/articles/understanding_shapr.html

#GLM and GAM
# Prepare the data for explanation

library(shapr)
#citation(package = "shapr")

############
shap_data <- train_data[,1:(num_vars)]
pred_class <- test_data[,1:(num_vars)]

{
  x_train <- as.matrix(train_data[,1:num_vars])
  x_test  <- as.matrix(test_data[,1:num_vars])
  y_train <- as.numeric(train_data[,num_vars+1])
  y_test <- as.numeric(test_data[,num_vars+1])
}

# GLM
explainer <- shapr(x_train, model_glm, n_combinations = NULL)
# GAM
explainer <- shapr(x_train, model_gam, n_combinations = NULL)


p <- mean(y_test)

explanation <- explain(
  x = x_train,
  #pred_class,
  approach = "copula",
  explainer = explainer,
  prediction_zero = cut_off #p
)
# 
plot(explanation, plot_phi0 = FALSE, index_x_test = c(tdp), top_k_features = 3)
plot(explanation, plot_type = "waterfall",index_x_test = c(tdp))


#####################
## XGBoost


#dtrain <- xgb.DMatrix(data = x_train , label = y_train)
#dtest <- xgb.DMatrix(data = x_test, label = y_test)

# Define parameters for XGBoost
param <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  eta = 0.3,
  max_depth = 6,
  gamma = 0,
  colsample_bytree = 1,
  min_child_weight = 1,
  subsample = 1
)

library(xgboost)
# Train the XGBoost model
#model_xgboost <- xgboost(params = param, data = dtrain, nrounds = 100)
model_xgboost <- xgboost(params = param,   
                         data = x_train,
                         label = y_train,
                         nrounds = 100)
xg_pred <- ifelse(predict(model_xgboost, x_test) < cut_off, 0, 1)
ConfusionMatrix(xg_pred, y_test)

summary(model_xgboost)

library(vip)
vip(model_xgboost)

#
explainer <- shapr(x_train, model_xgboost, n_combinations = NULL)

#####################


# not support rpart
#explainer <- shapr(x_test, model_rpart , n_combinations = NULL)

#> The specified model provides feature classes that are NA. The classes of data are taken as the truth.

# Specifying the phi_0, i.e. the expected prediction without any features
# not use this: rather use cut_off
p <- mean(y_test)

explanation <- explain(
  x = x_train,
  #pred_class,
  approach = "copula",
  explainer = explainer,
  prediction_zero = cut_off #p
)
# 
# explanation <- explain(
#   x_train,
#   approach = "gaussian",
#   explainer = explainer,
#   prediction_zero = cut_off
# )

# library(party)
# explanation <- explain(
#   x_train,
#   approach = "ctree",
#   explainer = explainer,
#   prediction_zero = cut_off
# )
# 
plot(explanation, plot_phi0 = FALSE, index_x_test = c(tdp), top_k_features = 3)
plot(explanation, plot_type = "waterfall",index_x_test = c(tdp))




#####################
# 
# library(iml)
# 
# explainer <- Predictor$new(model_rpart, data = train_data[,1:(num_vars)], y = train_data[,(num_vars+1)], predict.function = predict)
# shap_values <- Shapley$new(explainer, x.interest = X[tdp, ])
# print(shap_values)
# plot(shap_values)

#####################


library(rpart)
library(rpart.plot)

# model_dt <- rpart(class ~. , data = train_data[,1:(num_vars+1)], method = "class", model = T, minsplit = 5)
# rpart.plot(model_dt, extra = 106)
# rpart.rules(model_dt, cover = T)  #, varorder = "Petal.Width" )
# 

model_rpart
rpart.plot(model_rpart, extra = 106)
rpart.rules(model_rpart, cover = T)  #, varorder = "Petal.Width" )
# By default, the variables in the rules are ordered left to right on importance, 
# where the “importance” of a variable here is the number of rules it appears in

pred_df <- round(predict(model_dt,newdata = class_data[,1:(num_vars)] )[,2],0)


predict(model_dt,newdata = pred_class[tdp,] )

library(MLmetrics)
ConfusionMatrix(pred_df, class_data[,(num_vars+1)])


######################
# The Shapley value returns a simple value per feature, but no prediction model like LIME. 
# This means it cannot be used to make statements about changes in prediction for changes in the input, such as:
# "If I were to earn €300 more a year, my credit score would increase by 5 points."



# Another disadvantage is that you need access to the data if you want to calculate the Shapley value for a new data instance.
# It is not sufficient to access the prediction function because you need the data to replace parts of the instance of interest 
# with values from randomly drawn instances of the data. This can only be avoided if you can create data instances that look like 
# real data instances but are not actual instances from the training data.

# Like many other permutation-based interpretation methods, the Shapley value method suffers from inclusion of unrealistic data
# instances when features are correlated

# KYH model: How to allocate the contribution from each variable to the total LE
# the order in which the variables are listed influences their contribution
# similar problem in AOS for valuation. Order determines their effect
# x0 y0 z0
# x1 y0 z0: impact of x
# x1 y1 z0: impact of y
# x1 y1 z1: impact of z
# But change order and impact changes
# shapley tries to get the mean impact
# does not matter if each vaiable is independent, but they are not: interest rate change different before and after NB is added

# Map 1's to the corresponding value from the instance x that we want to explain. 
# For tabular data, map 0's to the values of another instance that we sample from the data. 
# This means that we equate "feature value is absent" with "feature value is replaced by random feature value from data"



#" Each variable had its contribution to the final score. Maybe a slight change in the number of purchases changes the score a lot,
# while changing the zip code only contributes a tiny amount on that specific customer."

#Shapley values calculate the importance of a feature by comparing what a model predicts with and without the feature. 
# However, since the order in which a model sees features can affect its predictions, this is done in every possible order,
# so that the features are fairly compared.



# Previously known methods for estimating the Shapley
# values do, however, assume feature independence. This package implements the method
# described in 
#>> Aas, Jullum and Løland (2019) <arXiv:1903.10464>, 
# which accounts for any feature dependence, and thereby produces more accurate estimates of the true Shapley values.

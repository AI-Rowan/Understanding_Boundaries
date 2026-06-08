# what is interpretation of non-linear data: 
# try to model with GLM the middle or side groups separately:
# how good is the GLM prediction or interpretation
# how does lime compare for 2 vs 3 groups; GLM vs non-linear ML model
# how to use in variable selection


# ! Distance default is Gower!

############

summary(model_gam)
plot(model_gam)
vis.gam(model_gam, view=var_names[c(3,4)],theta=230,phi=30 )#, se = 2)


### 


#### glmnet
library(glmnet)
x<-as.matrix(train_data[,1:num_vars])
y<-as.factor(train_data[,num_vars+1])
model_glmnet <- glmnet(x=x,y=y, family = binomial, standardize=T) # Standarisation has an impact on the interpretation
pred_glmnet <- predict(model_glmnet, newx = as.matrix(pred_class))

coef.glmnet(model_glmnet)

library(plotmo) # for plot_glmnet
plot_glmnet(model_glmnet)

summary(model_glm)

pred_glmnet <- round(predict(model_glmnet, newx = as.matrix(pred_class),s = 0.0500,type=c("response")),0)
ConfusionMatrix(pred_glmnet, class_data[,num_vars+1])

#VIP
library(vip)
vip(model_glm)

## PDP
library(pdp)
#select which variable to plot
par.var <- partial(model_use, pred.var = var_names[3], chull = TRUE)
plot.var <- autoplot(par.var, contour = TRUE) 
plot.var
#geom_vline(xintercept=pred_data[4])
#geom_abline(intercept = 


###
library(naivebayes)
train_data_f <- as.data.frame(train_data[,c(1:num_vars,num_vars+1)])
train_data_f[,num_vars+1] <- as.factor(train_data_f[,num_vars+1])


model_nb <- naive_bayes(class ~ ., data = train_data_f , usekernel = T) 
#model_nb <- naive_bayes(Original_class ~ ., data = train_data_f , usekernel = T) 

model_nb$tables
get_cond_dist(model_nb)

# Posterior probabilities
predict(model_nb, pred_class, type = "prob")
# Classification
pred_nb <- predict(model_nb, pred_class, type = "class")
ConfusionMatrix(pred_nb,class_data[,num_vars+1])
#model_nb %class% pred_class


par(mfrow=c(4,2)) 
# Class conditional distributions
plot(model_nb, prob = "conditional", which = 1)
plot(model_nb, prob = "marginal", which = 1)

plot(model_nb, prob = "conditional", which = 2)
plot(model_nb, prob = "marginal", which = 2)

plot(model_nb, prob = "conditional", which = 3)
plot(model_nb, prob = "marginal", which = 3)

plot(model_nb, prob = "conditional", which = 4)
plot(model_nb, prob = "marginal", which = 4)

par(mfrow=c(1,1)) 
#library(vip)
#vip(model_nb)

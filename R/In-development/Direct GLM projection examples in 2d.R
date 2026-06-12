
####################################
############ Example ############
####################################

library(dplyr)

# function to calc results of glm model
set_glm_data <- function(model_use, data_use, cutoff = 0.5, target_class = 2) 
{
  ## get predictions for the 3 classes supported (GBM/GLA/GAM use the same prediction format)
  data_use$pred_value <- predict(model_use, newdata = data_use, type = "response")
  
  # prediction rounded
  data_use <-  data_use %>% mutate(pred_value = round(pred_value,6))
  
  # Predicted class based on cut-off value
  data_use$pred_use <- as.numeric(ifelse(data_use$pred_value < cutoff, 0, 1))
  # correct and incorrect prediction
  data_use <-  data_use %>% mutate(pred_correct = if_else(pred_use==class,1,0))
  # store original order
  data_use <-  data_use %>% mutate(Original_order = row_number())
  
  # before arrange data by prediction value 0 to 1
  # >> can order the data to better split and data and analyse results
  # but better to not, to retain order irrespective the model used
  #data_use <- data_use %>% arrange(pred_value) %>% mutate(Ordering = row_number())
  
  # colour allocate data points: for plotting the test-class data
  data_use <- data_use %>% mutate(pred_confusion = case_when(data_use[,"class"]==data_use[,"pred_use"] & data_use[,"class"]==1 ~ 1,#"TP"
                                                             data_use[,"class"]==data_use[,"pred_use"] & data_use[,"class"]==0 ~ 2, #"TN"
                                                             data_use[,"class"]!=data_use[,"pred_use"] & data_use[,"class"]==0 ~ 3, #"FP"
                                                             TRUE ~ 4)) #"FN"
  
  data_use <- data_use %>% mutate(pred_col = case_when(data_use[,"class"]==data_use[,"pred_use"] & data_use[,"class"]==1 ~ "red",#"TP"
                                                       data_use[,"class"]==data_use[,"pred_use"] & data_use[,"class"]==0 ~ "blue", #"TN"
                                                       data_use[,"class"]!=data_use[,"pred_use"] & data_use[,"class"]==0 ~ "purple", #"FP" Should be a blue, but incorrect classify as red / class 1
                                                       TRUE~"orange")) #"FN" Should be a red, but incorrect classify as blue / class 0
  
  # ensure different classes have different symbols. Class 1 = triangle
  data_use <- data_use %>% mutate(pch_x = if_else(data_use$class == 0, 16,17 )) 
  
  return(list(data_use = data_use))
  
}


# 1.1
# need to center the data for the projection to work. Not needed at the start of the PCA glm model, but needed when projecting the data 
{
  
  ####################
  ## create dataset ##
  ####################
  
  ## select data
  data <- iris[,c(1,3,5)] #2 variable version, so p = 2
  
  ##
  num_vars <- 2
  tdp_class <- 2
  #
  data[,num_vars+1] <- as.numeric(data[,num_vars+1])
  data[,num_vars+1] <- ifelse(data[,num_vars+1]==tdp_class,1,0)
  #
  var_names <- colnames(data)[1:num_vars]
  #
  ####set variable names
  colnames(data) <- c(var_names, "class")
  
  formula_data <- paste("class ~ ",colnames(data)[1])
  for (i in 2:num_vars)
    formula_data <- paste(formula_data," + ", colnames(data)[i])
  #
  formula_data <- as.formula(formula_data)
  #
  ###2 variable glm model
  #
  #
  
  # need centered data  
  #data2 <- as.data.frame(scale(data[,1:2], center = T, scale = F))
  X_center <- attr(scale(data[,1:2], center = T, scale = F),"scaled:center")
  data2 <- data
  data2[,1] <- data2[,1] - X_center[1]
  data2[,2] <- data2[,2] - X_center[2]
  
  str(data2)
  model_glm <- glm(formula_data, data = data2, family = binomial(link = "logit"))
  #model_glm <- glm(class ~ Sepal.Length + Petal.Length, data = data2, family = binomial(link = "logit"))
  model_use <- model_glm
  summary(model_use)
  
  # calc data
  data2 <- (set_glm_data(model_use, data2, cutoff = 0.5 ,target_class = tdp_class))$data_use[,c(1,2,3,5,9)]
  ##### compare
  #data2 <- train_data_all[,c(1,2,3)]
  
  ##### direct
  #data2 <- class_data[,c(1:3,9)]
  #####
  
  ################################################################
  
  
  
  #### if needed to create and predict
  
  
}

#1.2 projection to hyperplane
{
  # data point to project >> i
  i<-1
  # number of variables
  p<-2 # b1x1, b2x2
  
  
  B <- matrix((coef(model_use)), ncol = 1)
  # c = log(p/(1-p)): c = 0 for cut-off = 0.5: 
  c <- 0
  # boundary : c = b0 + b1x1 + ... + bp.xp
  # hyperplan: c - b0 = b1x1 + ... + bp.xp 
  #Normal_vector to hyperplane: b1...bp >> coeff excluding the intercept b0
  norm_vec <- B[-1] 
  # constant value: c - b0 >> 0 - b0
  const_val <- 0 - B[1]
  # get a point on the plane: Easy solution is set all = 0, then solve xp
  # shift basis to ensure intercept runs through 0
}

#plots
par(mfrow = c(1, 2))
# direct view:
{
  # no adjustment to origin  
  xp <- 0 
  # select data point i as "a"
  a <- t(as.matrix(data2[i,1:p])) 
  # adjust for xp: 0 in this version
  a[p] <- a[p] - xp 
  
  #plot
  plot(x=data2[,1],y=data2[,2]-xp, # variable 1 and 2; adjust for xp
       #xlim = c(-4,4), ylim = c(-4,4), 
       col = data2$pred_col, pch = 16, xlab = "Sepal Length", ylab = "Petal Length", main = "A) GLM Decision boundary",
       asp = T, cex = 0.75,
       ylim = c(-4,3)
       ) 
  points(x=a[1,1], y = a[2,1], col = "green", pch = 16, cex = 1.25) # vector
  points(x=0, y = 0, col = "black", pch = 10, cex = 1.25) #origin
  
  # create sequence of values along the x axis, Can then calculate the model y axis values, transform into a line
  X_all <-  seq(-4,4,0.005) #seq(-3,3,0.005) #
  # c - b0 - x1b1 = x2b2
  # assume values for x1, have c, b0; calculate x2 as the difference
  Y_all <- (0 - B[1+0] - X_all*B[1+1])/B[1+2]
  boun_vals <- cbind(X_all, Y_all-xp)
  lines(boun_vals, col = "black")
  
  #v = c(-B[2],B[3])*B[1] # normal vector #!! This is along the decision boundary, since GLM hyperplane is perpendicular to this line
  # adjust for the intercept
  # can change sign of any one of the 2 betas
  #points(x=v[1], y=v[2], col = "black", cex = 1, pch = 1) #plot the normal vector
  #text(x=v[1]/2, y=v[2]/3, "v", cex = 1.5, col = "green")
  
  
  #points(boun_vals, col = "black", pch = 16)
}

####
# Adjust to ensure it is relative to a decision boundary that is hyperplane through the origin
####

# 2.1 adjust target a and data points
{  
  #const_val <- 0 - B[1]
  #xp <- const_val/B[1+p]
  #OR
  xp <- -B[1]/B[1+p]
  a <- t(as.matrix(data2[i,1:p]))
  #a[p] <- a[p] - xp # adjust for xp
  #OR 
  a[p] <- a[p] + B[1]/B[1+p]
  
  plot(x=data2[,1],y=data2[,2]-xp, # variable 1 and 2; adjust for xp
       #col = data2$pred_col, pch = 16, #xlim = c(-4,4), ylim = c(-4,4), 
       col = if_else(data2$pred_use == 1,"red","blue"),  pch = 16,
       #col = if_else(data2$class == 1,"red","blue"),  pch = 16,
       
       #xlab = "Sepal Length", ylab = "", main = "B) Adjusted boundary",
       xlab = "Sepal Length", ylab = "Petal Length", main = "GLM Decision boundary",
       
       asp = T, cex = 0.75,
       ylim = c(-4,3)
       )
  points(x=a[1,1], y = a[2,1], col = "green", pch = 16, cex = 1.25)
  points(x=0, y = 0, col = "black", pch = 10, cex = 1.25)
}

# 2.2 decision boundary
{
  # create sequence of values along the x axis, Can then calculate the model y axis values, transform into a line
  # remove intercept: so only have x2(Y) and x1(X)
  
  X_all <-  seq(-4,4,0.0001) #seq(1,6,0.00005) #
  # c - b0 - x1b1 = x2b2
  # assume values for x1, have c, b0; calculate x2 as the difference
  #Y_all <- (0 - B[1+0] - X_all*B[1+1])/B[1+2] - xp # xp is = (0-B[1])/B[3] ,so -xp cancels the  0 - B[1] term at start
  Y_all <-  (-X_all*B[1+1])/B[1+2]  # xp is = (0-B[1])/B[3] ,so -xp cancels the  0 - B[1] term at start
  #head(Y_all)
  
  boun_vals <- cbind(X_all, Y_all)
  lines(boun_vals, col = "black")
}

#2.3 normal vector
{
  v = c(B[3],-B[2])#*B[1] # normal vector #!! This is along the decision boundary, since GLM hyperplane is perpendicular to this line
  #OR v = c(B[3],-B[2]): swop x and y, change one sign
  # can change sign of any one of the 2 betas
  points(x=v[1], y=v[2], col = "black", cex = 1, pch = 5) #plot the normal vector
  text(x=v[1]/2, y=v[2]/3, "v", cex = 1.5, col = "green")
  
}

#2.4 add projection point
{
  a_plot <- matrix(c(0,0,a[1,1],a[2,1]), ncol = 2, byrow = T)  # a was adjusted by -xp
  lines(a_plot, col = "black", cex = 1)
  text(x=a_plot[2,1]/3, y=a_plot[2,2]/2, "a", cex = 1.2, col = "green")
  
  #vv <- B[2]^2 + B[3]^2
  vv = ((sum(v*v))) # sqrt ?
  #av <- a[1]*(-B[2]) + a[2]*(B[3])
  av <- sum(v*a)
  
  # vv
  # av
  # av/vv
  
  proj <- av/vv * v #v = c(-B[3],B[2])
  points(x=proj[1],y=proj[2], col = "pink", cex = 1.25, pch = 16) # !!position on the line is wrong
  text(x=proj[1],y=proj[2], "Projection", cex = 0.8, col = "green",pos = 4)
  
  
  proj_boundary <- proj 
  proj_boundary[2] <- proj_boundary[2] + xp
  proj_boundary
}

# plot target point as a line vector
# 3.1 Direct calculation
# 
{
  #prod_point is the calculated point
  #the line of points should be the possible boundary values
  #find the closest point of the line - should be the same as the projected point: proves distance calc = projection calc
  
  # x = the vector
  # y =  projection onto plane created by GLM coef, ignoring intercept
  # y = the closest point on the plane to x. with distance ||x-y||
  
  library(pdist)
  point_dist <- pdist(t(a),boun_vals)
  min_vals <- which.min(point_dist@dist)
  ## add test point onto the boundary: should be the same point
  points(x=boun_vals[min_vals,1],y=boun_vals[min_vals,2], col = "black", pch = 16, cex = 1)
  
}

#4.1 Matrix method
{
  ## create orthoginal basis for hyperplane
  #[b,0,0,0] = UDV'
  OB <- matrix(c(B[-1],rep(0,p*(p-1))),nrow = p)
  svd_OB <- svd(OB)
  
  # each column in U is perpendicular to each other, therefore if select p-1 for one set, p will remain perpendicular to this set
  Us <- matrix(svd_OB$u[,-1],nrow = p) # U*:p×(p-1) forms a basis for the (p-1)-dimensional boundary hyperplane
  u1 <- matrix(svd_OB$u[,1],nrow = p)  # while u1 is orthogonal to the hyperplane
  
  #projection of point a: U*(U*'U*)-1 U*' = U*U*', since columns of U* are othogonal via SVD
  prod_mat <- (Us%*%t(Us)) 
  
  #U*U*'a = q
  q <- prod_point <- prod_mat %*% a
  points(x=prod_point[1,1], y = prod_point[2,1], col = "darkgreen", pch = 16, cex = 1)
  
}

# final points
proj # from origin:  -1.840269 -2.812394
proj_boundary # -1.840269 -1.771097
# adjusted 
q
boun_vals[min_vals,] #Orginal Space: -1.840000 -1.770686


## 5 Test results

# selected points
i
p
# full data
data[i,1:p]
# standardised data
data2[i,1:p]

# select boundary and give correct variable names: target data point and its decision boundary
boundary_data <- rbind(data2[i,1:p], proj_boundary)
# predict results
predict(model_use, newdata = boundary_data, type = "response")



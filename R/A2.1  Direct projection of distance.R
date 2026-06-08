
#############
### TEST IN 3D VS BIPLOT SEARCH in code 4.0
###############

{ # run all
  
#1 projection to hyperplane
{
  # data point to project >> i
  i<-tdp
  # number of variables
  p<-num_vars # b1x1, b2x2
  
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

{
  xp <- -B[1]/B[1+p]
  a <- t(as.matrix(X[i,1:p]))
  #a[p] <- a[p] - xp # adjust for xp
  #OR 
  a[p] <- a[p] + B[1]/B[1+p]
}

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
}


# projection point and change needed
{
  proj_boundary <- X[tdp,] #get correct format and row names for prediction step
  proj_boundary[1:p] <- q[1:p] # new value
  proj_boundary[p] <- proj_boundary[p] + xp # update for origin adjustment

} 

}
# ############################################
# # plot on to the biplot
# ############################################

# {
#   if(standardise_use == F || CVA_method == T) sv = F
#   proj_boundary_st <- scale(proj_boundary, center = X_center, scale = sv)
#   proj_boundary_Z <- (proj_boundary_st %*% Vr)
#   points(x = proj_boundary_Z[1], y = proj_boundary_Z[2], pch = 16, cex=1, col = "darkgreen" )
# }

# results
# X[tdp,]
# proj_boundary
# proj_boundary -  X[tdp,]
# predict(model_use,   newdata = proj_boundary, type="response")
# 
# summary(model_use)
# X_sd



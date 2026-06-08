
##################################################################################################


X <- iris[,c(1:3)]
pred_col <- ifelse(as.numeric(iris$Species)==2,"red","blue")
num_vars <- 3
var_names <- colnames(iris)[1:num_vars]

X.st <- scale(X, center = T, scale = T)

# calc projection data based on standardised data , if T
svdx <- svd(X.st)

# set projection matrix V
Vmat <- svdx$v
tVmat <- t(Vmat)


library(plotly)
m <- 200

# use 3 dimensions: only works for 3d
# can select the correct CVA, PCA or Rotation here, but rather do it at the start
{
V3 <- Vmat[,c(1:3)]
tV3 <- tVmat[c(1:3),]
}

# Colour datapoints
{
X_3d <- X.st
col_3d <- pred_col
}


tdp <- 1
col_3d[tdp] <- "darkgreen"

  

Z.st <- data.frame(X.st %*% V3)
Z.st <- cbind(Z.st, col_3d)
colnames(Z.st) <- c("x","y","z","c")

data_plot <- plot_ly(data = Z.st, x = ~x, y = ~y, z = ~z, 
                     colors = ~c, ## swopped the z around
                        type = "scatter3d", mode = "markers",
                        
                        marker = list(
                          color = ~c,
                          colorscale = "identity",  # Use identity scale to preserve specified colors
                          showscale = FALSE  # Hide the color scale legend
                        ),
                        showlegend = FALSE
)

# create the variable axis
vector_traces <- list()
for (i in 1:num_vars) {
  vector_trace <- list(
    type = "scatter3d",
    mode = "lines",
    x = c(0, (V3)[i, 1]),
    y = c(0, (V3)[i, 2]),
    z = c(0, (V3)[i, 3]), #svdx$v
    line = list(width = 5,color = "#5E88FC"),
    showlegend = FALSE,
    showscale = FALSE
  )
  vector_traces[[i]] <- vector_trace
}

#add the axis to the dataplot
for (i in 1:num_vars) {
  
  vc <- data.frame(cbind(vector_traces[[i]]$x,
                         vector_traces[[i]]$y,
                         vector_traces[[i]]$z,0)
                   ) * 1 # length of axis
  colnames(vc) <- c("x","y","z","c")
  
  #scatter_plot %>% add_trace(data=vc, x=~x, y=~y, z=~z )
  
  data_plot <- data_plot %>% add_trace(data = vc, x = ~x,                                         # scatter's "x": /r/reference/#scatter-x
                                             y = ~y,                                    # scatter's "y": /r/reference/#scatter-y
                                             z = ~z,
                                             mode = "lines+text",  
                                             type = "scatter3d", ## scatter's "y": /r/reference/#scatter-mode
                                             line = list(                                       # line is a named list, valid keys: /r/reference/#scatter-line
                                               color = "#5E88FC",                               # line's "color": /r/reference/#scatter-line-color
                                               dash = "dashed",
                                               width = 5,
                                               showlegend = FALSE# line's "dash" property: /r/reference/#scatter-line-dash
                                             ),
                                             marker = list(color = 0),
                                             showlegend = FALSE,
                                             text = c("",var_names[i])
                                             
                                             )
  
}

data_plot
 # end 1

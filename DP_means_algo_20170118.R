#### Dirichlet processes clustering ####

# Dp-means algorithm : Kulis + Jordan 2012 #

# For convenience of visualization, we show this in 2D. Later during the web service and practical use- we demo this on large data with many variables

require(ggplot2)
require(reshape2)
require(RColorBrewer)

get_input_data <- function(N) {
  # N : number of desired points
  
  # 3 clusters for concreteness
  # c1 : mu_x = 1, mu_y = 1  -- 
  # c2 = mu_x = 2.5, mu_y = 0.5
  # c3 = mu_x = -0.5, mu_y = 1
  # all sigmas are 0.1 for fun
  
  set.seed(101010) # repro
  
  # cluster mu values
  #mu_x <- c(1, 2.5, -0.5, 0.2, 2, 2.2)
  #mu_y <- c(1, 0.5, 1, 1, 1.3, 2)
  
  mu_x <- seq(1, 10, by = 0.6)
  mu_y <- seq(2, 20, by=1.2)
  clusters_df <- data.frame(mu_x, mu_y)
  
  # data frame for storing values
  
  data <- data.frame(x = rep(NA, N), y = rep(NA, N), assignment = rep(NA, N))
  
  for (i in 1:N) {
    chosen_mus <- clusters_df[sample(1:nrow(clusters_df), 1, replace = FALSE), ]
    
    mu_x <- chosen_mus[1,1]
    mu_y <- chosen_mus[1,2]
    
    if (mu_x)
    x_val <- rnorm(1, mu_x, 3) # remember wew choose all sigmas as 1 
    y_val <- rnorm(1, mu_y, 3)
    data[i, 'x'] <- x_val
    data[i, 'y'] <- y_val
    data[i, 'assignment'] <- as.numeric(rownames(chosen_mus))
    
  }
  
  # convert assignment to a factor
  
  data$assignment <- as.factor(data$assignment)
  
  return(data)
 
}

# Dp means algorithm #####

dp_means <- function(data, lambda = 1, maxiter = 100, tolerance = 1e-3) {
  
  N <- nrow(data)
  k <- 1
  assignment <- rep(1, N) # all points get cluster label 1 at the beginning of course
  
  # we can have only as many clusters as points therefore:
  mu_x <- rep(NA, N)
  mu_y <- rep(NA, N)
  
  # the global mean is by default the first cluster
  mu_x[1] <- mean(data$x)
  
  mu_y[1] <- mean(data$y)
  
  converged <- FALSE
  
  iteration <- 1
  
  # sum of squared errors
  
  ss_old <- 1e10
  ss_new <- 1e10
  
  while ((converged == FALSE) && (iteration <= maxiter)) {
    
    
    for (i in 1:N) {
      distances <- rep(NA, k)
      
      for (j in 1:k) {
        distances[j] <- (data$x[i] - mu_x[j])^2 + (data$y[i] - mu_y[j])^2
      }
      
      if (min(distances) > lambda) {
        # we need to add a new cluster index
        k <- k + 1
        assignment[i] <- k
        mu_x[k] <- data$x[i]
        mu_y[k] <- data$y[i]
      } else {
        assignment[i] <- which(distances == min(distances)) # just assign the label of the min distance cluster center
      }
      
      
    } # end of the loop over all points
    
    # time to assimilate the cluster assignments now
    
    for ( j in 1:k ) {
      if (sum(as.numeric(assignment == j)) > 0) {
        mu_x[j] <- mean(data[assignment == j, 'x'])
        mu_y[j] <- mean(data[assignment == j, 'y'])
      }
    }
    
    ss_new <- 0 # sum of squared errors
    
    for ( i in 1:N ) {
      ss_new <- ss_new + (data[i, 'x'] - mu_x[assignment[i]])^2 + (data[i, 'y'] - mu_y[assignment[i]])^2
    }
    
    cat("iteration : ", iteration, "\n")
    cat("ss_old : ", ss_old, "\n")
    
    ss_change <- ss_old - ss_new
    
    ss_old <- ss_new
    
    if (ss_change < tolerance) {
      converged <- TRUE
    }
    
    
    cat("ss_new : ", ss_new, "\n")
    cat("ss_change : ", ss_change, "\n")
    cat("tolerance : ", tolerance, "\n")
    cat("converged : ", converged, "\n")
    
    iteration <- iteration + 1
    
  } # condition to check for convergence and iteration number
  
  if (converged == FALSE | iteration > maxiter) {
    cat("Did not converge. Try increasing maxiter!!\n")
  }
  
  # final centers
  
  centers <- data.frame(center_x = mu_x, center_y = mu_y)
  
  # update the data with new assignments 
  
  data$assignment_dp_means <- as.factor(assignment) # this is the assignment per our algorithm
  
  return(list(data, lambda, k, ss_new)) # a list with data, the number of clusters, and the final sum-of-squares
  
}

plot_data <- function(output) {
  # output is a data frame containing original points and cluster assignments
  
  g <- ggplot(data = output) + geom_point(aes(x = x, y = y, colour = assignment_dp_means))
  print(g)
  
}

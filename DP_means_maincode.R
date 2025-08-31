#### Dirichlet processes clustering ####

# Dp-means algorithm : Kulis + Jordan 2012 #

# For convenience of visualization, we show this in 2D. Later during the web service and practical use- we demo this on large data with many variables

require(ggplot2)
require(reshape2)
require(RColorBrewer)
require(caTools)

jet.colors = colorRampPalette(c("blue", "cyan",  
                                "yellow", "red")) 

source("/Users/girishnathan/work/research/nonparam_clustering/DP_means/DP_means_algo.R")

##### MAIN CODE --- TEST CODE #####
# For this above dataset - let us plot number of clusters versus lambda #

# input data
num_pts <- 100
d <- get_input_data(num_pts)

# plot the original data

#numCols <- length(levels(d$assignment))

#myColors <- brewer.pal(numCols, "Set1")

#names(myColors) <- levels(d$assignment)

#colScale <- scale_colour_manual(name = "assignment",values = myColors)

g_o <- ggplot(data= d) + geom_point(aes(x = x, y = y, colour = assignment)) #+ colScale
print(g_o)

lambda_loop <- c(1, 2, 5, 10, 20, 50, 100, 1000)
len_lambda_loop <- length(lambda_loop)

results <- list()

ctr = 1
for (l in lambda_loop) {
  results[[ctr]] <- dp_means(d, lambda = l)
  ctr <- ctr + 1
}

# Let us plot as a function of lambda some data
k_vec <- numeric(length = len_lambda_loop)
ss_new_vec <- numeric(length = len_lambda_loop)

for ( i in 1:len_lambda_loop) {
  k_vec[i] <- results[[i]][[3]]
  ss_new_vec[i] <- results[[i]][[4]]
}

k_df <- data.frame(lambda_loop, k_vec)
ss_new_df <- data.frame(lambda_loop, ss_new_vec)

g2 <- ggplot(data = k_df) + geom_point(aes(x = log(lambda_loop), y = k_vec, colour = "red")) + geom_line(aes(x = log(lambda_loop), y = k_vec), colour = "black")
print(g2)

ss_new_df$normalized_ss_new_vec <- ss_new_df$ss_new_vec / num_pts

g3 <- ggplot(data = ss_new_df) + geom_point(aes(x = log(lambda_loop), y = log(normalized_ss_new_vec), colour = "blue")) + 
  geom_line(aes(x = log(lambda_loop), y = log(normalized_ss_new_vec)), colour = "black")
print(g3)

# plot the original data

g_o <- ggplot(data= d) + geom_point(aes(x = x, y = y, colour = assignment))
print(g_o)

# Let us look at what our clustering looks like for each value of lambda

for (l in lambda_loop) {
r_final <- dp_means(d, lambda = l)

g_model <- ggplot(data = r_final[[1]]) + geom_point(aes(x = x, y = y, colour = as.factor(assignment_dp_means)))
print(g_model)

Sys.sleep(1)
# GIF

#rr <- r_final[[1]][, c(1,2,4)]
#rr <- as.matrix(rr)

#write.gif(rr, "/Users/girishnathan/work/research/nonparam_clustering/DP_means/try_plot.gif",
#          col=jet.colors, delay=10)

}

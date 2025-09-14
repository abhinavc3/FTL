library(dplyr)
library(parallel)
library(pbapply)

source("method-functions.R")

# Simulations

#parameters

# DGP parameters
m_grid = c(2,5,10)[1]
n_grid = c(100, 200, 500)[1]
eps_grid = c(1, 2, 10)[c(1,3)]
gamma_grid = c(0.5, 1, 1.5)[1]

# method grid
method = c("kernel", "hist")

# hyper-parmeter grid

kernel_grid = list(list(name = "triangular_kernel",f = triangular_kernel),
                list(name = "gaussian_kernel", f = gaussian_kernel))
h_grid = 2^seq(0,-8,-1)[1:2]
#w_grid = seq(0, 1, 0.05)[1:2]
w_grid = seq(0,1,0.01)[c(1,101)]
# number of replications
n_rep = 2
# Create dataframe
grid_df <- expand.grid(w = w_grid,
                       m = m_grid,
                       n = n_grid,
                       eps = eps_grid,
                       gamma = gamma_grid,
                       kernel = kernel_grid,
                       h = h_grid
                       )
num_parameters = ncol(grid_df)

sim_results_df = grid_df

##############################################
# sim_results_df <- cbind(grid_df, matrix(ncol = n_rep, nrow = nrow(grid_df)))                 
#        
# # Print first few rows of dataframe
# head(sim_results_df)
# 
# #number of samples on which we calculate the accuracy
# n_test = 100
# 
# for(row_index in seq(1, nrow(sim_results_df), length(w_grid))){
#   n = sim_results_df$n[row_index]
#   m = sim_results_df$m[row_index]
#   gamma = sim_results_df$gamma[row_index]
#   
#   for(rep_num in 1:n_rep){
#     #generate train data
#     train_target <- generate_target_data(n = n)
#     train_source <- generate_source_data(n = n, m = m, gamma = gamma)
#   
#     #generating test data
#     test <- generate_target_data(n = n_test)
#   
#     kernel_f = sim_results_df$kernel[[row_index]][2]$f
#     h = sim_results_df$h[row_index]
#     eps = sim_results_df$eps[row_index]
#     
#     est_target <- p_kernel(test, train_target, train_source, h = h, w = 1, eps = eps, kernel_f = kernel_f)[[1]]
#     est_source <- p_kernel(test, train_target, train_source, h = h, w = 0, eps = eps, kernel_f = kernel_f)[[1]]
#        
#     for(i in 1:length(w_grid)){
#       w = w_grid[i]
#       final_est = w * est_target + (1 - w) * est_source
#       predictions <- ifelse(final_est > 0, 1, 0)
#       accuracy <- mean(predictions == test$Y)
#       sim_results_df[row_index + i - 1, num_parameters + rep_num] = accuracy  
#       
#       
#     }
#   }
#   print(paste(row_index, "of", nrow(sim_results_df)))
#   
# }
# 
# for(i in 1:nrow(sim_results_df)){
#   sim_results_df[i, 6] = sim_results_df$kernel[[i]][1]$name
# }
# sim_results_df




######################
# ncpus <- 7
# 
# sim_results_df <- grid_df
# system.time({
# sim_results_list <- mclapply(seq(1,nrow(sim_results_df), length(w_grid)), function(row_index) {
#   n <- sim_results_df$n[row_index]
#   m <- sim_results_df$m[row_index]
#   gamma <- sim_results_df$gamma[row_index]
#   
#   
#   results <- matrix(nrow = length(w_grid), ncol = n_rep)
#   
#   for(rep_num in 1:n_rep){
#     # Generate train data
#     train_target <- generate_target_data(n = n)
#     train_source <- generate_source_data(n = n, m = m, gamma = gamma)
#     
#     # Generate test data
#     test <- generate_target_data(n = n_test)
#     
#     kernel_f <- sim_results_df$kernel[[row_index]]$f
#     h <- sim_results_df$h[row_index]
#     eps <- sim_results_df$eps[row_index]
#     
#     est_target <- p_kernel(test, train_target, train_source, h = h, w = 1, eps = eps, kernel_f = kernel_f)[[1]]
#     est_source <- p_kernel(test, train_target, train_source, h = h, w = 0, eps = eps, kernel_f = kernel_f)[[1]]
#     
#     for(i in 1:length(w_grid)){
#       w <- w_grid[i]
#       final_est <- w * est_target + (1 - w) * est_source
#       predictions <- ifelse(final_est > 0, 1, 0)
#       accuracy <- mean(predictions == test$Y)
#       results[i, rep_num] <- accuracy  
#     }
#   }
#   print(paste(row_index, "of", nrow(sim_results_df)))
#   return(results)
# }, mc.cores = ncpus)
# })


#install.packages("pbapply")


do_all_sim_kernel <- function(sim_results_df, n_rep =7, n_test = 200, w_grid = seq(0,1,0.01), n_cpus = 7){

num_parameters = ncol(sim_results_df)
  
sim_results_list <- pblapply(seq(1, nrow(sim_results_df), length(w_grid)), function(row_index) {
  n <- sim_results_df$n[row_index]
  m <- sim_results_df$m[row_index]
  gamma <- sim_results_df$gamma[row_index]
  
  results <- matrix(nrow = length(w_grid), ncol = n_rep)
  
  for(rep_num in 1:n_rep){
    # Generate train data
    train_target <- generate_target_data(n = n)
    train_source <- generate_source_data(n = n, m = m, gamma = gamma)
    
    # Generate test data
    test <- generate_target_data(n = n_test)
    
    kernel_f <- sim_results_df$kernel[[row_index]]$f
    h <- sim_results_df$h[row_index]
    eps <- sim_results_df$eps[row_index]
    
    est_target <- p_kernel(test, train_target, train_source, h = h, w = 1, eps = eps, kernel_f = kernel_f)[[1]]
    est_source <- p_kernel(test, train_target, train_source, h = h, w = 0, eps = eps, kernel_f = kernel_f)[[1]]
    
    for(i in 1:length(w_grid)){
      w <- w_grid[i]
      final_est <- w * est_target + (1 - w) * est_source
      predictions <- ifelse(final_est > 0, 1, 0)
      accuracy <- mean(predictions == test$Y)
      results[i, rep_num] <- accuracy  
    }
  }
  
  return(results)
}, cl = ncpus)

sim_results_df <- cbind(sim_results_df, do.call(rbind, sim_results_list))
colnames(sim_results_df)[(num_parameters + 1):(ncol(sim_results_df))] <- paste0("Rep_", 1:n_rep)
#col_index = which(names(sim_results_df) == "kernel")
for(i in 1:nrow(sim_results_df)){
  kernel_names[i] = sim_results_df$kernel[[i]][1]$name
}
sim_results_df$kernel = kernel_names
#sim_results_df



# Calculate mean accuracy, lower confidence interval, and upper confidence interval after parallel processing
sim_results_df$mean_results <- apply(sim_results_df[, -(1:num_parameters)], 1, mean)
sim_results_df$sd_results <- apply(sim_results_df[, -(1:num_parameters)], 1, function(row) 2 * sd(row) / sqrt(n_rep))
sim_results_df$lower_ci <- sim_results_df$mean_results - sim_results_df$sd_results
sim_results_df$upper_ci <- sim_results_df$mean_results + sim_results_df$sd_results

#sim_results_df %>% filter(kernel == "gaussian_kernel")

best_h_w_accuracy <- sim_results_df %>%
  group_by(m, n, eps, gamma, kernel) %>%
  summarise(
    max_accuracy = max(mean_results),
    h = first(h[mean_results == max(mean_results)]),
    w = first(w[mean_results == max(mean_results)])
  ) %>%
  ungroup()
#
# Print the dataframe with the best h and w values
as.data.frame(best_h_w_accuracy)
}


final_sim_results_kernel <- do_all_sim_kernel(grid_df, n_rep = 2)

# hist method


# DGP parameters
m_grid = c(2,5,10)[1]
n_grid = c(100, 200, 500)[1]
eps_grid = c(1, 2, 10)[c(1)]
gamma_grid = c(0.5, 1, 1.5)[1]


# hyper-parmeter grid

#kernel_grid = list(list(name = "triangular_kernel",f = triangular_kernel),
#                   list(name = "gaussian_kernel", f = gaussian_kernel))
h_grid = 2^seq(-1.1,-8,-1)[1:2]
#w_grid = seq(0, 1, 0.05)[1:2]
w_grid = seq(0,1,0.01)
# number of replications
n_rep = 2
# Create dataframe
grid_df_hist <- expand.grid(
                       w = w_grid,
                       m = m_grid,
                       n = n_grid,
                       eps = eps_grid,
                       gamma = gamma_grid,
                       h = h_grid
)
#num_parameters = ncol(grid_df)

#sim_results_df = grid_df

do_all_sim_hist <- function(sim_results_df, n_rep =7, n_test = 200, w_grid = seq(0,1,0.01), n_cpus = 7){
  
  num_parameters = ncol(sim_results_df)
  
  sim_results_list <- pblapply(seq(1, nrow(sim_results_df), length(w_grid)), function(row_index) {
    n <- sim_results_df$n[row_index]
    m <- sim_results_df$m[row_index]
    gamma <- sim_results_df$gamma[row_index]
    
    
    results <- matrix(nrow = length(w_grid), ncol = n_rep)
    
    for(rep_num in 1:n_rep){
      # Generate train data
      train_target <- generate_target_data(n = n)
      train_source <- generate_source_data(n = n, m = m, gamma = gamma)
      
      # Generate test data
      test <- generate_target_data(n = n_test)
      
      h <- sim_results_df$h[row_index]
      eps <- sim_results_df$eps[row_index]
      
      est_target_hist <- p_hist(test, train_target, train_source, h = h, w = 1, eps = eps)[[1]]
      est_source_hist <- p_hist(test, train_target, train_source, h = h, w = 0, eps = eps)[[1]]
      
      for(i in 1:length(w_grid)){
        w <- w_grid[i]
        
        final_est_hist <- w * est_target_hist + (1 - w) * est_source_hist
        predictions_hist <- ifelse(final_est_hist > 0, 1, 0)
        accuracy_hist <- mean(predictions_hist == test$Y)
        
        results[i, rep_num] <- accuracy_hist 
        
      }
    }
    
    return(results)
  }, cl = ncpus)
  
  sim_results_df <- cbind(sim_results_df, do.call(rbind, sim_results_list))
  
  
  
  # Calculate mean accuracy, lower confidence interval, and upper confidence interval after parallel processing
  sim_results_df$mean_results <- apply(sim_results_df[, -(1:num_parameters)], 1, mean)
  sim_results_df$sd_results <- apply(sim_results_df[, -(1:num_parameters)], 1, function(row) 2 * sd(row) / sqrt(n_rep))
  sim_results_df$lower_ci <- sim_results_df$mean_results - sim_results_df$sd_results
  sim_results_df$upper_ci <- sim_results_df$mean_results + sim_results_df$sd_results
  
  # Select the row with the maximum average accuracy for each configuration
  best_h_w_accuracy <- sim_results_df %>%
    group_by(m, n, eps, gamma) %>%
    filter(mean_results == max(mean_results)) %>%
    slice(1) %>%
    select(h, w, mean_results, lower_ci, upper_ci)
  
  
  #
  # Print the dataframe with the best h and w values
  as.data.frame(best_h_w_accuracy)
}
final_sim_results_hist <- do_all_sim_hist(grid_df_hist)


# Add a 'method' column to each data frame
final_sim_results_hist$method <- 'histogram'
final_sim_results_kernel$method <- 'kernel'

# Add a 'kernel' column to the histogram data frame with NA values
final_sim_results_hist$kernel <- NA

# Combine the data frames
combined_df <- rbind(final_sim_results_hist[c("method", "m", "n", "eps", "gamma", "kernel", "h", "w", "mean_results", "lower_ci", "upper_ci")],
                     final_sim_results_kernel[c("method", "m", "n", "eps", "gamma", "kernel", "h", "w", "mean_results", "lower_ci", "upper_ci")])

# View the combined data frame
print(combined_df)

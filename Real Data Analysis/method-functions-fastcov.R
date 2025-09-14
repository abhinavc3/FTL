#DGP

identity_fun <- function(x) x

## target function
eta_T <- function(x, C = 1) {
  d <- ncol(x)
  
  prodvec <- rep(1, nrow(x))
  
  for(j in 1:d){
    prodvec <- prodvec*(x[,j]-0.5) 
  }
  
  return(0.5 + pmax(
    pmin(
       C *(abs(prodvec))^(0.5*1/d) * sign(prodvec),
      0.5),
    -0.5)) 
}


## source function
eta_S <- function(x, C = 1, gamma1 = 1) {
  pmax( pmin(
    0.5 +  sign((eta_T(x=x, C = C) - 0.5)) * abs((eta_T(x=x, C = C) - 0.5))^gamma1,
    1),
    0)
}

generate_target_data <- function(n, d = 2, C = 1) {
  Y <- numeric(n)
  #X <- matrix(NA, nrow = n, ncol = d)
  
  X <- matrix(runif(n*d), n, d)
  Y <- rbinom(n, 1, eta_T(X, C = C))
  
  #for (i in 1:n) {
  #  X[i, ] <- runif(d)
  #  Y[i] <- rbinom(1, 1, eta_T(X[i, ], C = C))  # Pass C to eta_T
  #}
  
  return(list(Y = Y, X = X))
}

generate_source_data <- function(n, m, d = 2, C = 1, gamma1 = 1) {
  source_data = list()
  for(s in 1:m){
    Y <- numeric(n)
    X <- matrix(NA, nrow = n, ncol = d)
    
    X <- matrix(runif(n*d), n, d)
    Y <- rbinom(n, 1, eta_S(X, C = C, gamma1 = gamma1))
  
    #for (i in 1:n) {
    #  X[i, ] <- runif(d)
    #  Y[i] <- rbinom(1, 1, eta_S(X[i, ], C = C, gamma1 = gamma1))  # Pass C to eta_T
    #}
    
    source_data = c(source_data, list(list(Y = Y, X = X)))
  }
  return(source_data)
}


# kernel based classifier

# Gaussian kernel function
gaussian_kernel <- function(a, b, h) {
  d <- length(b)
  abs_diff <- t(abs(t(a) - b)) / h
  l2_abs_diff <- sqrt(rowSums(abs_diff^2))
  kernel_value <- h^(-d) * exp(-(l2_abs_diff^2) / (2 ))
  return(kernel_value)
}


# Define the triangular kernel function
triangular_kernel <- function(a, b, h) {
  d = length(b)
  abs_diff <- t(abs(t(a) - b)) / h
  l2_abs_diff <- sqrt(rowSums(abs_diff^2))
  l2_abs_diff[l2_abs_diff > 1] = 1
  kernel_value <- (h^(-d)) * ((1 - l2_abs_diff) )^((d+1)/2)
  return(kernel_value)
}

# Define the kernel based estimator

#' Title
#'
#' @param new_data data on which accuracy is measured
#' @param train_target list has attributes Y and X
#' @param train_source has data from m sources (list of m lists)
#' @param w adjusts the relative weight of the target(w) and source (1-w)
#' @param h bandwidth parameter
#' @param priv TRUE/FALSE 
#' @param eps 
#' @param delta 
#' @param kernel 
#'
#' @return
#' @export
#'
#' @examples
p_kernel <- function(new_data, train_target, train_source, wvec = c(1, rep(0,m)),
                     h = 0.01, priv = T, eps = 1, delta = 1/length(train_target$Y)^2,
                     kernel_f = triangular_kernel, seed = runif(1)) {
  # Number of samples in the target training set
  #set.seed(seed)
  d <- ncol(train_target$X)
  n_train_target <- nrow(train_target$X)
  
  # Number of test samples
  n_test <- nrow(new_data$X)
  
  # Initialize vector to store sum of weighted differences for each test sample
  sum_diff <- numeric(n_test)
  
  # Loop through each test sample
  for (j in 1:n_test) {
    # Initialize sum of weighted differences for the current test sample
    sum_diff_test <- 0
    
    kernel_weight <- kernel_f(train_target$X, new_data$X[j,], h)
    
    sum_diff[j] <- sum((train_target$Y - mean(train_target$Y)) * kernel_weight)
    
    #sum_diff[j] <- sum((train_target$Y - 0.5) * kernel_weight)
    
  }
  
  
  # Compute the probability estimates for each test sample by averaging over all training samples
  p_estimates_target <- sum_diff / n_train_target 
  
  
  #if(priv == T){
  #  kernel_matrix <- matrix(0, nrow = n_test, ncol = n_test)
  #  
  #  for (j in 1:n_test) {
  #      kernel_matrix[, j] <- kernel_f(new_data$X, new_data$X[j, ], h)
  #  }
    
  #  K_max = 1
    
    # Perform eigenvalue decomposition
  #  eig_decomp <- eigen(cov_matrix)
  #  Lambda_sqrt <- diag(sqrt(eig_decomp$values + 10^(-8)))
  #  V <- eig_decomp$vectors
    
  #  Z = generate_rmvnorm_eigen(1, cov_matrix = kernel_matrix)
  #  noise = sqrt(K_max * 2* log(2/delta))/(n_train_target *eps) * Z
  #  p_estimates_target = p_estimates_target + noise
  #}
  
  m = length(train_source) 
  p_estimates_source = matrix(nrow = m, ncol = n_test)
  
  train_ss <- rep(0, m)
  
  for(s in 1:m){
    sum_diff <- numeric(n_test)
    
    for (j in 1:n_test) {
      
      train_ss[s] = length(train_source[[s]]$Y)
      
      kernel_weight <- kernel_f(train_source[[s]]$X, new_data$X[j,], h)
      
      sum_diff[j] <- sum((train_source[[s]]$Y - mean(train_source[[s]]$Y)) * kernel_weight)
      
      #sum_diff[j] <- sum((train_source[[s]]$Y - 0.5) * kernel_weight)
      
      
    }
    
    p_estimates_source[s,] <- sum_diff / train_ss[s] 
    
   
  }
  
  if(priv == T){
    kernel_matrix <- matrix(0, nrow = n_test, ncol = n_test)
    
    
    for (j in 1:n_test) {
      kernel_matrix[, j] <- kernel_f(new_data$X, new_data$X[j, ], h)
    }
    
    eig_decomp <- eigen(kernel_matrix)
    Lambda_sqrt <- sqrt(eig_decomp$values + 10^(-4))
    V <- eig_decomp$vectors
    
    sig_half <- t(t(V)*Lambda_sqrt)
    
    K_max = 1
    
    Z_target = generate_rmvnorm_eigen(1, sighalf = sig_half)
    noise_target = sqrt(K_max * 2* log(2/delta))/(n_train_target *eps) * Z_target
    p_estimates_target = p_estimates_target + noise_target
    
    Z_source = generate_rmvnorm_eigen(m, sighalf = sig_half)
    noise_source = sqrt(K_max * 2* log(2/delta))/(train_ss *eps) * Z_source
    p_estimates_source = p_estimates_source + noise_source
  }
  
  p_estimates_mat <- rbind(p_estimates_target, p_estimates_source)
  
  p_estimates = colSums(p_estimates_mat*wvec)
  # Compute predictions for each test sample
  predictions <- ifelse(p_estimates > 0, 1, 0)
  
  return(list(p_estimates, predictions, p_estimates_mat))
}


# adaptive kernel estimator

p_kern_adapt <- function(new_data, train_target, train_source, wvec = NULL, wmat = NULL,
                         eps = 1, delta = 1/length(train_target$Y)^2, target_only = F, hmognus = F,
                         kernel_f = triangular_kernel) {
  d = ncol(new_data$X)
  n_test = nrow(new_data$X)
  n_train_target = length(train_target$Y)
  m = length(train_source)
  
  n_train_source <- rep(NA, m)
  
  for(s in 1:m){
    n_train_source[s] = length(train_source[[s]]$Y) 
  }

  n_star = min(n_train_target,n_train_target^2*eps^2) + sum(pmin(n_train_source,n_train_source^2*eps^2))
  
  h_grid =  2^(-seq(-1,log(n_star, base = 2)/d, 1)) 
  H = length(h_grid)
  #common_seed = runif(H)
  r_mat = matrix(nrow = n_test, ncol = H)
  K_max = 1
  
  if(target_only){
    wvec = c(1,rep(0,m))
  }
  
  if(is.null(wvec)){
    
    w_grid = seq(0, 1, 0.05)
    
    if(hmognus){
      
      wmat <- cbind(w_grid, (1-w_grid)%*%matrix(1/m,1,m))
    }else{
      
      if(is.null(wmat)){
        wmat <- UnitSimplex(m+1,12)$V
      }
    }
  }else{
    wmat = matrix(wvec, nrow = 1)
  }
  
  
  
  W = nrow(wmat)
  w_star_mat = matrix(nrow = n_test, ncol = H)
  
  
  
  #target_est = matrix(nrow =n_test, ncol = H)
  #source_est = matrix(nrow =n_test, ncol = H)
  
  stdevs <- matrix(NA, H, m+1)
  
  server_ests <- list()
  r_mat <- matrix(NA, n_test, H)
  w_star_mat <- matrix(NA, n_test, H)
  
  for( i in 1:H){
    #target_est[,i] = p_kernel(new_data, train_target, train_source, h = h_grid[i], w = 1, eps = eps/H, delta= delta/H, kernel_f = kernel_f)[[1]]
    #source_est[,i] = p_kernel(new_data, train_target, train_source, h = h_grid[i], w = 0, eps = eps/H, delta= delta/H, kernel_f = kernel_f)[[1]]
    
    h = h_grid[i]
    
    server_ests_h = p_kernel(new_data, train_target, train_source, h = h_grid[i], eps = eps/H, delta= delta/H, kernel_f = kernel_f)[[3]]
    
    wsignal <- wmat %*% server_ests_h
    
    
    target_sd <- sqrt(1/(3 * n_train_target * h^d) + K_max * 2* log(2*H/delta)/((n_train_target * eps/H)^2 *h^(2*d)))
    source_sd <- sqrt(1/(3* n_train_source * h^d) + K_max * 2* log(2*H/delta)/((n_train_source *eps/H)^2 *h^(2*d)))
    
    stdevs <- c(target_sd, source_sd)
    
    #wvar <- (colSums(t(wmat) * stdevs))^2
    
    wvar <- colSums(t(wmat^2) * stdevs^2)
    
    snr_wmat <- wsignal^2/wvar
    
    w_index <- apply(snr_wmat, 2, which.max)
    
    r_mat[,i] = apply(snr_wmat, 2, max) 
    w_star_mat[,i] = w_index
    
    server_ests[[i]] <- (wmat%*%server_ests_h)
   
  }
  
  #for(i in 1:H){
  #  h = h_grid[i]
  #  snr_mat = matrix(nrow = n_test, ncol = W)
  #  signal_target = target_est[,i]
  #  signal_source = source_est[,i]
  #  for(j in 1:W){
  #    w = w_grid[j]
      
      #H1 = delta/2
      
  #    target_sd <- sqrt(1/(3 * n_train_target * h^d) + K_max * 2* log(2*H/delta)/((n_train_target * eps/H)^2 *h^(2*d)))
  #    source_sd <- sqrt(1/(3* n_train_source * h^d) + K_max * 2* log(2*H/delta)/((n_train_source *eps/H)^2 *h^(2*d)))
      
  #    variance = ((w * target_sd) + ((1-w)/sqrt(m) * source_sd))^2
           
        
  #    signal = w * signal_target + (1 - w) * signal_source
      
  #    snr_mat[,j] = (signal^2 / variance)
  #  }
  #  r_mat[,i] = apply(snr_mat, 1, max) 
  #  w_star_mat[,i] = apply(snr_mat, 1, which.max)
  #}
  
  w_star = numeric(n_test)
  p_estimates <- rep(NA, n_test)
  # threshold
  
  #thresh <- 2.25* K_max *log(n_star*H)
  
  thresh <- 2.25* K_max *(m+1)* log(n_star*H*(m+1))
  
  
  
  # Initialize vector to store results
  first_exceed_indices <- numeric(nrow(r_mat))
  
  # Loop through each row of r_mat 
  for (i in 1:nrow(r_mat)) {
    # Find the index of the first element that exceeds the threshold starting from the end
    exceed_index <- which(r_mat[i,] > thresh)
    
    # If no element exceeds the threshold, set index to 0
    if (length(exceed_index) == 0) {
      first_exceed_index <- which.max(r_mat[i,])
    } else{
      # Find the index of the first element that exceeds the threshold starting from the end
      first_exceed_index = max(exceed_index)
    }
    
    # Store the index in the result vector
    first_exceed_indices[i] <- first_exceed_index
    w_star[i] = w_star_mat[i,first_exceed_index]
    
    p_estimates[i] = (server_ests[[first_exceed_index]])[w_star[i],i]
  }
  
  # Output the result vector
  h_star = h_grid[first_exceed_indices]  
  
  bayes_p_estimates = eta_T(new_data$X) - 1/2
  
  predictions <- ifelse(plogis(p_estimates) > 0.5, 1, 0)
  
  bayes_predictions <- ifelse(bayes_p_estimates > 0, 1, 0)
  
  return(list(plogis(p_estimates), predictions, h_star, bayes_predictions))
}




#Define the Rectangular Kernel
# return 1 or 0 based on whether point lies inside a box or not
rectangular_kernel <- function(a, b, h) {
  d <- length(b)
  abs_diff <- t(abs(t(a) - b)) / h
  max_abs_diff <- max(abs_diff)
  
  kernel_value <- rep(1, nrow(a))
  
  for(j in 1:d){
    kernel_value[abs_diff[,j] > 1] = 0
  }
  
  return(kernel_value)
}

# Function to find the closest point in a grid to a given point
find_closest_point <- function(grid_points, point) {
  d = length(point)
  # Calculate squared distances between the point and each point in the grid
  dist_sq <- rowSums((grid_points - 
                        matrix(rep(point, nrow(grid_points)) , ncol = d, byrow = T))^2)
  
  # Find the index of the point in the grid with the minimum distance
  closest_index <- which.min(dist_sq)
  
  # Return the closest point
  return(list(grid_points[closest_index, ],closest_index))
}


# hist based classifier on a grid of values
p_hist <- function(new_data, train_target, train_source, w,
                   h = 0.01, priv = T, eps = 1, delta = 1/length(train_target$Y)^2) {
  # Number of samples in the training set
  n_train_target <- nrow(train_target$X)
  
  # Number of test samples
  n_test <- nrow(new_data$X)
  
  d <- ncol(new_data$X)
  
  # Initialize vector to store sum of weighted differences for each test sample
  sum_diff <- numeric(n_test)
  
  if (d > 1) {
    grid_points <- as.matrix(expand.grid(replicate(d, seq(h, 1-h, by = h), simplify = FALSE)), ncol = d)
  } else {
    grid_points <- seq(h, 1-h, by = h)  # For d = 1, directly create a sequence
  }
  
  
  
  if(priv == T){
    noise = cbind(grid_points,rnorm(nrow(grid_points)))
  }
  # Loop through each test sample
  for (j in 1:n_test) {
    # Find the closest point in grid_points from the current test sample
    
    closest_point <- find_closest_point(grid_points, as.vector(new_data$X[j,]))[[1]]
    # Initialize sum of weighted differences for the current test sample
    sum_diff_test <- 0
    
    kernel_weight <- rectangular_kernel(train_target$X, closest_point, h)
    
    sum_diff_test <- sum((train_target$Y - 0.5)*kernel_weight)
    
    
    # Store the sum of weighted differences for the current test sample
    
    
    if(priv == T){
      closest_index = find_closest_point(grid_points, new_data$X[j,])[[2]]
      sum_diff_test = sum_diff_test + (2 * 2^d * sqrt(log(1/delta))/eps) * noise[closest_index, d + 1]
    }
    sum_diff[j] <- sum_diff_test 
  }
  
  # Compute the probability estimates for each test sample by averaging over all training samples
  p_estimates_target <- sum_diff / n_train_target 
  
  m = length(train_source) 
  p_estimates_source = matrix(nrow = m, ncol = n_test)
  for(s in 1:m){
    train_ss = length(train_source[[s]]$Y)
    if(priv == T){
      noise = cbind(grid_points,rnorm(nrow(grid_points)))
    }
    for (j in 1:n_test) {
      closest_point <- find_closest_point(grid_points, as.vector(new_data$X[j,]))[[1]]
      
      
      kernel_weight <- rectangular_kernel(train_source[[s]]$X, closest_point, h)
      sum_diff_test <- sum((train_source[[s]]$Y - 0.5) * kernel_weight)
      
      if(priv == T){
        closest_index = find_closest_point(grid_points, new_data$X[j,])[[2]]
        sum_diff_test = sum_diff_test + (2 * 2^d * sqrt(log(1/delta))/eps) * noise[closest_index, d + 1]
      }
      sum_diff[j] <- sum_diff_test 
    }
    p_estimates_source[s,] <- sum_diff / train_ss 
  }
  
  p_estimates = w * p_estimates_target + (1-w) * colMeans(p_estimates_source)
  # Compute predictions for each test sample
  predictions <- ifelse(p_estimates > 0, 1, 0)
  
  return(list(p_estimates, predictions))
}

#function for measuring accuracy

calculate_accuracy <- function(predictions, true_labels) {
  # Ensure predictions and true labels have the same length
  if (length(predictions) != length(true_labels)) {
    stop("Length of predictions and true_labels must be the same.")
  }
  
  # Calculate accuracy
  correct_predictions <- sum(predictions == true_labels)
  total_predictions <- length(predictions)
  accuracy <- correct_predictions / total_predictions
  
  return(accuracy)
}

generate_rmvnorm_eigen <- function(n, sighalf, mean_vector = rep(0,nrow(sighalf))) {
  dim <- length(mean_vector)
  
  z <- matrix(rnorm(n * dim), nrow = n)
  
  # Transform independent standard normal random variables
  
  x <- t(mean_vector + (sighalf %*% t(z)))
  
  
  return(x)
}




### simulator functions

do_all_sim_kernel <- function(sim_results_df, n_rep =7, n_test = 200, w_grid = seq(0,1,0.01), n_cpus = 7){
  
  num_parameters = ncol(sim_results_df)
  
  sim_results_list <- pblapply(seq(1, nrow(sim_results_df), length(w_grid)), function(row_index) {
    # Open a connection in append mode
    con <- file("log.txt", "a")
    
    # Write data to the file, appending it
    writeLines(paste(row_index, "of", nrow(sim_results_df)), con = con)
    
    # Close the connection after writing
    close(con)
    n <- sim_results_df$n[row_index]
    m <- sim_results_df$m[row_index]
    gamma1 <- sim_results_df$gamma[row_index]
    
    results <- matrix(nrow = length(w_grid), ncol = n_rep)
    
    for(rep_num in 1:n_rep){
      # Generate train data
      train_target <- generate_target_data(n = n)
      train_source <- generate_source_data(n = n, m = m, gamma1 = gamma1)
      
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
  }, cl = n_cpus)
  
  sim_results_df <- cbind(sim_results_df, do.call(rbind, sim_results_list))
  colnames(sim_results_df)[(num_parameters + 1):(ncol(sim_results_df))] <- paste0("Rep_", 1:n_rep)
  #col_index = which(names(sim_results_df) == "kernel")
  kernel_names = numeric(nrow(sim_results_df))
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
  
  # Select the row with the maximum average accuracy for each configuration
  best_h_w_accuracy <- sim_results_df %>%
    group_by(m, n, eps, gamma, kernel) %>%
    filter(mean_results == max(mean_results)) %>%
    slice(1) %>%
    select(h, w, mean_results, lower_ci, upper_ci)
  
  #
  # Print the dataframe with the best h and w values
  as.data.frame(best_h_w_accuracy)
}


do_all_sim_hist <- function(sim_results_df, n_rep =7, n_test = 200, w_grid = seq(0,1,0.01), n_cpus = 7){
  
  num_parameters = ncol(sim_results_df)
  
  sim_results_list <- pblapply(seq(1, nrow(sim_results_df), length(w_grid)), function(row_index) {
    cat(row_index)
    n <- sim_results_df$n[row_index]
    m <- sim_results_df$m[row_index]
    gamma1 <- sim_results_df$gamma[row_index]
    
    
    results <- matrix(nrow = length(w_grid), ncol = n_rep)
    
    for(rep_num in 1:n_rep){
      # Generate train data
      train_target <- generate_target_data(n = n)
      train_source <- generate_source_data(n = n, m = m, gamma1 = gamma1)
      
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
  }, cl = n_cpus)
  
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

do_all_sim_kern_adapt <- function(sim_results_df, n_rep =7, n_test = 200, n_cpus = 7){
  num_parameters = ncol(sim_results_df)
  
  sim_results_list <- pblapply(seq(1, nrow(sim_results_df)), function(row_index) {
    # Open a connection in append mode
    con <- file("log.txt", "a")
    
    # Write data to the file, appending it
    writeLines(paste(row_index, "of", nrow(sim_results_df)), con = con)
    
    # Close the connection after writing
    close(con)
    n <- sim_results_df$n[row_index]
    m <- sim_results_df$m[row_index]
    gamma1 <- sim_results_df$gamma[row_index]
    
    results <- numeric(n_rep)
    
    for(rep_num in 1:n_rep){
      # Generate train data
      train_target <- generate_target_data(n = n)
      train_source <- generate_source_data(n = n, m = m, gamma1 = gamma1)
      
      # Generate test data
      test <- generate_target_data(n = n_test)
      
      kernel_f <- sim_results_df$kernel[[row_index]]$f
      eps <- sim_results_df$eps[row_index]
      
      
      predictions <- p_kern_adapt(test,train_target,train_source,eps= eps, kernel_f = kernel_f)[[2]]
      accuracy <- mean(predictions == test$Y)
      results[rep_num] <- accuracy 
      
    }
    
    return(results)
  }, cl = n_cpus)
  
  sim_results_df <- cbind(sim_results_df, do.call(rbind, sim_results_list))
  
  colnames(sim_results_df)[(num_parameters + 1):(ncol(sim_results_df))] <- paste0("Rep_", 1:n_rep)
  #col_index = which(names(sim_results_df) == "kernel")
  kernel_names = numeric(nrow(sim_results_df))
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
  
  average_accuracy <- sim_results_df %>%
    select(m, n, eps, gamma, kernel, mean_results, lower_ci, upper_ci)
  
  #
  # Print the dataframe with the best h and w values
  as.data.frame(average_accuracy)
}
  
do_all_sim_kernel_TL <- function(sim_results_df, n_rep =7, n_test = 200, w_grid = seq(0,1,0.01), n_cpus = 7){
  
  num_parameters = ncol(sim_results_df)
  
  sim_results_list <- pblapply(seq(1, nrow(sim_results_df), length(w_grid)), function(row_index) {
    # Open a connection in append mode
    con <- file("log.txt", "a")
    
    # Write data to the file, appending it
    writeLines(paste(row_index, "of", nrow(sim_results_df)), con = con)
    
    # Close the connection after writing
    close(con)
    n <- sim_results_df$n[row_index]
    m <- sim_results_df$m[row_index]
    gamma1 <- sim_results_df$gamma[row_index]
    
    results <- matrix(nrow = length(w_grid), ncol = n_rep)
    
    for(rep_num in 1:n_rep){
      # Generate train data
      train_target <- generate_target_data(n = n)
      train_source <- generate_source_data(n = n, m = m, gamma1 = gamma1)
      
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
  }, cl = n_cpus)
  
  sim_results_df <- cbind(sim_results_df, do.call(rbind, sim_results_list))
  colnames(sim_results_df)[(num_parameters + 1):(ncol(sim_results_df))] <- paste0("Rep_", 1:n_rep)
  #col_index = which(names(sim_results_df) == "kernel")
  kernel_names = numeric(nrow(sim_results_df))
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
  
  # Select the row with the maximum average accuracy for each configuration
  best_h_w_accuracy <- sim_results_df %>%
    group_by(m, n, eps, gamma, kernel) %>%
    filter(mean_results == max(mean_results)) %>%
    slice(1) %>%
    select(h, w, mean_results, lower_ci, upper_ci)
  
  best_h_w_accuracy$method = 'FTK'
  
  accuracy_target <- sim_results_df %>%
    filter(w == 1) %>%
    group_by(m, n, eps, gamma, kernel) %>%
    filter(mean_results == max(mean_results)) %>%
    slice(1) %>%
    select(h, w, mean_results, lower_ci, upper_ci)
  accuracy_target$method = 'targetFTK'
  
  # accuracy_all <- sim_results_df %>%
  #   filter(w == 0.5) %>%
  #   group_by(m, n, eps, gamma, kernel) %>%
  #   filter(mean_results == max(mean_results)) %>%
  #   slice(1) %>%
  #   select(h, w, mean_results, lower_ci, upper_ci)
  # accuracy_all$method = 'allFTK'
  
  # Print the dataframe with the best h and w values
  #as.data.frame(rbind(best_h_w_accuracy,accuracy_target,accuracy_all))
  as.data.frame(rbind(best_h_w_accuracy,accuracy_target))
  
}




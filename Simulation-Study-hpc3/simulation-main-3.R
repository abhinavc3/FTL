list.of.packages <- c("dplyr",
                      "parallel",
                      "pbapply",
                      "ggplot2"
)

new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]

if(length(new.packages) > 0){
  install.packages(new.packages, dep=TRUE, repos = 'http://cran.us.r-project.org')
}

#loading packages
for (package.i in list.of.packages) {
  suppressPackageStartupMessages(library(package.i,
                                         character.only = TRUE))
}
print("Starting Code and loading the functions")
source("method-functions.R")
print("functions are loaded")

####################################
###### Simulation Study 3 (effect of m)
####################################

#sim parameters
n_cpus = 30
n_test = 500
n_rep = 50

# studying the effect of gamma for different epsilon
w_grid = seq(0,1,0.01)
m_grid = c(1, 2, 5, 10, 20)
n_grid = c(100, 200, 500)[3]
eps_grid = c(1, 8)
gamma_grid = c(0.25, 1, 4)


# hyper-parmeter grid

kernel_grid = list(list(name = "triangular_kernel",f = triangular_kernel),
                   list(name = "gaussian_kernel", f = gaussian_kernel))
h_grid = 2^seq(-1.1,-8,-1)[1:7]
#w_grid = seq(0, 1, 0.05)[1:2]
#w_grid = seq(0,1,0.01)
# number of replications
#n_rep = 1
# Create dataframe
grid_df_kern <- expand.grid(w = w_grid,
                            m = m_grid,
                            eps = eps_grid,
                            gamma = gamma_grid,
                            kernel = kernel_grid,
                            h = h_grid
)

grid_df_kern$n <- round(n_grid / grid_df_kern$m)


grid_df_hist <- expand.grid(
  w = w_grid,
  m = m_grid,
  eps = eps_grid,
  gamma = gamma_grid,
  h = h_grid
)

grid_df_hist$n <- round(n_grid / grid_df_hist$m)

final_results_kernel = do_all_sim_kernel(grid_df_kern,n_test = n_test, n_rep = n_rep, w_grid = w_grid, n_cpus = n_cpus)
final_results_hist = do_all_sim_hist(grid_df_hist, n_test = n_test, n_rep = n_rep, w_grid = w_grid, n_cpus = n_cpus)

# Add a 'method' column to each data frame
final_results_hist$method <- 'histogram'
final_results_kernel$method <- 'kernel'

# Add a 'kernel' column to the histogram data frame with NA values
final_results_hist$kernel <- NA

# Combine the data frames
combined_results <- rbind(final_results_hist[c("method", "m", "n", "eps", "gamma", "kernel", "h", "w", "mean_results", "lower_ci", "upper_ci")],
                          final_results_kernel[c("method", "m", "n", "eps", "gamma", "kernel", "h", "w", "mean_results", "lower_ci", "upper_ci")])

# View the combined data frame
print(combined_results)


# Filter to include only the relevant rows for the three methods
accuarcy_vs_m <- combined_results %>%
  filter(method == 'histogram' | 
           (method == 'kernel' & kernel %in% c('triangular_kernel', 'gaussian_kernel'))) %>%
  mutate(method_kernel = if_else(method == 'histogram', 'histogram', paste(kernel)))

save(accuarcy_vs_m, file = "Results/sim-study-3.rda")

print("Simulation Finished")
# Create the plot
#ggplot_object <- ggplot(filtered_data, aes(x = eps, y = mean_results, color = method_kernel)) +
#  geom_point() +
#  geom_line() +
#  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +
#  facet_wrap(~gamma) +
#  labs(x = "Epsilon (eps)", y = "Accuracy", color = "Method") +
#  theme_minimal() 

# Print the plot
#print(ggplot_object)


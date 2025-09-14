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
###### Simulation Study 4 adaptive method (effect of epsilon)
####################################

#sim parameters
n_cpus = 30
n_test = 500
n_rep = 50

# studying the effect of gamma for different epsilon
#w_grid = seq(0,1,0.01)
m_grid = c(1, 2, 5, 10)[1]
n_grid = c(100, 200, 500)[3]
#eps_grid = c(1, 2, 4, 8, 16)
eps_grid = c(2^(-4), 2^(-3), 2^(-2), 2^(-1), 1, 2, 4, 8, 16)
gamma_grid = c(0.5, 1, 1.5)


# hyper-parmeter grid

kernel_grid = list(list(name = "triangular_kernel",f = triangular_kernel),
                   list(name = "gaussian_kernel", f = gaussian_kernel))
#h_grid = 2^seq(-1.1,-8,-1)[1:7]
#w_grid = seq(0, 1, 0.05)[1:2]
#w_grid = seq(0,1,0.01)
# number of replications
#n_rep = 1
# Create dataframe
grid_df_kern_adapt <- expand.grid(m = m_grid,
                                  n = n_grid,
                                  eps = eps_grid,
                                  gamma = gamma_grid,
                                  kernel = kernel_grid
)


final_results_kern_adapt = do_all_sim_kern_adapt(grid_df_kern_adapt,n_test = n_test, n_rep = n_rep, n_cpus = n_cpus)

# Add a 'method' column to each data frame
final_results_kern_adapt$method <- 'adaptive_kernel'

accuarcy_vs_eps_kern_adapt = final_results_kern_adapt

print(accuarcy_vs_eps_kern_adapt)

save(accuarcy_vs_eps_kern_adapt, file = "Results/sim-study-4.rda")

print("Simulation Finished")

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
###### Simulation Study 5 (effect of source data across epsilon)
####################################

#sim parameters
n_cpus = 7
n_test = 100
n_rep = 100
#n_rep = 5

# studying the effect of gamma for different epsilon
#w_grid = seq(0,1,0.01)
m_grid = c(1, 2, 5, 10)[1]
n_grid = c(100, 200, 500)[1]
#eps_grid = c(1, 2, 4, 8, 16)
eps_grid = c(2^(-4), 2^(-3), 2^(-2), 2^(-1), 1, 2, 4, 8, 16)
w_grid = seq(0,1,0.01)
gamma_grid = c(0.5, 1, 1.5)


# hyper-parmeter grid

kernel_grid = list(list(name = "triangular_kernel",f = triangular_kernel),
                   list(name = "gaussian_kernel", f = gaussian_kernel))
h_grid = 2^seq(-1.1,-8,-1)[1:6] # suitable for n = 100
#w_grid = seq(0, 1, 0.05)[1:2]
#w_grid = seq(0,1,0.01)
# number of replications
#n_rep = 1
# Create dataframe


grid_df_kern <- expand.grid(w = w_grid,
                                   m = m_grid,
                                   n = n_grid,
                                   eps = eps_grid,
                                   gamma = gamma_grid,
                                   kernel = kernel_grid,
                                   h = h_grid
)

accuarcy_vs_epsilon_TL = do_all_sim_kernel_TL(grid_df_kern,n_test = n_test, n_rep = n_rep, w_grid = w_grid, n_cpus = n_cpus)




# View the combined data frame
print(accuarcy_vs_epsilon_TL)



 save(accuarcy_vs_epsilon_TL, file = "Results/sim-study-5.rda")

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


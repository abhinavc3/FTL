source("method-functions.R")

#generating train data
train_target <- generate_target_data(n = 500, C = 1)
train_source <- generate_source_data(n = 500, m = 5, gamma = 1.5)

#generating test data
test <- generate_target_data(n = 200)
true_labels = test$Y

get_best_para_kernel(test, train_target, train_source, n_rep =1, w_grid = w_grid, h_grid = h_grid)

predicted_labels_kernel = p_kernel(test, train_target, train_source, w = 0,h = 0.5,priv = T, eps = 500)[[2]]
predicted_labels_kern_adapt = p_kern_adapt(test, train_target, train_source,priv = T, eps = 0.1)[[2]]
predicted_labels_hist = p_hist(test, train_target, train_source, w = 0.01,h = 0.1,priv = T, eps = 5)[[2]]

table(true_labels)
table(true_labels, predicted_labels_kernel)
table(true_labels, predicted_labels_kern_adapt)
table(true_labels, predicted_labels_hist)

data = generate_data(n = 5000, d = 2,eta_P, C = 1)
#data

#defining the grid of hyper-parameters

w_grid = seq(0,1,0.1)
h_grid = 2^seq(-1,-7, -1)

# Define the number of rows for the test set
num_rows_test <- 500  
# Splitting the data into test and train sets
test <- list(Y = data$Y[1:num_rows_test], X = as.matrix(data$X[1:num_rows_test, ]))
train <- list(Y = data$Y[-(1:num_rows_test)], X = as.matrix(data$X[-(1:num_rows_test), ]))

true_labels = test$Y

#pred_hist = p_hist(test, train, h = 0.22, priv = F)[[2]]
#calculate_accuracy(pred_hist, true_labels)

#pred_kernel = p_kernel(test, train, h = 0.3, priv = T)[[2]]


#calculate_accuracy(pred_hist, true_labels)
#calculate_accuracy(pred_kernel, true_labels)

# Define a range of bandwidth values
h_values <- seq(0.01, 0.5, by = 0.01)
eps = 0.1
# Initialize vectors to store accuracy values
accuracy_hist <- numeric(length(h_values))
accuracy_tri_kernel <- numeric(length(h_values))
accuracy_rec_kernel <- numeric(length(h_values))

# Calculate accuracy for each value of h
for (i in seq_along(h_values)) {
  pred_hist <- p_hist(test, train, h = h_values[i], priv = T, eps = eps)[[2]]
  pred_tri_kernel <- p_kernel(test, train, h = h_values[i], priv = T,eps =eps, kernel = triangular_kernel)[[2]]
  pred_rec_kernel <- p_kernel(test, train, h = h_values[i], priv = T,eps = eps, kernel = rectangular_kernel)[[2]]
  accuracy_hist[i] <- calculate_accuracy(pred_hist, true_labels)
  accuracy_tri_kernel[i] <- calculate_accuracy(pred_tri_kernel, true_labels)
  accuracy_rec_kernel[i] <- calculate_accuracy(pred_rec_kernel, true_labels)
  print(i)
}

library(ggplot2)

# Create a data frame with the accuracy values for all methods
accuracy_data <- data.frame(
  h_values = h_values,
  accuracy_hist = accuracy_hist,
  accuracy_tri_kernel = accuracy_tri_kernel,
  accuracy_rec_kernel = accuracy_rec_kernel
)

# Plotting
ggplot(accuracy_data, aes(x = h_values)) +
  geom_line(aes(y = accuracy_hist, color = "Histogram Method"), linetype = "solid") +
  geom_line(aes(y = accuracy_tri_kernel, color = "Triangular Kernel Method"), linetype = "solid") +
  geom_line(aes(y = accuracy_rec_kernel, color = "Rectangular Kernel Method"), linetype = "solid") +
  labs(x = "Bandwidth (h)", y = "Accuracy", 
       title = paste("Classification Accuracy vs. Bandwidth (h) for eps =",eps)) +
  scale_color_manual(name = "Method", 
                     values = c("Histogram Method" = "blue", 
                                "Triangular Kernel Method" = "green", 
                                "Rectangular Kernel Method" = "red")) +
  theme_bw()

 #checks if kernel is psd
m =1000
kernel_matrix <- matrix(0, nrow = m, ncol = m)

for (i in 1:m) {
  for (j in 1:m) {
    kernel_matrix[i, j] <- triangular_kernel(data$X[i, ], data$X[j, ], h)
  }
}
tail(eigen(kernel_matrix)$values)
Z = rmvnorm(1, sigma = kernel_matrix)
triangular_kernel(c(1,0.01),c(1,0),0.1)


grid_points <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2)
point <- c(2, 3)
result <- find_closest_point(grid_points, point)
print(result)

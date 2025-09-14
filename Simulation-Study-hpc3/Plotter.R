library(ggplot2)
library(patchwork)
# visualizing the regression function

# Generate data points
gamma_1 <- 0.5
gamma_2 <- 1.5
x1 <- seq(0, 1, length.out = 100)
x2 <- seq(0, 1, length.out = 100)
grid <- expand.grid(x1 = x1, x2 = x2)
grid$eta_P <- as.numeric(apply(grid[,1:2], 1, function(x) eta_T(x, C = 1)))
grid$eta_Q1 <- as.numeric(apply(grid[,1:2], 1, function(x) eta_S(x, C = 1, gamma = gamma_1)))
grid$eta_Q2 <- as.numeric(apply(grid[,1:2], 1, function(x) eta_S(x, C = 1, gamma = gamma_2)))

# Define a three-level color gradient
color_gradient <- c("#e7faff", "#56b4d3", "#f9c80e", "#f97306", "#dc143c")  # Light blue, blue, yellow, orange, red

# Create the first plot for eta_P
plot1 <- ggplot(grid, aes(x = x1, y = x2)) +
  geom_tile(aes(fill = eta_P)) +
  geom_contour(aes(z = eta_P), color = "white") +
  scale_fill_gradientn(colors = color_gradient, limits = c(0, 1), name = expression(eta(x))) +
  labs(title = expression(eta[T](x))) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        legend.position = "none")  # Place legend on the right side

# Create the second plot for eta_Q1
plot2 <- ggplot(grid, aes(x = x1, y = x2)) +
  geom_tile(aes(fill = eta_Q1)) +
  geom_contour(aes(z = eta_Q1), color = "white") +
  scale_fill_gradientn(colors = color_gradient, limits = c(0, 1), name = expression(eta(x))) +
  labs(title = expression(eta[S](x) ~ ", " ~ gamma == 0.5)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        legend.position = "none")

# Create the third plot for eta_Q2
plot3 <- ggplot(grid, aes(x = x1, y = x2)) +
  geom_tile(aes(fill = eta_Q2)) +
  geom_contour(aes(z = eta_Q2), color = "white") +
  scale_fill_gradientn(colors = color_gradient, limits = c(0, 1), name = expression(eta(x))) +
  labs(title = expression(eta[S](x) ~ ", " ~ gamma == 1.5)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        legend.position = "right")

# Combine the plots with a single consistent legend
combined_plot <- plot1 + plot2 + plot3 +
  plot_layout(ncol = 3) +
  theme(legend.position = "right")  # Position the combined legend on the right

# Display the combined plot
combined_plot




## Simulation study1


load("Results/sim-study-1.rda")

# Redefine the custom labeller using a more stable approach
custom_labeller <- function(variable) {
  function(values) {
    labels <- sapply(values, function(x) {
      paste("gamma = ", x)
    })
    setNames(labels, values)
  }
}

# Define the ggplot object
ggplot_object <- ggplot(accuarcy_vs_epsilon, aes(x = eps, y = mean_results, color = method_kernel)) +
  geom_point() +
  geom_line() +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +
  facet_wrap(~gamma, labeller = as_labeller(custom_labeller("gamma"))) +  # Using custom labeller
  labs(
    x = expression(epsilon),  # LaTeX-like notation for epsilon
    y = "Accuracy",           # Regular label for Y-axis
    color = "Method"          # Label for the color legend
  ) +
  scale_x_continuous(trans = "log2") +
  theme_minimal() +
  theme(
    strip.text.x = element_text(size = 12, face = "bold"),  # Enhancing facet label appearance
    axis.title.x = element_text(size = 14, face = "bold"),  # Making X-axis title bold and larger
    axis.title.y = element_text(size = 14, face = "bold")   # Making Y-axis title bold and larger
  )

# Print the plot
print(ggplot_object)


#sim-study-2
# Create the plot
load("Results/sim-study-2.rda")
# Define a custom labeller function for numeric values
custom_labeller <- function(variable) {
  function(values) {
    # Create labels directly from numeric values
    labels <- paste("epsilon =", values)
    setNames(labels, values)
  }
}

# Define the ggplot object
ggplot_object <- ggplot(accuarcy_vs_gamma, aes(x = gamma, y = mean_results, color = method_kernel)) +
  geom_point() +
  geom_line() +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +
  facet_wrap(~eps, labeller = as_labeller(custom_labeller("eps"))) +  # Using the custom labeller for numeric values
  labs(
    x = expression(gamma),  # LaTeX-like label for x-axis
    y = "Accuracy",         # Label for y-axis
    color = "Method"        # Label for color legend
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_text(size = 12, face = "bold"),  # Customizing facet label appearance
    axis.title.x = element_text(size = 14, face = "bold"),  # Bold and larger x-axis title
    axis.title.y = element_text(size = 14, face = "bold")   # Bold and larger y-axis title
  )

# Print the plot
print(ggplot_object)


load("Results/sim-study-3.rda")

library(ggplot2)

filtered_df <- accuarcy_vs_m %>%
  filter(eps != 2)

# Assuming your data frame is named 'accuarcy_vs_m'

# Plot setup
ggplot_object <- ggplot(filtered_df, aes(x = m, y = mean_results, color = method_kernel)) +
  geom_point() +  # Add points
  geom_line() +   # Connect points with lines for better visibility of trends
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +  # Error bars
  facet_grid(eps ~ gamma) +  # Facet by eps and gamma values
  labs(
    x = "m",  # x-axis label
    y = "Accuracy",  # y-axis label
    color = "Method",  # Legend title
    title = "Accuracy vs m for Different Methods",  # Plot title
    subtitle = "Faceted by Epsilon (1,8) and Gamma (0.25,1,4) Values"  # Plot subtitle
  ) +
  theme_minimal() +  # Minimal theme
  theme(
    strip.text.x = element_text(size = 12, angle = 0, face = "bold"),  # Customizing facet labels
    strip.text.y = element_text(size = 12, angle = 0, face = "bold"),
    legend.position = "right"  # Positioning the legend
  )

# Print the plot
print(ggplot_object)


## simulation 4 results plots along with sim 1 results

load("Results/sim-study-1.rda")
load("Results/sim-study-4.rda")
head(accuarcy_vs_epsilon)
head(accuarcy_vs_eps_kern_adapt)



# Ensure common columns and correct data merging
common_columns <- intersect(names(accuarcy_vs_epsilon), names(accuarcy_vs_eps_kern_adapt))

df1_common <- accuarcy_vs_epsilon %>%
  dplyr::select(all_of(common_columns))

df2_common <- accuarcy_vs_eps_kern_adapt %>%
  dplyr::select(all_of(common_columns))

# Combine the two data frames
merged_df <- bind_rows(df1_common, df2_common)


merged_acc_vs_eps <- merged_df %>%
  mutate(
    method_kernel = case_when(
      method == "histogram" ~ "DT-HIST",
      method == "kernel" ~ paste0("DTK"),
      method == "adaptive_kernel" ~ paste0("AdaptDTK"),
      TRUE ~ "unknown"
    ),
    # Correct syntax for case_when with multiple conditions
    kernel = case_when(
      method == "histogram" ~ "None",  # Set kernel to None for histogram method
      method == "kernel" ~ kernel,  # Keep kernel as is for kernel method
      method == "adaptive_kernel" ~ kernel,  # Keep kernel as is for adaptive_kernel
      TRUE ~ "unknown"  # Default case
    )
  )

# Correct Color and Shape Palettes
color_palette <- c(
  "DT-HIST" = "red",
  "DTK" = "orange",
  "AdaptDTK" = "purple"
)

shape_palette <- c(
  "None" = 15,
  "gaussian_kernel" = 16,
  "triangular_kernel" = 17
)

# Define the ggplot object with unique colors and symbols
ggplot_object <- ggplot(merged_acc_vs_eps, aes(x = eps, y = mean_results, color = method_kernel, shape = kernel, linetype = method_kernel)) +
  geom_point(size = 2) +  # Adjusted point size
  geom_line() +  # Line to connect the points
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +  # Add error bars for CI
  facet_wrap(~gamma, labeller = label_both) +  # Simple labeller with default behavior
  scale_color_manual(values = color_palette, name = "Method") +  # Apply the color palette
  scale_linetype_manual(values = c(1, 6, 3), name = "Method") +
  scale_shape_manual(values = shape_palette, name = "Kernel") +  # Apply the shape palette
  scale_x_continuous(trans = "log2") +
  labs(
    x = expression(epsilon),  # LaTex-like notation for epsilon
    y = "Accuracy"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_text(size = 12, face = "bold"),  # Enhance facet label appearance
    axis.title.x = element_text(size = 14, face = "bold"),  # Make X-axis title bold
    axis.title.y = element_text(size = 14, face = "bold")   # Make Y-axis title bold
  )

# Display the plot
print(ggplot_object)



# Simulation Study 5 effect of source data across eps and gamma
load("Results/sim-study-5.rda")
head(accuarcy_vs_epsilon_TL)

accuarcy_vs_epsilon_TL <- accuarcy_vs_epsilon_TL %>%
  mutate(
    method = case_when(
      method == "FTK" ~ paste0("DTK"),
      method == "targetFTK" ~ paste0("targetDTK"),
      TRUE ~ "unknown"
    )
  )


library(ggplot2)


color_palette <- c(
  "DTK" = "orange",
  "targetDTK" = "#56b4d3"
)

# Create a ggplot
ggplot(accuarcy_vs_epsilon_TL, aes(x = eps, y = mean_results, color = method, shape = kernel, linetype = method)) +
  geom_point(size = 2) +  # Larger point size for better visibility
  geom_line() +  # Add lines to connect the points
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +  # Add error bars for CI
  scale_color_manual(values = color_palette, name = "Method") +  # Apply the color palette
  scale_linetype_manual(values = c(1, 4), name = "Method") +
  scale_x_continuous(trans = "log2") +
  facet_wrap(~ gamma, labeller = label_both) +  # Facet by gamma
  labs(
    x = expression(epsilon),
    y = "Accuracy",
    color = "Method",
    shape = "Kernel"
  ) +  # Add labels and legend
  theme_minimal() +  # Use a clean theme
  theme(
    strip.text.x = element_text(size = 12, face = "bold"),  # Enhance facet label appearance
    axis.title.x = element_text(size = 14, face = "bold"),  # Make X-axis title bold
    axis.title.y = element_text(size = 14, face = "bold")   # Make Y-axis title bold
  )


#Simulation study 6 along with 3

load("Results/sim-study-3.rda")
load("Results/sim-study-6.rda")

common_columns <- intersect(names(accuarcy_vs_m), names(accuarcy_vs_eps_kern_adapt))

df1_common <- accuarcy_vs_m %>%
  select(all_of(common_columns))

df2_common <- accuarcy_vs_eps_kern_adapt %>%
  select(all_of(common_columns))

# Combine the two data frames
merged_df <- bind_rows(df1_common, df2_common)


merged_acc_vs_m <- merged_df %>%
  mutate(
    method_kernel = case_when(
      method == "histogram" ~ "DT-HIST",
      method == "kernel" ~ paste0("DTK"),
      method == "adaptive_kernel" ~ paste0("AdaptDTK"),
      TRUE ~ "unknown"
    ),
    # Correct syntax for case_when with multiple conditions
    kernel = case_when(
      method == "histogram" ~ "None",  # Set kernel to None for histogram method
      method == "kernel" ~ kernel,  # Keep kernel as is for kernel method
      method == "adaptive_kernel" ~ kernel,  # Keep kernel as is for adaptive_kernel
      TRUE ~ "unknown"  # Default case
    )
  )


color_palette <- c(
  "DT-HIST" = "red",
  "DTK" = "orange",
  "AdaptDTK" = "purple"
)

shape_palette <- c(
  "None" = 15,
  "gaussian_kernel" = 16,
  "triangular_kernel" = 17
)

# Define the ggplot object with unique colors and symbols
ggplot_object <- ggplot(merged_acc_vs_m, aes(x = m, y = mean_results, color = method_kernel, shape = kernel, linetype = method_kernel)) +
  geom_point(size = 2) +  # Adjusted point size
  geom_line() +  # Line to connect the points
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.1) +  # Add error bars for CI
  facet_grid(eps~gamma, labeller = label_both) +  # Simple labeller with default behavior
  scale_color_manual(values = color_palette, name = "Method") +  # Apply the color palette
  scale_linetype_manual(values = c(1, 6, 3), name = "Method") +
  scale_shape_manual(values = shape_palette, name = "Kernel") +  # Apply the shape palette
  labs(
    x = expression(m),  # LaTex-like notation for epsilon
    y = "Accuracy"
  ) +
  theme_minimal() +
  theme(
    strip.text.x = element_text(size = 12, face = "bold"),  # Enhance facet label appearance
    strip.text.y = element_text(size = 12, face = "bold"),
    axis.title.x = element_text(size = 14, face = "bold"),  # Make X-axis title bold
    axis.title.y = element_text(size = 14, face = "bold")   # Make Y-axis title bold
  )

# Display the plot
print(ggplot_object)


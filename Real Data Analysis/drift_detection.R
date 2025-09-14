
library(dplyr)
library(ggplot2)
library(tidyr)
library(Metrics)
#require(mvmesh)

source('method-functions-fastcov.R')

clev_data <- read.csv('heart+disease/processed.cleveland.data', header = F)
head(clev_data)

swiss_data <- read.csv('heart+disease/processed.switzerland.data', header = F)
head(swiss_data)

hung_data <- read.csv('heart+disease/processed.hungarian.data', header = F)
head(hung_data)

va_data <- read.csv('heart+disease/processed.va.data', header = F)
head(va_data)



# Adding a source column to each data frame
clev_data <- clev_data %>% mutate(source = "Cleveland")
swiss_data <- swiss_data %>% mutate(source = "Switzerland")
hung_data <- hung_data %>% mutate(source = "Hungary")
va_data <- va_data %>% mutate(source = "Long Beach")

# Combine the data frames
combined_data <- rbind(clev_data, swiss_data, hung_data, va_data)

# View the first few rows of the combined data frame
head(combined_data)

# Column names for the data
column_names <- c("age", "sex", "cp", "trestbps", "chol", "fbs", "restecg",
                  "thalach", "exang", "oldpeak", "slope", "ca", "thal", "disease", "source")

# Assign these names to the combined_data frame
colnames(combined_data) <- column_names
# Assuming combined_data is your data frame and 'disease' is the column
combined_data$disease <- ifelse(combined_data$disease > 1, 1, combined_data$disease)

head(combined_data)



combined_data <- combined_data %>%
  mutate(across(where(is.character), ~na_if(., "?")))

# For the 'chol' column and any other specific cases where "0" is considered a missing value:
combined_data$chol <- as.numeric(na_if(combined_data$chol, "0"))

str(combined_data)


# Assuming combined_data is your DataFrame
# Convert all columns to numeric except 'source'
combined_data <- combined_data %>%
  mutate(across(-source, ~as.numeric(as.character(.))))

# Check the structure
str(combined_data)

# View summary statistics
summary(combined_data)

varset <- seq(1:15)[-c(5,6,11,12,13)]

new_data <- (combined_data[,varset])

new_data0 <- data.frame(new_data$age,
                        new_data$sex,
                        #new_data$cp,#+0.2*runif(length(new_data$cp)),
                        rowMeans(diag(4)[new_data$cp,1:2]), 
                        #new_data$cp,
                        new_data$exang,
                        new_data$thalach,
                        new_data$oldpeak,
                        new_data$trestbps,
                        #new_data$restecg,
                        #(diag(3)[new_data$restecg+1,2]),
                        new_data$disease,
                        new_data$source)

colnames(new_data0) <- c("age",
                         "sex",
                         "cp",
                         #"cp1", "cp2", "cp3", "cp4",
                         "exang",
                         "thalach",
                         "oldpeak",
                         "trestbps",
                         #"restecg",
                         #"recg0", "recg1", "recg2", 
                         "disease", "source")

npreds <- ncol(new_data0)-2

new_data1 <- na.omit(new_data0)

servers <- c("Cleveland", "Hungary", "Switzerland", "Long Beach")



server_wise_accuracy <- function(target_idx){

new_data1[,1:npreds] <- scaler(new_data1[,1:npreds])


target_data <- new_data1%>%filter(source == servers[target_idx])

sources <- servers[-target_idx]


trainrows <- sample(seq(1:nrow(target_data)), 100)

train_targetX <- data.matrix(target_data[trainrows, seq(1:npreds)])
train_targetY <- data.matrix(target_data[trainrows,]$disease)

dimnames(train_targetX) <- NULL
dimnames(train_targetY) <- NULL

train_target <- list( X = train_targetX, Y = twoclass(train_targetY))

source1_data <- new_data1%>%filter(new_data1$source == sources[1])

train_source1X <- data.matrix(source1_data[, seq(1:npreds)])
train_source1Y <- data.matrix(source1_data$disease)
dimnames(train_source1X) <- NULL
dimnames(train_source1Y) <- NULL

source2_data <- new_data1%>%filter(new_data1$source == sources[2])
train_source2X <- data.matrix(source2_data[, seq(1:npreds)])

train_source2Y <- data.matrix(source2_data$disease)
dimnames(train_source2X) <- NULL
dimnames(train_source2Y) <- NULL

source3_data <- new_data1%>%filter(new_data1$source == sources[3])
train_source3X <- data.matrix(source3_data[, seq(1:npreds)])

train_source3Y <- data.matrix(source3_data$disease)
dimnames(train_source3X) <- NULL
dimnames(train_source3Y) <- NULL

train_source <- list( list( X = train_source1X, Y = twoclass(train_source1Y)),
                      list( X = train_source2X, Y = twoclass(train_source2Y)),
                      list( X = train_source3X, Y = twoclass(train_source3Y)))

# Generate test data

#target
testX <- data.matrix(target_data[-trainrows, seq(1:npreds)])
testY <- data.matrix(target_data[-trainrows,]$disease)

dimnames(testX) <- NULL
dimnames(testY) <- NULL

test <- list( X = testX, Y = twoclass(testY))

samp_sizes <- c(nrow(train_targetX), nrow(train_source1X), nrow(train_source2X), nrow(train_source3X))

samp_props <- samp_sizes/sum(samp_sizes)

kernel_f = triangular_kernel

eps1 = 1000
pred_ada_tar <- p_kern_adapt(test , train_target = train_target, train_source = train_source, kernel_f = kernel_f, target_only = T, eps = eps1)
target_acc = accuracy(testY, pred_ada_tar[[2]])

#source 1
testX <- data.matrix(source1_data[, seq(1:npreds)])
testY <- data.matrix(source1_data[,]$disease)

dimnames(testX) <- NULL
dimnames(testY) <- NULL

test <- list( X = testX, Y = twoclass(testY))

pred_ada_source1 <- p_kern_adapt(test , train_target = train_target, train_source = train_source, kernel_f = kernel_f, target_only = T, eps = eps1)
source1_acc = accuracy(testY, pred_ada_source1[[2]]) 

# source 2

testX <- data.matrix(source2_data[, seq(1:npreds)])
testY <- data.matrix(source2_data[,]$disease)

dimnames(testX) <- NULL
dimnames(testY) <- NULL

test <- list( X = scaler(testX), Y = twoclass(testY))

pred_ada_source2 <- p_kern_adapt(test , train_target = train_target, train_source = train_source, kernel_f = kernel_f, target_only = T, eps = eps1)
source2_acc = accuracy(testY, pred_ada_source2[[2]]) 

# source 3

testX <- data.matrix(source3_data[, seq(1:npreds)])
testY <- data.matrix(source3_data[,]$disease)

dimnames(testX) <- NULL
dimnames(testY) <- NULL

test <- list( X = testX, Y = twoclass(testY))

pred_ada_source3 <- p_kern_adapt(test , train_target = train_target, train_source = train_source, kernel_f = kernel_f, target_only = T, eps = eps1)
source3_acc = accuracy(testY, pred_ada_source3[[2]]) 
acc = c(target_acc,
        source1_acc,
        source2_acc,
        source3_acc)
return(acc)
}

# Load necessary library
library(dplyr)

num_rep = 200

# Initialize an empty data frame to store the results
results_df <- data.frame(train = character(), test = character(), avg_accuracy = numeric(), stringsAsFactors = FALSE)

# Loop through server IDs from 1 to 4
for (server_id in 1:4) {
  # Run the analysis 10 times and average the results
  output <- replicate(num_rep, server_wise_accuracy(server_id), simplify = "matrix")
  avg_acc <- rowMeans(output)
  
  server_order = c(servers[server_id], servers[-server_id])
  # Create entries in the results data frame
  # Loop through all servers as test servers, including the current server as 'train'
  for (test_id in 1:length(servers)) {
    results_df <- rbind(results_df, data.frame(
      train = server_order[1], 
      test = server_order[test_id], 
      avg_accuracy = avg_acc[test_id]
    ))
  }
  print(server_id)
}

# Print the results data frame
print(results_df)

library(ggplot2)

# Modified ggplot code with increased font size and bold text
ggplot(results_df, aes(x = test, y = train, fill = avg_accuracy)) +
  geom_tile(color = "white") +  # Add borders to tiles for better visibility
  geom_text(aes(label = sprintf("%.2f", avg_accuracy)), vjust = 1.5, color = "black", 
            fontface = "bold", size = 5) +  # Add text annotations with bold and larger size
  scale_fill_gradient(low = "lightblue", high = "lightyellow") +  # Use lighter colors
  labs(x = "Test Server", y = "Train Server", fill = "",
       title = "Average Accuracy") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),  # Center and bold title with larger font
    plot.subtitle = element_text(size = 16, face = "bold"),
    plot.caption = element_text(size = 12, face = "bold"),
    axis.title.x = element_text(size = 14, face = "bold"),  # Bold and larger font for x axis title
    axis.title.y = element_text(size = 14, face = "bold"),  # Bold and larger font for y axis title
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12, face = "bold"),  # Bold and larger font for x axis labels
    axis.text.y = element_text(size = 12, face = "bold")  # Bold and larger font for y axis labels
  )  # Adjust text alignment if necessary

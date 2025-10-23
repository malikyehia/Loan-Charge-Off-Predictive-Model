# Load libraries
install.packages("tidyverse")
library(tidyverse)
library(car)
library(caret)
library(pROC)

# Load the CSV file
data <- read.csv("~/Data Preparation.csv", stringsAsFactors = TRUE)

# Inspect structure
str(data)
summary(data)





########Data transformations that I realized we need while model building################
data <- data %>%
  filter(!(home_ownership %in% c("NONE", "OTHER"))) %>%
  droplevels()  # Drop unused factor levels

##Use str(data) to evaluate data types and make sure that variables are properly labeled as categorical or numerical
str(data)

# Convert safely from factor/character to numeric
data$revol_util <- as.numeric(as.character(data$revol_util))

# Make loan_status binary (1 = Charged Off, 0 = Not Charged Off)
data$loan_status_binary <- ifelse(data$loan_status == "Charged Off", 1, 0)
data$loan_status_binary <- as.factor(data$loan_status_binary)






#########TRAIN/TEST SPLIT###################
# Set seed for reproducibility
set.seed(123)

# Create train-test split across ALL records (including "Current")
train_indices <- sample(seq_len(nrow(data)), size = 0.8 * nrow(data))


train_data <- data[train_indices, ]
test_data  <- data[-train_indices, ]
train_data <- subset(train_data, select = -loan_status)
train_data <- subset(train_data, select = -id)

summary(train_data)

train_data$out_prncp <- NULL
train_data$total_pymnt <- NULL
train_data$total_pymnt_inv <- NULL







################COEFFICIENT ANALYSIS##################
#Create model with all variables
full_model <- glm(loan_status_binary ~ ., data = train_data, family = "binomial")
summary(full_model)
vif(full_model)



##########NARROWED DOWN MODEL#########
# Fit logistic regression model
#Experimenting with different models to view coefficient values
model1 <- glm(loan_status_binary ~ inq_last_6mths + int_rate + annual_inc + grade_F + grade_E + grade_D + grade_C + dti, 
             data = train_data, 
             family = binomial)
summary(model1)


# Predict on test data
test_data$predicted_prob <- predict(model1, newdata = test_data, type = "response")
test_data$predicted_class <- ifelse(test_data$predicted_prob > 0.5, 1, 0)


# Evaluate performance
conf_matrix <- table(Predicted = test_data$predicted_class, Actual = test_data$loan_status_binary)
accuracy <- mean(test_data$predicted_class == test_data$loan_status_binary)

print(conf_matrix)
print(paste("Accuracy:", round(accuracy, 4)))



# Create ROC object
roc_obj <- roc(test_data$loan_status_binary, test_data$predicted_prob)

# Print AUC value
auc_value <- auc(roc_obj)
print(paste("AUC:", round(auc_value, 4)))






######UPDATED MODEL + TESTING#######
model2 <- glm(loan_status_binary ~ inq_last_6mths + int_rate + annual_inc + dti, 
              data = train_data, 
              family = binomial)
summary(model2)


##Multicollinearity check
vif(model2)

# Predict on test data
test_data$predicted_prob <- predict(model2, newdata = test_data, type = "response")
test_data$predicted_class <- ifelse(test_data$predicted_prob > 0.5, 1, 0)

# Evaluate performance using confusion matrix
conf_matrix <- table(Predicted = test_data$predicted_class, Actual = test_data$loan_status_binary)
accuracy <- mean(test_data$predicted_class == test_data$loan_status_binary)

print(conf_matrix)
print(paste("Accuracy:", round(accuracy, 4)))



# Create ROC object
roc_obj <- roc(test_data$loan_status_binary, test_data$predicted_prob)

# Print AUC value
auc_value <- auc(roc_obj)
print(paste("AUC:", round(auc_value, 4)))

## Plotting ROC Curve
plot(roc_obj,
     col = "#1c61b6",
     main = "ROC Curve",
     legacy.axes = TRUE)

auc_value <- auc(roc_obj)
legend("bottomright", legend = paste("AUC =", round(auc_value,4)),
       col = "#1c61b6", lwd = 2)





####Finding best cutoff threshold using youden
library(pROC)
roc_obj <- roc(test_data$loan_status_binary, test_data$predicted_prob)
coords(roc_obj, "best", ret = "threshold", best.method = "youden")
test_data$predicted_class_youden <- ifelse(test_data$predicted_prob > 0.06, 1, 0)

# Create new confusion matrix and accuracy testing
conf_matrix_youden <- table(Predicted = test_data$predicted_class_youden,
                            Actual = test_data$loan_status_binary)
print(conf_matrix_youden)



##Assign col and row names from youden matrix
colnames(conf_matrix_youden) <- c("Actual 0", "Actual 1")
rownames(conf_matrix_youden) <- c("Predicted 0", "Predicted 1")
print(conf_matrix_youden)

# Extract values
TN <- conf_matrix_youden[1, 1]
FN <- conf_matrix_youden[1, 2]
FP <- conf_matrix_youden[2, 1]
TP <- conf_matrix_youden[2, 2]

# Calculate metrics
sensitivity <- TP / (TP + FN)  # True Positive Rate / Recall
specificity <- TN / (TN + FP)  # True Negative Rate
# Calculate Precision
precision <- TP / (TP + FP)

# Print results
print(paste("Precision:", round(precision, 4)))
print(paste("Sensitivity (Recall):", round(sensitivity, 4)))
print(paste("Specificity:", round(specificity, 4)))




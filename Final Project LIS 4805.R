# Load necessary libraries
library(caret)
library(randomForest)

# Load the dataset
data(mtcars)

# 1. Divide Training/Test Set
set.seed(123)  # For reproducibility
train_index <- createDataPartition(mtcars$mpg, p = 0.8, list = FALSE)
train_data <- mtcars[train_index, ]
test_data <- mtcars[-train_index, ]

# 2. Feature Selection
# Selected features for training
selected_features <- c("mpg", "cyl", "disp", "hp", "drat", "wt", "qsec", "vs", "am", "gear", "carb")
train_features <- train_data[, selected_features]

# 3. Fitted Models
# Model 1: Baseline Linear Regression
lm_model1 <- lm(mpg ~ ., data = train_features)
summary(lm_model1)

# Model 2: Linear Regression with Interaction Terms
lm_model2 <- lm(mpg ~ . + hp:wt, data = train_features)
summary(lm_model2)

# Model 3: Random Forest Regressor
rf_model <- randomForest(mpg ~ ., data = train_features, ntree = 500)
rf_model

# 4. Ten-fold Cross Validation
lm_cv_results <- train(mpg ~ ., data = train_features, method = "lm", trControl = trainControl(method = "cv", number = 10))
print(lm_cv_results)

# 5. Test-Set Performance
# Predictions on the test set
test_predictions_lm1 <- predict(lm_model1, newdata = test_data)
test_predictions_lm2 <- predict(lm_model2, newdata = test_data)
test_predictions_rf <- predict(rf_model, newdata = test_data)

# Calculate RMSE for each model
rmse_lm1 <- sqrt(mean((test_predictions_lm1 - test_data$mpg)^2))
rmse_lm2 <- sqrt(mean((test_predictions_lm2 - test_data$mpg)^2))
rmse_rf <- sqrt(mean((test_predictions_rf - test_data$mpg)^2))

# Print test-set performance
cat("Test-Set Performance:\n")
cat("Model 1 (Baseline): RMSE =", rmse_lm1, "\n")
cat("Model 2: RMSE =", rmse_lm2, "\n")
cat("Model 3 (Random Forest): RMSE =", rmse_rf, "\n")
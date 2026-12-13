install.packages(c("RKaggle", "glmnet", "rpart", "rpart.plot", "randomForest", "xgboost",
                   "FNN", "class", "e1071", "pROC", "caret", "tidyverse"))

library(RKaggle)
library(glmnet)
library(rpart)
library(rpart.plot)
library(randomForest)
library(xgboost)
library(FNN)
library(class)
library(e1071)
library(pROC)
library(caret)
library(tidyverse)

# Download the medical insurance dataset from Kaggle
insurance <- get_dataset("mirichoi0218/insurance") %>%
  mutate(
    sex = factor(sex),
    smoker = factor(smoker, levels = c("no", "yes")),
    region = factor(region)
  )

# Download the telco churn dataset from Kaggle
telco <- get_dataset("blastchar/telco-customer-churn") %>%
  mutate(
    Churn = factor(Churn, levels = c("No", "Yes")),
    Contract = factor(Contract, levels = c("Month-to-month", "One year", "Two year")),
    SeniorCitizen = factor(SeniorCitizen, levels = c(0, 1), labels = c("No", "Yes")),
    PaperlessBilling = factor(PaperlessBilling, levels = c("No", "Yes"))
  )



#1 — Frame and prepare the data

# Examine the structure of the dataset
glimpse(insurance)

# Obtain descriptive statistics
summary(insurance)

# Count the number of observations
nrow(insurance)

# Check for missing values
colSums(is.na(insurance))

# Distribution of medical charges
ggplot(insurance, aes(x = charges)) +
  geom_histogram(bins = 40) +
  labs(title = "Distribution of Annual Medical Charges", x = "Charges ($)", y = "Number of customers") +
  theme_minimal()

# Charges by smoking status
insurance %>%
  group_by(smoker) %>%
  summarise(customers = n(), mean_charges = mean(charges), median_charges = median(charges))

# Charges by age and smoking status
ggplot(insurance, aes(x = age, y = charges, colour = smoker)) +
  geom_point(alpha = 0.6) +
  labs(title = "Medical Charges by Age and Smoking Status", x = "Age (years)", y = "Charges ($)") +
  theme_minimal()


# Split the data: 80% training, 20% test
set.seed(42)
train_rows <- sample(1:nrow(insurance), 0.8 * nrow(insurance))
train <- insurance[train_rows, ]
test <- insurance[-train_rows, ]

# Check the size of each set
nrow(train)
nrow(test)

# Compare mean charges in each set
mean(train$charges)
mean(test$charges)


# Functions to evaluate predictions on the test set
rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))
r2 <- function(actual, predicted) 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^
                                                                          
#2 — Regression Algorithms

  
  # 1. Linear regression (baseline)
  lm_model <- lm(charges ~ ., data = train)
summary(lm_model)
lm_pred <- predict(lm_model, newdata = test)
rmse(test$charges, lm_pred)
r2(test$charges, lm_pred)

# 2. Lasso regression
x_train <- model.matrix(charges ~ ., data = train)[, -1]
x_test <- model.matrix(charges ~ ., data = test)[, -1]
set.seed(42)
lasso <- cv.glmnet(x = x_train, y = train$charges, alpha = 1)
plot(lasso)
lasso$lambda.min
coef(lasso, s = "lambda.1se")
lasso_pred <- as.numeric(predict(lasso, newx = x_test, s = "lambda.min"))
rmse(test$charges, lasso_pred)
r2(test$charges, lasso_pred)


# 3. Decision tree
tree_model <- rpart(charges ~ ., data = train)
rpart.plot(tree_model)
tree_pred <- predict(tree_model, newdata = test)
rmse(test$charges, tree_pred)
r2(test$charges, tree_pred)


# 4. Random forest
set.seed(42)
rf_model <- randomForest(charges ~ ., data = train, ntree = 500, importance = TRUE)
varImpPlot(rf_model)
rf_pred <- predict(rf_model, newdata = test)
rmse(test$charges, rf_pred)
r2(test$charges, rf_pred)


# 5. Gradient boosting (XGBoost)
set.seed(42)
xgb_model <- xgboost(x = select(train, -charges), y = train$charges,
                     nrounds = 100, max_depth = 3, learning_rate = 0.1)
xgb_pred <- predict(xgb_model, newdata = select(test, -charges))
rmse(test$charges, xgb_pred)
r2(test$charges, xgb_pred)


# 6. k-Nearest Neighbours (predictors scaled using the training data)
x_train_s <- scale(x_train)
x_test_s <- scale(x_test, center = attr(x_train_s, "scaled:center"), scale = attr(x_train_s, "scaled:scale"))
knn_pred <- knn.reg(train = x_train_s, test = x_test_s, y = train$charges, k = 5)$pred
rmse(test$charges, knn_pred)
r2(test$charges, knn_pred)


# Compare the six algorithms
regression_results <- tibble(
  algorithm = c("Linear regression", "Lasso", "Decision tree", "Random forest", "XGBoost", "kNN (k = 5)"),
  test_RMSE = c(rmse(test$charges, lm_pred), rmse(test$charges, lasso_pred), rmse(test$charges, tree_pred),
                rmse(test$charges, rf_pred), rmse(test$charges, xgb_pred), rmse(test$charges, knn_pred)),
  test_R2 = c(r2(test$charges, lm_pred), r2(test$charges, lasso_pred), r2(test$charges, tree_pred),
              r2(test$charges, rf_pred), r2(test$charges, xgb_pred), r2(test$charges, knn_pred))
) %>%
  arrange(test_RMSE)
regression_results

# Predicted against actual charges for the best model
ggplot(tibble(actual = test$charges, predicted = xgb_pred), aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  labs(title = "XGBoost: Predicted vs Actual Charges (Test Set)", x = "Actual charges ($)", y = "Predicted charges ($)") +
  theme_minimal()


#3 — Overfitting and Tuning


# A very deep tree that is allowed to keep splitting
deep_tree <- rpart(charges ~ ., data = train, control = rpart.control(cp = 0, minsplit = 2))

# Compare training and test RMSE for the default and the deep tree
rmse(train$charges, predict(tree_model, newdata = train))
rmse(test$charges, tree_pred)
rmse(train$charges, predict(deep_tree, newdata = train))
rmse(test$charges, predict(deep_tree, newdata = test))

# Compare training and test RMSE for XGBoost with many rounds
set.seed(42)
xgb_long <- xgboost(x = select(train, -charges), y = train$charges,
                    nrounds = 1000, max_depth = 6, learning_rate = 0.3)
rmse(train$charges, predict(xgb_long, newdata = select(train, -charges)))
rmse(test$charges, predict(xgb_long, newdata = select(test, -charges)))


#4 — Classification Algorithms

# Remove customers with missing TotalCharges and keep the Week 5 variables
churn <- telco %>%
  drop_na(TotalCharges) %>%
  select(Churn, tenure, MonthlyCharges, Contract, SeniorCitizen, PaperlessBilling)

# Churn rate
prop.table(table(churn$Churn))

# Split the data: 70% training, 30% test
set.seed(42)
train_rows <- createDataPartition(churn$Churn, p = 0.7, list = FALSE)
train_c <- churn[train_rows, ]
test_c <- churn[-train_rows, ]

# 1. Logistic regression (baseline)
logit <- glm(Churn ~ ., data = train_c, family = "binomial")
logit_prob <- predict(logit, newdata = test_c, type = "response")
logit_pred <- factor(ifelse(logit_prob > 0.5, "Yes", "No"), levels = c("No", "Yes"))
confusionMatrix(logit_pred, test_c$Churn, positive = "Yes")

# 2. k-Nearest Neighbours (predictors converted to numbers and scaled using the training data)
xc_train <- scale(model.matrix(Churn ~ ., data = train_c)[, -1])
xc_test <- scale(model.matrix(Churn ~ ., data = test_c)[, -1],
                 center = attr(xc_train, "scaled:center"), scale = attr(xc_train, "scaled:scale"))
set.seed(42)
knn_c_pred <- knn(train = xc_train, test = xc_test, cl = train_c$Churn, k = 15, prob = TRUE)
confusionMatrix(knn_c_pred, test_c$Churn, positive = "Yes")
knn_c_prob <- ifelse(knn_c_pred == "Yes", attr(knn_c_pred, "prob"), 1 - attr(knn_c_pred, "prob"))

# 3. Decision tree
tree_c <- rpart(Churn ~ ., data = train_c, method = "class")
rpart.plot(tree_c)
tree_c_pred <- predict(tree_c, newdata = test_c, type = "class")
tree_c_prob <- predict(tree_c, newdata = test_c, type = "prob")[, "Yes"]
confusionMatrix(tree_c_pred, test_c$Churn, positive = "Yes")

# 4. Random forest
set.seed(42)
rf_c <- randomForest(Churn ~ ., data = train_c, ntree = 500)
rf_c_pred <- predict(rf_c, newdata = test_c)
rf_c_prob <- predict(rf_c, newdata = test_c, type = "prob")[, "Yes"]
confusionMatrix(rf_c_pred, test_c$Churn, positive = "Yes")

# 5. Support vector machine
svm_c <- svm(Churn ~ ., data = train_c, kernel = "radial", probability = TRUE)
svm_c_pred <- predict(svm_c, newdata = test_c, probability = TRUE)
svm_c_prob <- attr(svm_c_pred, "probabilities")[, "Yes"]
confusionMatrix(svm_c_pred, test_c$Churn, positive = "Yes")

# 6. Gradient boosting (XGBoost)
set.seed(42)
xgb_c <- xgboost(x = select(train_c, -Churn), y = train_c$Churn,
                 nrounds = 100, max_depth = 3, learning_rate = 0.1)
xgb_c_prob <- predict(xgb_c, newdata = select(test_c, -Churn))
xgb_c_pred <- factor(ifelse(xgb_c_prob > 0.5, "Yes", "No"), levels = c("No", "Yes"))
confusionMatrix(xgb_c_pred, test_c$Churn, positive = "Yes")


# Compare the six classifiers
evaluate <- function(pred, prob) {
  cm <- confusionMatrix(pred, test_c$Churn, positive = "Yes")
  c(accuracy = unname(cm$overall["Accuracy"]),
    sensitivity = unname(cm$byClass["Sensitivity"]),
    specificity = unname(cm$byClass["Specificity"]),
    precision = unname(cm$byClass["Precision"]),
    AUC = as.numeric(auc(roc(test_c$Churn, prob, quiet = TRUE))))
}
classification_results <- rbind(
  "Logistic regression" = evaluate(logit_pred, logit_prob),
  "kNN (k = 15)" = evaluate(knn_c_pred, knn_c_prob),
  "Decision tree" = evaluate(tree_c_pred, tree_c_prob),
  "Random forest" = evaluate(rf_c_pred, rf_c_prob),
  "SVM" = evaluate(svm_c_pred, svm_c_prob),
  "XGBoost" = evaluate(xgb_c_pred, xgb_c_prob)
)
round(classification_results, 3)



#5 — Choosing a Threshold and Communicating Findings


# ROC curves for the baseline and XGBoost
roc_logit <- roc(test_c$Churn, logit_prob, quiet = TRUE)
roc_xgb <- roc(test_c$Churn, xgb_c_prob, quiet = TRUE)
plot(roc_logit, print.auc = TRUE)
plot(roc_xgb, add = TRUE, col = "red", print.auc = TRUE, print.auc.y = 0.4)


# Thresholds to compare
thresholds <- seq(0.10, 0.90, by = 0.05)

# Total cost of errors for each threshold (missed churner = $500, unnecessary offer = $100)
cost_table <- tibble(threshold = thresholds) %>%
  rowwise() %>%
  mutate(
    false_negatives = sum(xgb_c_prob <= threshold & test_c$Churn == "Yes"),
    false_positives = sum(xgb_c_prob > threshold & test_c$Churn == "No"),
    total_cost = false_negatives * 500 + false_positives * 100
  ) %>%
  ungroup()
cost_table

# Threshold with the lowest total cost
cost_table %>% slice_min(total_cost)

# Confusion matrix at the lowest-cost threshold
best_threshold <- cost_table %>% slice_min(total_cost) %>% pull(threshold) %>% first()
xgb_c_best <- factor(ifelse(xgb_c_prob > best_threshold, "Yes", "No"), levels = c("No", "Yes"))
confusionMatrix(xgb_c_best, test_c$Churn, positive = "Yes")

# Tune the number of boosting rounds with 5-fold cross-validation
set.seed(42)
xgb_cv <- xgb.cv(
  params = xgb.params(objective = "reg:squarederror", max_depth = 3, learning_rate = 0.1),
  data = xgb.DMatrix(x_train, label = train$charges),
  nrounds = 500, nfold = 5, early_stopping_rounds = 20, verbose = FALSE
)
xgb_cv$early_stop$best_iteration

# Refit with the chosen number of rounds and evaluate once on the test set
set.seed(42)
xgb_tuned <- xgboost(x = select(train, -charges), y = train$charges,
                     nrounds = xgb_cv$early_stop$best_iteration, max_depth = 3, learning_rate = 0.1)
xgb_tuned_pred <- predict(xgb_tuned, newdata = select(test, -charges))
rmse(test$charges, xgb_tuned_pred)
r2(test$charges, xgb_tuned_pred)

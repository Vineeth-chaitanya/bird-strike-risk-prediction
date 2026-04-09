# Lets model an XGBoost and compare these results to that of Logistic Regression

rm(list = ls())



# load libraries ----------------------------------------------------------

library(tidyverse)
library(here)
library(xgboost)
library(pROC)
library(caret)

# load the data -----------------------------------------------------------

denver_data <- read_csv(here("data", "processed_data", "DEN_daily_data.csv"))
View(denver_data)

# lets convert the dow & season to factor
denver_data$dow <- as.factor(denver_data$dow)
denver_data$season <- as.factor(denver_data$season)


# lets create the target variable
denver_data$strike_occured <- as.integer(denver_data$strikes >= 1)

# lets split the data by Time
train <- denver_data %>% 
  filter(date > "2008-01-01" & date < "2020-01-01")
test <- denver_data %>% 
  filter(date >= "2020-01-01")

# lets create the model
train_matrix <- model.matrix(strike_occured ~ . -date - strikes - 1, data = train)
test_matrix <- model.matrix(strike_occured~ . -date - strikes - 1, data = test)

dtrain <- xgb.DMatrix(data = train_matrix, label = train$strike_occured)
dtest <- xgb.DMatrix(data = test_matrix, label = test$strike_occured)


# Model Training ----------------------------------------------------------

xgb_model <- xgboost(
  x = train_matrix,
  y = as.factor(train$strike_occured),
  nrounds = 100,
  objective = "binary:logistic",
  eval_metric = "auc",
  max_depth = 4,
  learning_rate = 0.1
)

xgb_probs <- predict(xgb_model, test_matrix)  

# lets initialize the threshold
xgb_preds <- ifelse(xgb_probs > 0.5, 1, 0)

# confusion matrix
table(Predicted = xgb_preds, Actual = test$strike_occured)

# Accuracy
mean(xgb_preds == test$strike_occured)

# AUC
roc_obj <- roc(test$strike_occured, xgb_probs)
auc(roc_obj)

plot(roc_obj, col = "blue")

confusionMatrix(
  factor(xgb_preds),
  factor(test$strike_occured),
  positive = "1"
)

# This model performed better than the baseline logistic Regression
# It performed decent with sensitivity: 0.7417 (74% of strike days are correctly classified)
# specificity: 0.6378 (63% of non strikes days are correctly classified)
# AUC: 0.7706
# confusion matrix:
#---------------------
#             Actual
#Predicted    0     1
#         0   391   219
#         1   222   629
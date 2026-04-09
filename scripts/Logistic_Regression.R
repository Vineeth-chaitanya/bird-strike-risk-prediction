# Lets work with the logistic Regression, and try to predict the class of strike occurrence 
# and interpret the results

rm(list = ls())


# Load Req libraries ------------------------------------------------------

library(tidyverse)
library(here)
library(pROC)


# Load the data -----------------------------------------------------------

df <- read_csv(here("data", "processed_data", "DEN_daily_data.csv"))

# lets fix the dow and season
df$dow <- factor(df$dow, ordered = FALSE)
df$season <- factor(df$season, ordered = FALSE)

view(df)

# lets create the class label 
df$strike_occured <- as.integer(df$strikes >= 1)


# Logistic Regression -----------------------------------------------------

lr_model <- glm(
  strike_occured ~ temp_avg + snow + high_winds + rain + wind_gust5 +
    lag1 + lag7 + lag30,
  data = df,
  family = "binomial"
)

summary(lr_model) # snow is not significantly affecting the strikes.


# lets interpret the results using the odds-ratio
exp(coef(lr_model))


# 2-Logistic Regression ---------------------------------------------------

# lets remove the snow, high_winds

lr_model_2 <- glm(
  strike_occured ~ temp_avg + rain + wind_gust5 + lag1 + lag7 + lag30 +
  thunder + snow_event + season + precip,
  data = df,
  family = "binomial"
)

summary(lr_model_2)

df$prob_of_strike <- predict(lr_model_2, type = "response")

# Area under the curve
roc(df$strike_occured, df$prob_of_strike)


# Lets Test the Model on Unseen Data --------------------------------------

set.seed(123)

# lets split into 70, 30
train_index <- sample(seq_len(nrow(df)), size = 0.7 * nrow(df))

train_data <- df[train_index, ]
test_data <- df[-train_index, ]


# lets train the model using training data
f_model <- glm(
  strike_occured ~ temp_avg + rain + wind_gust5 + lag1 + lag7 + lag30 +
    thunder + snow_event + season + precip,
  data = train_data,
  family = "binomial"  
)


# lets predict using this model on test data
probabilities <- predict(f_model, newdata = test_data, type = "response")

# lets convert these into classes (0 / 1)
predictions <- ifelse(probabilities > 0.423, 1, 0) 


# Model Evaluation --------------------------------------------------------

# confusion Matrix
table(Predicted = predictions, Actual = test_data$strike_occured)

# Accuracy
mean(predictions == test_data$strike_occured)

# area under the curve
roc_obj <- roc(test_data$strike_occured, probabilities)
auc(roc_obj)


# Model Evaluation(f_model) -----------------------------------------------

# It performed decent with sensitivity: 0.62 (62% of strike days are correctly classified)
# specificity: 0.75 (75% of non strikes days are correctly classified)
# AUC: 0.7487
# confusion matrix:
#---------------------
#             Actual
#Predicted    0     1
#         0   1324  533
#         1   423   872
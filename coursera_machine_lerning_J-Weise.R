
#' ---
#' title: "Practical Machine Learning Course Project"
#' author: "J. Weise"
#' date: "November 2025"
#' ---
  
# load library
library(caret)
library(randomForest)
library(dplyr)


pml_testing <- read.csv("C:\\Users\\juw\\Downloads\\pml-testing.csv")
pml_training  <- read.csv("C:\\Users\\juw\\Downloads\\pml-training.csv")

train_raw <- pml_training
test_raw  <- pml_testing

noNA_train <- colSums(is.na(train_raw)) == 0
noNA_test  <- colSums(is.na(test_raw))  == 0

# nur Spalten behalten, die in train UND test komplett ohne NA sind
good_cols <- noNA_train & noNA_test

train <- train_raw[, good_cols]
test  <- test_raw[,  good_cols]

# Remove non-predictive columns (IDs, timestamps)
train <- train %>% select(-c(X, user_name, raw_timestamp_part_1, 
                             raw_timestamp_part_2, cvtd_timestamp,
                             new_window, num_window)
)

test  <- test %>% select(-c(X, user_name, raw_timestamp_part_1, 
                            raw_timestamp_part_2, cvtd_timestamp,
                            new_window, num_window)
)

# Make classe a factor
train$classe <- as.factor(train$classe)

# choose my favorite number
set.seed(420)

rf_model <- randomForest(
  classe ~ .,
  data = train,
  importance = TRUE,
  ntree = 500
)

rf_model


# predict new cases

final_predictions <- predict(rf_model, newdata = test)
final_predictions


# Predictive benchmark of logistic regression vs random forest scores on 
# same metrics and raw variables
# Prediction only against Tier 2 data
# NEED: tier2_data.rds,  Train_Test_Split_IDs.csv, AND RF_Test_Predictions.csv

library(dplyr)
library(tidyr)
library(splines)
library(pROC)
library(PRROC)
library(ggplot2)

out_dir <- "output_log_reg"
dir.create(out_dir, showWarnings = FALSE)

# set up specifications for hyperparameter tuning
data_file  <- "tier2_data.rds"
split_file <- "Train_Test_Split_IDs.csv"
rf_pred_file <- "RF_Test_Predictions.csv"   # columns: row_id, Set1, Set2, Set3
B <- 500


# 1. F1: load data and the shared split
tier2_data <- readRDS(data_file)
tier2_data$FMD <- factor(as.character(tier2_data$FMD), levels = c("0", "1"))

# use SAME IDs as the RF model, already 80/20
split_ids <- read.csv(split_file)
stopifnot(nrow(split_ids) == nrow(tier2_data),
          all(split_ids$row_id == seq_len(nrow(tier2_data))))   # row_id = row position

train <- tier2_data[split_ids$split == "train", ]
test  <- tier2_data[split_ids$split == "test", ]
test_ids <- which(split_ids$split == "test")


# Sanity checks:
# 1. compare training and testing numbers are equal to RF 
# 2. Ensure tier2_data object contains main predictors and age 
cat("Train n:", nrow(train), "| Test n:", nrow(test), "\n")           
# 149,340 / 37,336 - confirmed for both
cat("Test FMD cases:", sum(test$FMD == "1"),
    "| test prevalence:", round(mean(test$FMD == "1"), 3), "\n")      
# about 0.137 - confirmed for both 
stopifnot(!anyNA(tier2_data[, c("FMD", "sleep", "age")]))



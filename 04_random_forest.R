library(ranger)
library(dplyr)
library(rsample)
library(pROC)
library(PRROC)

# Define hyperparameter grids
grid_set1 <- expand.grid(
  mtry = 1,
  min.node.size = c(5, 10, 20)
)

grid_set2 <- expand.grid(
  mtry = c(2, 3, 5),
  min.node.size = c(5, 10, 20)
)

grid_set3 <- expand.grid(
  mtry = c(2, 3, 6),
  min.node.size = c(5, 10, 20)
)

grid_set1
grid_set2
grid_set3

nrow(grid_set1)
nrow(grid_set2)
nrow(grid_set3)

# Random forest cross-validation function

tune_rf <- function(predictors, grid, folds) {

  results <- vector("list", nrow(grid) * nrow(folds))
  k <- 1

  for (i in seq_len(nrow(grid))) {

    for (j in seq_len(nrow(folds))) {

      # Training and validation data
      fold_train <- analysis(folds$splits[[j]])
      fold_valid <- assessment(folds$splits[[j]])

      # Fit random forest
      rf_model <- ranger(
        formula = reformulate(predictors, response = "FMD"),
        data = fold_train,
        probability = TRUE,
        num.trees = 100,
        mtry = grid$mtry[i],
        min.node.size = grid$min.node.size[i],
        num.threads = 2,
        seed = 625
      )

      # Predict FMD probability
      pred <- predict(
        rf_model,
        data = fold_valid
      )$predictions[, "1"]

      # Calculate AUROC
      auc_value <- as.numeric(
        pROC::auc(
          pROC::roc(
            fold_valid$FMD,
            pred,
            levels = c("0", "1"),
            direction = "<",
            quiet = TRUE
          )
        )
      )

      # Calculate AUPRC
      auprc_value <- PRROC::pr.curve(
        scores.class0 = pred[fold_valid$FMD == "1"],
        scores.class1 = pred[fold_valid$FMD == "0"],
        curve = FALSE
      )$auc.integral

      # Store results
      results[[k]] <- data.frame(
        mtry = grid$mtry[i],
        min.node.size = grid$min.node.size[i],
        fold = j,
        AUROC = auc_value,
        AUPRC = auprc_value
      )

      # Display progress
      cat("Completed", k, "of",
          nrow(grid) * nrow(folds), "\n")

      k <- k + 1
    }
  }

  bind_rows(results)
}

# Hyperparameter tuning: Set 1
time_set1 <- system.time(
  tuning_set1 <- tune_rf(
    predictors = predictors_set1,
    grid = grid_set1,
    folds = cv_folds
  )
)

time_set1
tuning_set1

# Save Set 1 tuning results
write.csv(
  tuning_set1,
  "RF_Tuning_Set1.csv",
  row.names = FALSE
)

# Summarize Set 1 cross-validation results
summary_set1 <- tuning_set1 %>%
  group_by(mtry, min.node.size) %>%
  summarise(
    mean_AUROC = mean(AUROC),
    sd_AUROC = sd(AUROC),
    mean_AUPRC = mean(AUPRC),
    sd_AUPRC = sd(AUPRC),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_AUROC))

summary_set1

# Select best hyperparameters for Set 1
best_set1 <- summary_set1 %>%
  slice_head(n = 1)

best_set1

# Save Set 1 summary results
write.csv(
  summary_set1,
  "RF_Tuning_Summary_Set1.csv",
  row.names = FALSE
)

# Hyperparameter tuning: Set 2
time_set2 <- system.time(
  tuning_set2 <- tune_rf(
    predictors = predictors_set2,
    grid = grid_set2,
    folds = cv_folds
  )
)

time_set2
tuning_set2

# Save Set 2 tuning results
write.csv(
  tuning_set2,
  "RF_Tuning_Set2.csv",
  row.names = FALSE
)

# Save Set 2 tuning results
write.csv(
  tuning_set2,
  "RF_Tuning_Set2.csv",
  row.names = FALSE
)

# Summarize Set 2 cross-validation results
summary_set2 <- tuning_set2 %>%
  group_by(mtry, min.node.size) %>%
  summarise(
    mean_AUROC = mean(AUROC),
    sd_AUROC = sd(AUROC),
    mean_AUPRC = mean(AUPRC),
    sd_AUPRC = sd(AUPRC),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_AUROC))

summary_set2

# Select best hyperparameters for Set 2

best_set2 <- summary_set2 %>%
  slice_head(n = 1)

best_set2

# Save Set 2 summary
write.csv(
  summary_set2,
  "RF_Tuning_Summary_Set2.csv",
  row.names = FALSE
)

# Hyperparameter tuning: Set 3
time_set3 <- system.time(
  tuning_set3 <- tune_rf(
    predictors = predictors_set3,
    grid = grid_set3,
    folds = cv_folds
  )
)

time_set3
tuning_set3

# Save Set 3 tuning results
write.csv(
  tuning_set3,
  "RF_Tuning_Set3.csv",
  row.names = FALSE
)

# Summarize Set 3 cross-validation results
summary_set3 <- tuning_set3 %>%
  group_by(mtry, min.node.size) %>%
  summarise(
    mean_AUROC = mean(AUROC),
    sd_AUROC = sd(AUROC),
    mean_AUPRC = mean(AUPRC),
    sd_AUPRC = sd(AUPRC),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_AUROC))

summary_set3

# Select best hyperparameters for Set 3
best_set3 <- summary_set3 %>%
  slice_head(n = 1)

best_set3

# Save Set 3 summary results
write.csv(
  summary_set3,
  "RF_Tuning_Summary_Set3.csv",
  row.names = FALSE
)

# Combine best hyperparameters
best_rf_parameters <- bind_rows(
  Set1 = best_set1,
  Set2 = best_set2,
  Set3 = best_set3,
  .id = "Predictor_Set"
)

best_rf_parameters

write.csv(
  best_rf_parameters,
  "RF_Best_Parameters.csv",
  row.names = FALSE
)

# Final random forest training function
fit_final_rf <- function(predictors, best_params) {

  ranger(
    formula = reformulate(predictors, response = "FMD"),
    data = train_data,
    probability = TRUE,
    num.trees = 500,
    mtry = best_params$mtry,
    min.node.size = best_params$min.node.size,
    num.threads = 2,
    seed = 625
  )
}

# Train final random forest: Set 1
final_time_set1 <- system.time(
  final_rf_set1 <- fit_final_rf(
    predictors_set1,
    best_set1
  )
)

final_time_set1
final_rf_set1

# Save final random forest: Set 1
saveRDS(
  final_rf_set1,
  "RF_Final_Set1.rds"
)

# Train final random forest: Set 2
final_time_set2 <- system.time(
  final_rf_set2 <- fit_final_rf(
    predictors_set2,
    best_set2
  )
)

final_time_set2
final_rf_set2

# Save final random forest: Set 2
saveRDS(
  final_rf_set2,
  "RF_Final_Set2.rds"
)

# Train final random forest: Set 3
final_time_set3 <- system.time(
  final_rf_set3 <- fit_final_rf(
    predictors_set3,
    best_set3
  )
)

final_time_set3
final_rf_set3

# Save final random forest: Set 3
saveRDS(
  final_rf_set3,
  "RF_Final_Set3.rds"
)

# Predict FMD probabilities on the testing set
pred_set1 <- predict(
  final_rf_set1,
  data = test_data
)$predictions[, "1"]

pred_set2 <- predict(
  final_rf_set2,
  data = test_data
)$predictions[, "1"]

pred_set3 <- predict(
  final_rf_set3,
  data = test_data
)$predictions[, "1"]

# Check predicted probabilities
length(pred_set1)
length(pred_set2)
length(pred_set3)

summary(pred_set1)
summary(pred_set2)
summary(pred_set3)

# Random forest evaluation function
evaluate_rf <- function(actual, pred) {

  auc_value <- as.numeric(
    pROC::auc(
      pROC::roc(
        actual,
        pred,
        levels = c("0", "1"),
        direction = "<",
        quiet = TRUE
      )
    )
  )

  auprc_value <- PRROC::pr.curve(
    scores.class0 = pred[actual == "1"],
    scores.class1 = pred[actual == "0"],
    curve = FALSE
  )$auc.integral

  data.frame(
    AUROC = auc_value,
    AUPRC = auprc_value
  )
}

# Evaluate final random forest models
rf_results <- bind_rows(
  Set1 = evaluate_rf(test_data$FMD, pred_set1),
  Set2 = evaluate_rf(test_data$FMD, pred_set2),
  Set3 = evaluate_rf(test_data$FMD, pred_set3),
  .id = "Predictor_Set"
)

rf_results

# Save final random forest evaluation results
write.csv(
  rf_results,
  "RF_Final_Results.csv",
  row.names = FALSE
)

# Combine CV and testing results
rf_performance <- best_rf_parameters %>%
  left_join(
    rf_results,
    by = "Predictor_Set"
  ) %>%
  rename(
    CV_AUROC = mean_AUROC,
    CV_AUPRC = mean_AUPRC,
    Test_AUROC = AUROC,
    Test_AUPRC = AUPRC
  )

rf_performance

write.csv(
  rf_performance,
  "RF_Performance_Comparison.csv",
  row.names = FALSE
)

# Export test set predicted probabilities

test_row_ids <- setdiff(
  seq_len(nrow(tier2_data)),
  data_split$in_id
)

# Verify row alignment
stopifnot(
  isTRUE(all.equal(
    tier2_data[test_row_ids, , drop = FALSE],
    test_data,
    check.attributes = FALSE
  ))
)

# Combine predicted probabilities
rf_test_predictions <- data.frame(
  row_id = test_row_ids,
  Set1_prob = pred_set1,
  Set2_prob = pred_set2,
  Set3_prob = pred_set3
)

# Check results
head(rf_test_predictions)
dim(rf_test_predictions)

# Export CSV
write.csv(
  rf_test_predictions,
  "RF_Test_Predictions.csv",
  row.names = FALSE
)

file.exists("RF_Test_Predictions.csv")

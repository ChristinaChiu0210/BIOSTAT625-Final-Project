library(dplyr)
library(rsample)

# Load analytical dataset
tier2_data <- readRDS("tier2_data.rds")

# Check analytical sample
dim(tier2_data)
table(tier2_data$FMD)

# Training and testing split
set.seed(625)

tier2_data <- tier2_data %>%
  mutate(FMD = factor(FMD, levels = c(0, 1)))

data_split <- initial_split(
  tier2_data,
  prop = 0.8,
  strata = FMD
)

train_data <- training(data_split)
test_data <- testing(data_split)

dim(train_data)
dim(test_data)

prop.table(table(tier2_data$FMD))
prop.table(table(train_data$FMD))
prop.table(table(test_data$FMD))

length(intersect(
  data_split$in_id,
  setdiff(seq_len(nrow(tier2_data)), data_split$in_id)
))

# Define predictor sets
predictors_set1 <- c(
  "sleep"
)

predictors_set2 <- c(
  predictors_set1,
  "age", "sex", "race",
  "income", "education", "employment",
  "food_insecurity",
  "bill_insecurity",
  "transportation_barrier"
)

predictors_set3 <- c(
  predictors_set2,
  "social_isolation",
  "emotional_support"
)

length(predictors_set1)
length(predictors_set2)
length(predictors_set3)

# Create stratified cross-validation folds
set.seed(625)

cv_folds <- vfold_cv(
  train_data,
  v = 5,
  strata = FMD
)
cv_folds

# Export training and testing row indices
split_ids <- data.frame(
  row_id = seq_len(nrow(tier2_data)),
  split = "test"
)

split_ids$split[data_split$in_id] <- "train"

# Save split assignments
write.csv(
  split_ids,
  "Train_Test_Split_IDs.csv",
  row.names = FALSE
)

# ============================================================
# Weighted Model Evaluation
# ============================================================
evaluate_weighted <- function(pred, y, weights) {

  stopifnot(
    length(pred) == length(y),
    length(y) == length(weights),
    all(is.finite(pred)),
    all(y %in% c(0, 1)),
    all(is.finite(weights) & weights > 0)
  )

  weighted_roc <- roc.curve(
    scores.class0 = pred[y == 1],
    scores.class1 = pred[y == 0],
    weights.class0 = weights[y == 1],
    weights.class1 = weights[y == 0],
    curve = FALSE
  )

  weighted_pr <- pr.curve(
    scores.class0 = pred[y == 1],
    scores.class1 = pred[y == 0],
    weights.class0 = weights[y == 1],
    weights.class1 = weights[y == 0],
    curve = FALSE
  )

  data.frame(
    Weighted_AUROC = weighted_roc$auc,
    Weighted_AUPRC = weighted_pr$auc.integral
  )
}

weighted_set1 <- evaluate_weighted(
  pred = pred_set1,
  y = test_y,
  weights = test_weights
)

weighted_set1

# Weighted evaluation for Set 2
weighted_set2 <- evaluate_weighted(
  pred = pred_set2,
  y = test_y,
  weights = test_weights
)

weighted_set2

# Weighted evaluation for Set 3
weighted_set3 <- evaluate_weighted(
  pred = pred_set3,
  y = test_y,
  weights = test_weights
)

weighted_set3

# ============================================================
# Weighted and Unweighted Performance Comparison
# ============================================================
weighted_rf_results <- bind_rows(
  Set1 = weighted_set1,
  Set2 = weighted_set2,
  Set3 = weighted_set3,
  .id = "Predictor_Set"
)

weighted_rf_results

# Combine weighted and unweighted performance
rf_performance_combined <- rf_performance %>%
  left_join(
    weighted_rf_results,
    by = "Predictor_Set"
  )

rf_performance_combined

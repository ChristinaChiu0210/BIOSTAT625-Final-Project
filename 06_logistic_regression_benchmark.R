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
bench_dir    <- "data/benchmarking"
split_file   <- file.path(bench_dir, "Train_Test_Split_IDs.csv")
rf_pred_file <- file.path(bench_dir, "RF_Test_Predictions.csv")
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


# Extra Sanity check:
# initial_split(seed 625)  should reproduce the saved split
# The CSV is the source of truth; a mismatch here only warns.
if (requireNamespace("rsample", quietly = TRUE)) {
  set.seed(625)
  ds <- rsample::initial_split(tier2_data, prop = 0.8, strata = FMD)
  same <- identical(sort(ds$in_id), which(split_ids$split == "train"))
  if (!same) warning("initial_split(seed = 625) does not reproduce the saved split; using the CSV.")
  cat("Split reproduced from seed:", same, "\n")
}

y_test <- as.numeric(as.character(test$FMD))

# ---- 2. F2 + F3: predictor sets with spline terms for sleep and age -------------------
# Sets match the forest exactly. df = 4 gives a smooth curve with 3 interior knots
# at quantiles; raise it for more flexibility.
other2 <- paste("sex + race + income + education + employment +",
                "food_insecurity + bill_insecurity + transportation_barrier")
other3 <- paste(other2, "+ social_isolation + emotional_support")

rhs <- c(
  Set1 = "ns(sleep, df = 4)",
  Set2 = paste("ns(sleep, df = 4) + ns(age, df = 4) +", other2),
  Set3 = paste("ns(sleep, df = 4) + ns(age, df = 4) +", other3)
)

# ---- 3. Fit on training rows, predict on test rows ------------------------------------
# F5: unweighted glm. The forest ignores the survey design, so the baseline must too.
preds <- list(logit_spline = list(), RF = list())

for (s in names(rhs)) {
  fit <- glm(as.formula(paste("FMD ~", rhs[[s]])), data = train, family = binomial())
  preds$logit_spline[[s]] <- as.numeric(predict(fit, newdata = test, type = "response"))
  cat("Fitted logistic (splines),", s, "\n")
}

# ---- 4. Random forest predictions (from your partner's work) ---------------------------
if (file.exists(rf_pred_file)) {
  rf <- read.csv(rf_pred_file)
  rf <- rf[match(test_ids, rf$row_id), ]              # align to the test rows
  stopifnot(!anyNA(rf$row_id))
  preds$RF <- list(Set1 = rf$Set1, Set2 = rf$Set2, Set3 = rf$Set3)
} else {
  # Fallback: predict with her saved final forests (files can be large)
  stopifnot(all(file.exists(sprintf("RF_Final_Set%d.rds", 1:3))))
  library(ranger)
  preds$RF <- lapply(1:3, function(i)
    predict(readRDS(sprintf("RF_Final_Set%d.rds", i)), data = test)$predictions[, "1"])
  names(preds$RF) <- c("Set1", "Set2", "Set3")
}

# ---- 5. F4: metrics (copied from the forest script) ------------------------------------
evaluate_model <- function(y, p) {
  auroc <- as.numeric(pROC::auc(pROC::roc(y, p, levels = c(0, 1), direction = "<", quiet = TRUE)))
  auprc <- PRROC::pr.curve(scores.class0 = p[y == 1], scores.class1 = p[y == 0],
                           curve = FALSE)$auc.integral
  data.frame(AUROC = auroc, AUPRC = auprc)
}

results <- bind_rows(lapply(names(preds), function(m)
  bind_rows(lapply(names(preds[[m]]), function(s)
    cbind(Model = m, Set = s, evaluate_model(y_test, preds[[m]][[s]]))))))
results$AUPRC_baseline <- mean(y_test)     # AUPRC of a no-skill model = prevalence
results


write.csv(results, file.path(out_dir, "benchmark_spline_results.csv"), row.names = FALSE)


# Each replicate resamples test rows ONCE and scores both models on that same
# resample, so differences are paired. This captures test-set sampling variability
# only, not variability from a different training split.
fast_auc <- function(y, p) {                    # rank-based AUROC (same value as pROC)
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
stopifnot(abs(fast_auc(y_test, preds$RF$Set3) -
                results$AUROC[results$Model == "RF" & results$Set == "Set3"]) < 1e-6)

models <- c("logit_spline", "RF")
sets   <- c("Set1", "Set2", "Set3")
n_test <- length(y_test)

one_rep <- function(idx) {
  yb <- y_test[idx]
  bind_rows(lapply(models, function(m) bind_rows(lapply(sets, function(s) {
    pb <- preds[[m]][[s]][idx]
    data.frame(Model = m, Set = s, AUROC = fast_auc(yb, pb),
               AUPRC = PRROC::pr.curve(scores.class0 = pb[yb == 1],
                                       scores.class1 = pb[yb == 0])$auc.integral)
  }))))
}

#####
set.seed(625)
t1 <- system.time(one_rep(sample.int(n_test, replace = TRUE)))["elapsed"]
cat(sprintf("One replicate takes ~%.1f s; %d replicates will take ~%.0f min\n",
            t1, B, B * t1 / 60))

boot <- bind_rows(lapply(seq_len(B), function(b)
  cbind(rep = b, one_rep(sample.int(n_test, replace = TRUE)))))

# 95% percentile intervals for each model and metric
ci <- boot |>
  pivot_longer(c(AUROC, AUPRC), names_to = "Metric", values_to = "value") |>
  group_by(Model, Set, Metric) |>
  summarise(lo = quantile(value, 0.025), hi = quantile(value, 0.975), .groups = "drop")

# Paired difference: forest minus logistic (splines), per predictor set.
# If an interval excludes 0, the gap is larger than test-set noise.
diffs <- boot |>
  pivot_wider(names_from = Model, values_from = c(AUROC, AUPRC)) |>
  mutate(dAUROC = AUROC_RF - AUROC_logit_spline,
         dAUPRC = AUPRC_RF - AUPRC_logit_spline) |>
  group_by(Set) |>
  summarise(est_AUROC = mean(dAUROC),
            lo_AUROC  = quantile(dAUROC, 0.025),
            hi_AUROC  = quantile(dAUROC, 0.975),
            est_AUPRC = mean(dAUPRC),
            lo_AUPRC  = quantile(dAUPRC, 0.025),
            hi_AUPRC  = quantile(dAUPRC, 0.975),
            .groups = "drop")
diffs

write.csv(ci,    file.path(out_dir, "benchmark_spline_bootstrap_ci.csv"), row.names = FALSE)
write.csv(diffs, file.path(out_dir, "benchmark_spline_paired_differences.csv"), row.names = FALSE)

# Model comparison between RF and logistic regression (splines) on the 
# same held-out data, with error bars from paired bootstrap replicates.
model_labels <- c(logit_spline = "Logistic (splines)", RF = "Random forest")

est_long <- results |>
  pivot_longer(c(AUROC, AUPRC), names_to = "Metric", values_to = "estimate")
plot_df <- left_join(est_long, ci, by = c("Model", "Set", "Metric")) |>
  mutate(Model = factor(Model, levels = names(model_labels), labels = model_labels))

fig_bench <- ggplot(plot_df, aes(Set, estimate, fill = Model)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.8), width = 0.25) +
  geom_text(aes(label = sprintf("%.3f", estimate), y = hi), position = position_dodge(width = 0.8),
            vjust = -0.6, size = 3) +
  geom_hline(data = data.frame(Metric = "AUPRC", y = mean(y_test)), aes(yintercept = y),
             linetype = "dashed", colour = "grey30", inherit.aes = FALSE) +
  facet_wrap(~Metric) +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Predictor set", y = "Test-set performance", fill = NULL,
       title = "Logistic regression (splines) vs random forest on the same held-out data",
       subtitle = sprintf("Unweighted; test n = %s; error bars = paired bootstrap 95%% CI; \n dashed line = AUPRC baseline (prevalence %.3f)",
                          format(n_test, big.mark = ","), mean(y_test))) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(out_dir, "fig3_benchmark_bars.png"), fig_bench, width = 9, height = 5, dpi = 300)

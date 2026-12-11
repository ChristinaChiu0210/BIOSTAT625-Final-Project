# 05_visualization.R

library(ggplot2)
library(dplyr)
library(tidyr)
library(pROC)
library(PRROC)

# Check existing objects
exists("rf_performance_combined")
exists("pred_set1")
exists("pred_set2")
exists("pred_set3")
exists("test_y")
exists("test_weights")

# Figure 1: Predictive performance comparison

rf_plot_data <- rf_performance_combined %>%
  select(Predictor_Set, Test_AUROC, Test_AUPRC) %>%
  pivot_longer(
    cols = c(Test_AUROC, Test_AUPRC),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  mutate(
    Metric = recode(
      Metric,
      Test_AUROC = "AUROC",
      Test_AUPRC = "AUPRC"
    ),
    Metric = factor(Metric, levels = c("AUROC", "AUPRC"))
  )

p1 <- ggplot(
  rf_plot_data,
  aes(x = Predictor_Set, y = Value, fill = Metric)
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.3f", Value)),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_fill_manual(
    values = c(
      "AUROC" = "#F8766D",
      "AUPRC" = "#619CFF"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    title = "Random Forest Predictive Performance",
    subtitle = "Unweighted test set evaluation (N = 37,336)",
    x = "Predictor Set",
    y = "Performance",
    fill = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

p1

ggsave(
  "Figure1_RF_Performance.png",
  plot = p1,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)


# Figure 2: ROC curves

roc_set1 <- roc(
  test_y, pred_set1,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_set2 <- roc(
  test_y, pred_set2,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_set3 <- roc(
  test_y, pred_set3,
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_list <- list(
  "Set 1 (0.646)" = roc_set1,
  "Set 2 (0.767)" = roc_set2,
  "Set 3 (0.817)" = roc_set3
)

p2 <- ggroc(
  roc_list,
  legacy.axes = TRUE,
  linewidth = 1.2
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray60"
  ) +
  scale_color_manual(
    values = c(
      "Set 1 (0.646)" = "#F8766D",
      "Set 2 (0.767)" = "#00BA38",
      "Set 3 (0.817)" = "#619CFF"
    )
  ) +
  labs(
    title = "Random Forest ROC Curves",
    x = "False Positive Rate",
    y = "True Positive Rate",
    color = "Predictor Set (AUROC)"
  ) +
  coord_equal() +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p2

ggsave(
  "Figure2_RF_ROC_Curves.png",
  plot = p2,
  width = 7,
  height = 6,
  dpi = 300,
  bg = "white"
)


# Figure 3: Precision-recall curves

get_pr_data <- function(pred, y, set_name) {

  pr <- pr.curve(
    scores.class0 = pred[y == 1],
    scores.class1 = pred[y == 0],
    curve = TRUE
  )

  data.frame(
    Recall = pr$curve[, 1],
    Precision = pr$curve[, 2],
    Predictor_Set = set_name
  )
}

pr_plot_data <- bind_rows(
  get_pr_data(pred_set1, test_y, "Set 1 (0.254)"),
  get_pr_data(pred_set2, test_y, "Set 2 (0.386)"),
  get_pr_data(pred_set3, test_y, "Set 3 (0.465)")
)

baseline <- mean(test_y)

p3 <- ggplot(
  pr_plot_data,
  aes(
    x = Recall,
    y = Precision,
    color = Predictor_Set
  )
) +
  geom_path(linewidth = 1.2) +
  geom_hline(
    yintercept = baseline,
    linetype = "dashed",
    color = "gray60"
  ) +
  scale_color_manual(
    values = c(
      "Set 1 (0.254)" = "#F8766D",
      "Set 2 (0.386)" = "#00BA38",
      "Set 3 (0.465)" = "#619CFF"
    )
  ) +
  labs(
    title = "Random Forest Precision-Recall Curves",
    subtitle = paste0(
      "Baseline prevalence = ",
      round(baseline, 3)
    ),
    x = "Recall",
    y = "Precision",
    color = "Predictor Set (AUPRC)"
  ) +
  coord_equal(
    xlim = c(0, 1),
    ylim = c(0, 1)
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p3

ggsave(
  "Figure3_RF_PR_Curves.png",
  plot = p3,
  width = 7,
  height = 6,
  dpi = 300,
  bg = "white"
)


# Figure 5: Hyperparameter tuning heatmap

# Combine tuning results
tuning_plot_data <- bind_rows(
  "Set 1" = summary_set1,
  "Set 2" = summary_set2,
  "Set 3" = summary_set3,
  .id = "Predictor_Set"
)

# Identify the best hyperparameters for each predictor set
best_tuning <- tuning_plot_data %>%
  group_by(Predictor_Set) %>%
  slice_max(
    order_by = mean_AUROC,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

# Create heatmap
p5 <- ggplot(
  tuning_plot_data,
  aes(
    x = factor(min.node.size),
    y = factor(mtry),
    fill = mean_AUROC
  )
) +
  geom_tile(
    color = "white",
    linewidth = 1.2
  ) +
  geom_text(
    aes(label = sprintf("%.4f", mean_AUROC)),
    size = 4
  ) +

  # Highlight the best parameter combination
  geom_tile(
    data = best_tuning,
    fill = NA,
    color = "#2456A6",
    linewidth = 1.5
  ) +
  facet_wrap(
    ~Predictor_Set,
    scales = "free_y",
    nrow = 1
  ) +
  scale_fill_gradient(
    low = "#EDF4FF",
    high = "#619CFF"
  ) +
  labs(
    title = "Random Forest Hyperparameter Tuning",
    subtitle = "Mean AUROC from 5-fold cross-validation",
    x = "min.node.size",
    y = "mtry",
    fill = "CV AUROC",
    caption = "Outlined cells indicate the best hyperparameter combinations."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 18
    ),
    plot.subtitle = element_text(size = 13),
    strip.text = element_text(
      face = "bold",
      size = 14
    ),
    panel.grid = element_blank(),
    panel.spacing = grid::unit(1.5, "lines"),
    legend.position = "bottom",
    plot.caption = element_text(
      size = 10,
      color = "gray40",
      hjust = 0
    )
  )

# Display the heatmap
p5

# Save the figure
ggsave(
  "Figure5_RF_Tuning_Heatmap.png",
  plot = p5,
  width = 11,
  height = 5,
  dpi = 300,
  bg = "white"
)

# 06_computational_benchmark.R
install.packages("randomForest")
library(randomForest)
library(ranger)
library(dplyr)
library(ggplot2)

# Check existing objects
exists("train_data")
exists("predictors_set3")
exists("best_set3")

# Check available CPU cores
parallel::detectCores(logical = TRUE)
parallel::detectCores(logical = FALSE)

# Benchmark settings

sample_sizes <- c(10000, 50000)

n_trees <- 100
benchmark_mtry <- best_set3$mtry
benchmark_nodesize <- best_set3$min.node.size

n_repeats <- 3
benchmark_threads <- 2

# Prepare benchmark dataset
benchmark_data <- train_data %>%
  select(FMD, all_of(predictors_set3)) %>%
  mutate(FMD = factor(FMD))

# Define model formula
benchmark_formula <- reformulate(
  predictors_set3,
  response = "FMD"
)

# Check benchmark settings
dim(benchmark_data)
table(benchmark_data$FMD)

print(benchmark_mtry)
print(benchmark_nodesize)
print(benchmark_formula)

# Benchmark function

run_benchmark <- function(data, method, seed) {

  gc()
  set.seed(seed)

  if (method == "randomForest") {

    runtime <- system.time({

      model <- randomForest::randomForest(
        formula = benchmark_formula,
        data = data,
        ntree = n_trees,
        mtry = benchmark_mtry,
        nodesize = benchmark_nodesize,
        replace = TRUE,
        keep.forest = TRUE,
        importance = FALSE
      )

    })["elapsed"]

  } else if (method %in% c(
    "ranger_serial", "ranger_parallel"
  )) {

    threads <- if (method == "ranger_serial") {
      1
    } else {
      benchmark_threads
    }

    runtime <- system.time({

      model <- ranger::ranger(
        formula = benchmark_formula,
        data = data,
        probability = FALSE,
        num.trees = n_trees,
        mtry = benchmark_mtry,
        min.node.size = benchmark_nodesize,
        replace = TRUE,
        sample.fraction = 1,
        num.threads = threads,
        importance = "none",
        write.forest = TRUE,
        seed = seed
      )

    })["elapsed"]

  } else {
    stop("Unknown benchmark method")
  }

  model_size <- as.numeric(
    object.size(model)
  ) / 1024^2

  result <- data.frame(
    Method = method,
    Sample_Size = nrow(data),
    Runtime_sec = as.numeric(runtime),
    Model_Size_MB = model_size
  )

  rm(model)
  gc()

  return(result)
}

# Fast computational benchmarking

sample_sizes <- c(10000, 50000)
n_trees <- 100
n_repeats <- 1
benchmark_threads <- 2

methods <- c(
  "randomForest",
  "ranger_serial",
  "ranger_parallel"
)

benchmark_results <- data.frame()

stopifnot(!anyNA(benchmark_data))

# Run benchmark
for (n in sample_sizes) {

  set.seed(625)

  sample_data <- benchmark_data[
    sample(seq_len(nrow(benchmark_data)), n),
    , drop = FALSE
  ]

  for (method in methods) {

    cat(
      "\nRunning:", method,
      "| Sample size:", n, "\n"
    )

    result <- run_benchmark(
      data = sample_data,
      method = method,
      seed = 625
    )

    benchmark_results <- bind_rows(
      benchmark_results,
      result
    )

    print(result)

    # Save results after each model
    write.csv(
      benchmark_results,
      "Benchmark_Raw_Results.csv",
      row.names = FALSE
    )
  }
}

# Calculate speedup

benchmark_summary <- benchmark_results %>%
  group_by(Sample_Size) %>%
  mutate(
    Speedup = Runtime_sec[
      Method == "randomForest"
    ] / Runtime_sec
  ) %>%
  ungroup()

# Display final results

print(benchmark_summary)

# Export final results

write.csv(
  benchmark_summary,
  "Benchmark_Summary.csv",
  row.names = FALSE
)

library(ggplot2)
library(dplyr)

# Prepare benchmark results
benchmark_plot_data <- benchmark_summary %>%
  mutate(
    Method = factor(
      Method,
      levels = c(
        "randomForest",
        "ranger_serial",
        "ranger_parallel"
      ),
      labels = c(
        "randomForest",
        "ranger (Serial)",
        "ranger (Parallel)"
      )
    ),
    Sample_Size = factor(
      Sample_Size,
      levels = c(10000, 50000),
      labels = c("10,000", "50,000")
    )
  )

# Colors and theme

benchmark_colors <- c(
  "randomForest" = "#F8766D",
  "ranger (Serial)" = "#00BA38",
  "ranger (Parallel)" = "#619CFF"
)

benchmark_theme <- theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(
      fill = "white", color = NA
    ),
    panel.background = element_rect(
      fill = "white", color = NA
    )
  )

# Figure 6: Runtime Comparison

p_runtime <- ggplot(
  benchmark_plot_data,
  aes(
    x = Sample_Size,
    y = Runtime_sec,
    fill = Method
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.2f", Runtime_sec)),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_fill_manual(values = benchmark_colors) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Computational Runtime",
    x = "Sample Size",
    y = "Runtime (seconds)"
  ) +
  benchmark_theme

print(p_runtime)

ggsave(
  "Figure6_Benchmark_Runtime.png",
  plot = p_runtime,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

# Figure 7: Model Object Size Comparison

p_model_size <- ggplot(
  benchmark_plot_data,
  aes(
    x = Sample_Size,
    y = Model_Size_MB,
    fill = Method
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.2f", Model_Size_MB)),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_fill_manual(values = benchmark_colors) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Model Object Size",
    x = "Sample Size",
    y = "Model Size (MB)"
  ) +
  benchmark_theme

print(p_model_size)

ggsave(
  "Figure7_Benchmark_Model_Size.png",
  plot = p_model_size,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

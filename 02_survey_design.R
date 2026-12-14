library(survey)
library(dplyr)

# 1. Create complex survey design -------------------------

# Handle strata with a single PSU
options(survey.lonely.psu = "adjust")

brfss_design <- svydesign(
  ids = ~`_PSU`,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = brfss_clean,
  nest = TRUE
)

# Check survey design
summary(brfss_design)
nrow(brfss_design$variables)
degf(brfss_design)


# 2. Survey design validation ----------------------------

# Create survey design following CDC's R example
brfss_design_cdc <- svydesign(
  ids = ~1,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = brfss_clean
)

# Compare design degrees of freedom
degf(brfss_design)
degf(brfss_design_cdc)

# Compare weighted FMD prevalence and standard errors
svymean(~FMD, brfss_design, na.rm = TRUE)
svymean(~FMD, brfss_design_cdc, na.rm = TRUE)


# 3. Define Tier 1: Full core sample ----------------------

tier1_design <- subset(
  brfss_design,
  !is.na(FMD) &
    !is.na(sleep) &
    !(`_STATE` %in% c(66, 72, 78))
)

# Check sample size
nrow(tier1_design$variables)

# Check geographic coverage
n_distinct(tier1_design$variables$`_STATE`)

# Check respondents by state
table(tier1_design$variables$`_STATE`)


# 4. Define Tier 2: Module-restricted sample --------------

tier2_data <- tier1_design$variables %>%
  filter(
    !is.na(age),
    !is.na(sex),
    !is.na(race),
    !is.na(income),
    !is.na(education),
    !is.na(employment),
    !is.na(food_insecurity),
    !is.na(bill_insecurity),
    !is.na(transportation_barrier),
    !is.na(social_isolation),
    !is.na(emotional_support)
  )

# Check sample size
nrow(tier2_data)

# Check geographic coverage
n_distinct(tier2_data$`_STATE`)

# Check respondents by state
table(tier2_data$`_STATE`)


# 5. Analytical sample validation ------------------------

analysis_vars <- c(
  "FMD",
  "sleep",
  "age",
  "sex",
  "race",
  "income",
  "education",
  "employment",
  "food_insecurity",
  "bill_insecurity",
  "transportation_barrier",
  "social_isolation",
  "emotional_support"
)

# Check missing values in Tier 2
colSums(is.na(tier2_data[analysis_vars]))

# Check FMD distribution in both samples
table(tier1_design$variables$FMD)
table(tier2_data$FMD)

# Calculate sample retention
nrow(tier2_data) / nrow(tier1_design$variables) * 100


# 6. Create Tier 2 survey design -------------------------

# LLCP2022 uses _LLCPWT for the SDHE module.
tier2_design <- subset(
  tier1_design,
  complete.cases(tier1_design$variables[analysis_vars])
)

# Check sample size
nrow(tier2_design$variables)

# Check data consistency
all.equal(
  tier2_design$variables,
  tier2_data,
  check.attributes = FALSE
)

# Check design degrees of freedom
degf(tier2_design)

# 7. Unweighted descriptive statistics ------------------

# Tier 1
tier1_design$variables %>%
  summarise(
    N = n(),
    FMD_prevalence = mean(FMD) * 100,
    mean_sleep = mean(sleep),
    sd_sleep = sd(sleep),
    mean_age = mean(age),
    sd_age = sd(age)
  )

# Tier 2
tier2_data %>%
  summarise(
    N = n(),
    FMD_prevalence = mean(FMD) * 100,
    mean_sleep = mean(sleep),
    sd_sleep = sd(sleep),
    mean_age = mean(age),
    sd_age = sd(age)
  )

# 8. Survey-weighted descriptive statistics -------------

weighted_tier1 <- svymean(
  ~FMD + sleep + age,
  tier1_design,
  na.rm = TRUE
)

weighted_tier2 <- svymean(
  ~FMD + sleep + age,
  tier2_design,
  na.rm = TRUE
)

weighted_tier1
weighted_tier2

# 9. Weighted FMD prevalence and 95% CI

# Tier 1
coef(weighted_tier1)["FMD"] * 100
confint(weighted_tier1)["FMD", ] * 100

# Tier 2
coef(weighted_tier2)["FMD"] * 100
confint(weighted_tier2)["FMD", ] * 100

# Save weighted descriptive results
saveRDS(weighted_tier1, "weighted_tier1.rds")
saveRDS(weighted_tier2, "weighted_tier2.rds")

# 10. Categorical descriptive statistics ----------------

categorical_summary <- function(data, variable) {
  data %>%
    filter(!is.na(.data[[variable]])) %>%
    group_by(Category = .data[[variable]], .drop = TRUE) %>%
    summarise(
      N = n(),
      Weighted_N = sum(`_LLCPWT`),
      .groups = "drop"
    ) %>%
    mutate(
      Variable = variable,
      Weighted_Percent = round(
        Weighted_N / sum(Weighted_N) * 100, 2
      )
    ) %>%
    select(Variable, Category, N, Weighted_Percent)
}

# Tier 1 categorical variables
tier1_cat_vars <- c(
  "sex",
  "race",
  "income",
  "education",
  "employment"
)

tier1_categorical <- bind_rows(
  lapply(tier1_cat_vars, function(v) {
    categorical_summary(tier1_design$variables, v)
  })
)

print(tier1_categorical, n = Inf)

# Tier 2 categorical variables
tier2_cat_vars <- c(
  tier1_cat_vars,
  "food_insecurity",
  "bill_insecurity",
  "transportation_barrier",
  "social_isolation",
  "emotional_support"
)

tier2_categorical <- bind_rows(
  lapply(tier2_cat_vars, function(v) {
    categorical_summary(tier2_data, v)
  })
)

print(tier2_categorical, n = Inf)

# 11. Create final descriptive tables --------------------

# Function to combine descriptive statistics
create_table1 <- function(data, weighted_results,
                          categorical_results) {

  continuous_results <- data.frame(
    Variable = c("FMD", "sleep", "age"),
    Category = c("Yes", "Mean (hours)", "Mean (years)"),
    N = c(
      sum(data$FMD == 1),
      sum(!is.na(data$sleep)),
      sum(!is.na(data$age))
    ),
    Weighted_Estimate = round(c(
      coef(weighted_results)["FMD"] * 100,
      coef(weighted_results)["sleep"],
      coef(weighted_results)["age"]
    ), 2),
    Unit = c("%", "hours", "years")
  )

  categorical_results <- categorical_results %>%
    rename(Weighted_Estimate = Weighted_Percent) %>%
    mutate(
      Category = as.character(Category),
      Unit = "%"
    )

  bind_rows(continuous_results, categorical_results)
}

# Table 1A: Tier 1
table1a <- create_table1(
  tier1_design$variables,
  weighted_tier1,
  tier1_categorical
)

# Table 1B: Tier 2
table1b <- create_table1(
  tier2_data,
  weighted_tier2,
  tier2_categorical
)

# View final tables
View(table1a)
View(table1b)

# 12. Export descriptive tables -------------------------

# Export Table 1A: Full core sample
write.csv(
  table1a,
  "Table1A_Tier1.csv",
  row.names = FALSE
)

# Export Table 1B: Module-restricted sample
write.csv(
  table1b,
  "Table1B_Tier2.csv",
  row.names = FALSE
)

# Check exported files
list.files(pattern = "\\.csv$")




# Weighted descriptive statistics

national_data <- tier1_design$variables

# Weighted mean and population SD
weighted_mean_sd <- function(x, w) {

  valid <- !is.na(x) & !is.na(w)
  x <- x[valid]
  w <- w[valid]

  m <- weighted.mean(x, w)
  s <- sqrt(weighted.mean((x - m)^2, w))

  sprintf("%.2f (%.2f)", m, s)
}

# Weighted percentage
weighted_percent <- function(x, w) {
  sprintf("%.2f%%", weighted.mean(x, w, na.rm = TRUE) * 100)
}

# Summarize each group
summarize_group <- function(data) {

  w <- data$`_LLCPWT`

  c(
    weighted_mean_sd(data$sleep, w),
    weighted_mean_sd(data$age, w),
    weighted_percent(data$sex == "Female", w),
    weighted_percent(
      ifelse(is.na(data$income), NA,
             as.integer(data$income) %in% 1:4),
      w
    ),
    weighted_percent(as.integer(data$education) == 4, w)
  )
}

# Create table
national_table <- data.frame(
  Characteristic = c(
    "Sleep duration, mean (SD)",
    "Age, mean (SD)",
    "Female (%)",
    "Household income < $50k (%)",
    "College graduate (%)"
  ),
  Overall = summarize_group(national_data),
  No_FMD = summarize_group(
    filter(national_data, FMD == 0)
  ),
  FMD = summarize_group(
    filter(national_data, FMD == 1)
  )
)

print(national_table, row.names = FALSE)

write.csv(
  national_table,
  "Table1_National_by_FMD.csv",
  row.names = FALSE
)

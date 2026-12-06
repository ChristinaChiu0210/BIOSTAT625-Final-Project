library(haven)
library(dplyr)

# Import 2022 BRFSS data
brfss2022 <- read_xpt(file.choose())

# Check dataset dimensions
dim(brfss2022)

# Define required variables based on the 2022 BRFSS codebook

required_vars <- c(

  # Outcome
  "_MENT14D",
  "MENTHLTH",

  # Sleep duration
  "SLEPTIM1",

  # Sociodemographics and SES
  "_AGE80",
  "_SEX",
  "_RACE1",
  "_INCOMG1",
  "_EDUCAG",
  "EMPLOY1",

  # Psychosocial stressors
  "SDHFOOD1",
  "SDHBILLS",
  "SDHTRNSP",

  # Social connectedness
  "SDHISOLT",
  "EMTSUPRT",

  # Survey design
  "_STATE",
  "_LLCPWT",
  "_STSTR",
  "_PSU"
)

# Check variable availability
variable_check <- data.frame(
  Variable = required_vars,
  Available = required_vars %in% names(brfss2022)
)

print(variable_check)

# Identify missing variables
setdiff(required_vars, names(brfss2022))

# Select required variables
brfss_subset <- brfss2022 %>%
  select(all_of(required_vars))

# Check dimensions of the selected dataset
dim(brfss_subset)

# Check variable distributions and missing values
check_vars <- setdiff(
  required_vars,
  c("_LLCPWT", "_STSTR", "_PSU")
)

for (v in check_vars) {
  cat("\nVariable:", v, "\n")
  print(table(brfss_subset[[v]], useNA = "always"))
}

# Check survey weight distribution
summary(brfss_subset$`_LLCPWT`)

# Check number of unique strata and PSUs
n_distinct(brfss_subset$`_STSTR`)
n_distinct(brfss_subset$`_PSU`)

# Check missing values in survey design variables
colSums(is.na(brfss_subset[
  c("_LLCPWT", "_STSTR", "_PSU")
]))

# Check non-positive survey weights
sum(brfss_subset$`_LLCPWT` <= 0, na.rm = TRUE)

# Data cleaning and recoding
# Outcome and sleep duration
brfss_clean <- brfss_subset %>%
  mutate(
    FMD = case_when(
      `_MENT14D` %in% c(1, 2) ~ 0L,
      `_MENT14D` == 3 ~ 1L,
      TRUE ~ NA_integer_
    ),

    mental_health_days = case_when(
      MENTHLTH == 88 ~ 0,
      MENTHLTH %in% 1:30 ~ as.numeric(MENTHLTH),
      TRUE ~ NA_real_
    ),

    sleep = case_when(
      SLEPTIM1 %in% 1:24 ~ as.numeric(SLEPTIM1),
      TRUE ~ NA_real_
    )
  )
# Check recoded variables
table(brfss_clean$FMD, useNA = "always")
table(brfss_clean$mental_health_days, useNA = "always")
table(brfss_clean$sleep, useNA = "always")

# Check dataset dimensions
dim(brfss_clean)

# Validate FMD against mental health days
with(
  brfss_clean,
  table(FMD, mental_health_days >= 14,
        useNA = "always")
)

# Sociodemographics and SES
brfss_clean <- brfss_clean %>%
  mutate(
    age = as.numeric(`_AGE80`),

    sex = factor(
      `_SEX`,
      levels = c(1, 2),
      labels = c("Male", "Female")
    ),

    race = factor(
      `_RACE1`,
      levels = 1:8,
      labels = c(
        "White non-Hispanic",
        "Black non-Hispanic",
        "AIAN non-Hispanic",
        "Asian non-Hispanic",
        "NHPI non-Hispanic",
        "Other non-Hispanic",
        "Multiracial non-Hispanic",
        "Hispanic"
      )
    ),

    income = factor(
      `_INCOMG1`,
      levels = 1:7,
      labels = c(
        "<15k",
        "15k-<25k",
        "25k-<35k",
        "35k-<50k",
        "50k-<100k",
        "100k-<200k",
        "200k+"
      )
    ),

    education = factor(
      `_EDUCAG`,
      levels = 1:4,
      labels = c(
        "Less than high school",
        "High school graduate",
        "Some college or technical school",
        "College or technical school graduate"
      )
    ),

    employment = factor(
      EMPLOY1,
      levels = 1:8,
      labels = c(
        "Employed",
        "Self-employed",
        "Out of work >=1 year",
        "Out of work <1 year",
        "Homemaker",
        "Student",
        "Retired",
        "Unable to work"
      )
    )
  )

# Check recoded sociodemographic and SES variables
summary(brfss_clean$age)

table(brfss_clean$sex, useNA = "always")
table(brfss_clean$race, useNA = "always")
table(brfss_clean$income, useNA = "always")
table(brfss_clean$education, useNA = "always")
table(brfss_clean$employment, useNA = "always")

# Check dataset dimensions
dim(brfss_clean)

# Psychosocial stressors
brfss_clean <- brfss_clean %>%
  mutate(
    food_insecurity = factor(
      SDHFOOD1,
      levels = 1:5,
      labels = c(
        "Always",
        "Usually",
        "Sometimes",
        "Rarely",
        "Never"
      )
    ),

    bill_insecurity = factor(
      SDHBILLS,
      levels = c(1, 2),
      labels = c("Yes", "No")
    ),

    transportation_barrier = factor(
      SDHTRNSP,
      levels = c(1, 2),
      labels = c("Yes", "No")
    )
  )
# Check recoded psychosocial stressors
table(brfss_clean$food_insecurity, useNA = "always")
table(brfss_clean$bill_insecurity, useNA = "always")
table(brfss_clean$transportation_barrier, useNA = "always")

# Check dataset dimensions
dim(brfss_clean)

# Social connectedness
brfss_clean <- brfss_clean %>%
  mutate(
    social_isolation = factor(
      SDHISOLT,
      levels = 1:5,
      labels = c(
        "Always",
        "Usually",
        "Sometimes",
        "Rarely",
        "Never"
      )
    ),

    emotional_support = factor(
      EMTSUPRT,
      levels = 1:5,
      labels = c(
        "Always",
        "Usually",
        "Sometimes",
        "Rarely",
        "Never"
      )
    )
  )
# Check recoded social connectedness variables
table(brfss_clean$social_isolation, useNA = "always")
table(brfss_clean$emotional_support, useNA = "always")

# Check dataset dimensions
dim(brfss_clean)

# Final data validation

# Define cleaned variables
cleaned_vars <- c(
  "FMD",
  "mental_health_days",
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

# Check variable types
str(brfss_clean[cleaned_vars])

# Summarize missing values
missing_summary <- data.frame(
  Variable = cleaned_vars,
  Valid = colSums(!is.na(brfss_clean[cleaned_vars])),
  Missing = colSums(is.na(brfss_clean[cleaned_vars])),
  Missing_Percent = round(
    colMeans(is.na(brfss_clean[cleaned_vars])) * 100, 2
  )
)

print(missing_summary)

# Check whether all observations are retained
nrow(brfss_clean) == nrow(brfss_subset)

# Check SDHE module coverage by state
module_coverage <- brfss_clean %>%
  group_by(`_STATE`) %>%
  summarise(
    total_n = n(),
    food_n = sum(!is.na(food_insecurity)),
    bills_n = sum(!is.na(bill_insecurity)),
    transportation_n = sum(!is.na(transportation_barrier)),
    isolation_n = sum(!is.na(social_isolation)),
    support_n = sum(!is.na(emotional_support)),
    .groups = "drop"
  )

print(module_coverage, n = Inf)

# Identify states with SDHE data
module_coverage <- module_coverage %>%
  mutate(
    has_sdhe = food_n > 0 &
      bills_n > 0 &
      transportation_n > 0 &
      isolation_n > 0 &
      support_n > 0
  )

# Summarize SDHE coverage
module_coverage %>%
  group_by(has_sdhe) %>%
  summarise(
    n_states = n(),
    total_respondents = sum(total_n),
    .groups = "drop"
  )

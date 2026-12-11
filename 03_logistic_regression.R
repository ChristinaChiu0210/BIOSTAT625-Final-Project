# Predictive Modeling
# Set 1: Sleep duration
# Set 2: Sleep + Demographics + SES (Socioeconomic Status) + Psychosocial stressors
# Set 3: Set 2 + Individual-level social connectedness

library(survey)
library(readr)
library(gt)
library(gtsummary)

# save tier1 and tier2 designs to avoid costly rebuilds in future runs
saveRDS(tier1_design, "output_log_reg/tier1_design.rds")
saveRDS(tier2_design, "output_log_reg/tier2_design.rds")

# Data preparation function to create categorical variables and relevel factors 
# for logistic regression modeling. This bypasses need to rebuild the survey 
# design object, which is computationally expensive.
# 
# update() adds variables to an existing design object (no need to rebuild it).
# Two steps are needed because relevel() uses variables created in step 1.
# Reference levels are the LOWEST-risk group, so odds ratios read as
# "risk relative to the reference" (>1 = higher odds of FMD).

prep_design <- function(d) {
  d <- update(d,
              sleep_cat = cut(sleep, breaks = c(0, 6, 7, 9, Inf), right = FALSE,
                              labels = c("<6 h", "6 h", "7-8 h", "9+ h")),
              age_cat   = cut(age, breaks = c(18, 25, 35, 45, 55, 65, Inf), right = FALSE,
                              labels = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+")),
              # whole hours, clipped to 3-12, for the descriptive prevalence curve
              sleep_hr  = pmin(pmax(round(sleep), 3), 12)
  )
  update(d,
         sleep_cat              = relevel(sleep_cat, ref = "7-8 h"),
         age_cat                = relevel(age_cat, ref = "65+"),
         income                 = relevel(income, ref = "200k+"),
         education              = relevel(education,
                                          ref = "College or technical school graduate"),
         food_insecurity        = relevel(food_insecurity, ref = "Never"),
         bill_insecurity        = relevel(bill_insecurity, ref = "No"),
         transportation_barrier = relevel(transportation_barrier, ref = "No"),
         social_isolation       = relevel(social_isolation, ref = "Never")
         # emotional_support: "Always" (first level) is already the lowest-risk reference
  )
}

tier1_design <- prep_design(tier1_design)
tier2_design <- prep_design(tier2_design)

# Sanity Check: reference level is the FIRST level printed for each factor
lapply(tier2_design$variables[c("sleep_cat", "age_cat", "income", "education",
                                "food_insecurity", "bill_insecurity",
                                "transportation_barrier", "social_isolation",
                                "emotional_support")], levels)

# Logistic regression modeling: Sleep duration
# GOAL: national sleep-FMD estimate and shows whether restricting to module states changes the sleep associations

# Tier 1: National scale
# sleep_cat
national_model_set1 <- svyglm(
  FMD ~ sleep_cat, 
  design = tier1_design, 
  family = quasibinomial()
)


# Tier 2: Module states subset
# Model 1: FMD ~ sleep_cat duration
# Note: Ensure tier2_design was created using subset(tier1_design, ...) 
# rather than subsetting the raw dataframe before creating the design!
subset_model_set1 <- svyglm(
  FMD ~ sleep_cat, 
  design = tier2_design, 
  family = quasibinomial()
)

# Demographics + SES + Psychosocial stressors + Sleep duration
# Model 2: Sleep duration + age, sex, race, income, education, employment + food, bill, transportation
subset_model_set2 <- svyglm(
  FMD ~ sleep_cat + age_cat + sex + race + income + education + employment +
    food_insecurity + bill_insecurity + transportation_barrier, 
  design = tier2_design, 
  family = quasibinomial()
)
# Individual-level social connectedness + Demographics + SES + Psychosocial stressors + Sleep duration
# Model 3: Sleep duration + age_cat, sex, race, income, education, employment + food, bill, transportation 
# + social isolation + emotional support

subset_model_set3 <- svyglm(
  FMD ~ sleep_cat + age_cat + sex + race + income + education + employment +
    food_insecurity + bill_insecurity + transportation_barrier +
    social_isolation + emotional_support,
  design = tier2_design,
  family = quasibinomial()
)



# Coefficient evaluation 
# Because this is a complex survey design model, we want to test whole terms 
# at once. We can do this with the regTermTest() function from the survey package, 
# which performs Wald tests for each term in the model. 
# This is more appropriate than looking at individual coefficients or 
# using AIC for model comparison in this context.


# Sleep: all three models
regTermTest(subset_model_set1, ~ sleep_cat)
regTermTest(subset_model_set2, ~ sleep_cat)
regTermTest(subset_model_set3, ~ sleep_cat)

# Stressors: where they enter (Model 2), plus Model 3 as a check
# Employs Fstatistic, p-value, and degrees of freedom for the Wald test of 
# the null hypothesis that all coefficients for the term are zero.
regTermTest(subset_model_set2, ~ food_insecurity + bill_insecurity + transportation_barrier)
regTermTest(subset_model_set3, ~ food_insecurity + bill_insecurity + transportation_barrier)

# Connectedness: only in Model 3
regTermTest(subset_model_set3, ~ social_isolation + emotional_support)

saveRDS(list(national_model_set1, subset_model_set1,
             subset_model_set2, subset_model_set3),
        "output_log_reg/logistic_models.rds")


# Now that we have model coefficients, create a table of odds ratios and confidence intervals for each model.
# Model 1 - sleep duration 
labels_m1 = list(sleep_cat ~ "Sleep duration")
tbl_m1 = tbl_regression(subset_model_set1, exponentiate = TRUE, label = labels_m1)

# Model 2 - sleep duration + demographics + SES + psychosocial stressors
labels_m2 <- list(
  sleep_cat              ~ "Sleep duration",
  age_cat                ~ "Age (years)",
  sex                    ~ "Sex",
  race                   ~ "Race/ethnicity",
  income                 ~ "Household income",
  education              ~ "Education",
  employment             ~ "Employment",
  food_insecurity        ~ "Food insecurity",
  bill_insecurity        ~ "Bill insecurity",
  transportation_barrier ~ "Transportation barrier"
)
tbl_m2 <- tbl_regression(subset_model_set2, exponentiate = TRUE, label = labels_m2)

# Model 3 = Model 2 labels + the two connectedness variables.
labels_m3 <- c(
  labels_m2,
  list(social_isolation ~ "Social isolation",
       emotional_support ~ "Emotional support")
)
tbl_m3 <- tbl_regression(subset_model_set3, exponentiate = TRUE, label = labels_m3)

######### table constructions 
# TIER 1 TABLE 
tbl_national <- tbl_regression(national_model_set1, exponentiate = TRUE, label = labels_m1)

# TIER 2 - all models together
table2_subset <- tbl_merge(
  tbls        = list(tbl_m1, tbl_m2, tbl_m3),
  tab_spanner = c("**Model 1: Sleep**",
                  "**Model 2: + SES & stressors**",
                  "**Model 3: + Connectedness**")
)
table2_subset

# TIER 1 TABLE AND TIER 2 SUBSET - sleep only model for comparison
table2b <- tbl_merge(
  tbls        = list(tbl_national, tbl_m1),
  tab_spanner = c("**Tier 1 (national)**", "**Tier 2 (module states)**")
)
table2b


# save as pdf 
table2_subset |> as_gt() |> gtsave("output_log_reg/table2_logistic_OR.pdf")
table2b |> as_gt() |> gtsave("output_log_reg/table2b_sleep_tier1_vs_tier2.pdf")


#Figuere creation: FMD prevalence by hours of sleep
# Helper: odds ratios + 95% CIs from a model (no extra packages needed)
or_df <- function(m, label) {
  ci <- confint(m)
  data.frame(term = names(coef(m)), OR = exp(coef(m)),
             lo = exp(ci[, 1]), hi = exp(ci[, 2]), model = label,
             row.names = NULL)
}
## Figure Creations
# Figure 1: weighted FMD prevalence by hours of sleep (Tier 1, national)
prev_sleep <- svyby(~FMD, ~sleep_hr, tier1_design, svymean, vartype = "ci")

fig1 <- ggplot(prev_sleep, aes(sleep_hr, 100 * FMD)) +
  geom_ribbon(aes(ymin = 100 * ci_l, ymax = 100 * ci_u), alpha = 0.2) +
  geom_line(color = "darkblue", linewidth = 1) +
  geom_point(color = "darkorange", size = 2.5) +
  scale_x_continuous(breaks = 3:12, labels = c("<=3", 4:11, ">=12")) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Sleep duration (hours)", y = "Weighted FMD prevalence (%)",
       title = "Frequent mental distress by sleep duration, BRFSS 2022",
       subtitle = "Tier 1 (national core sample); 95% CI") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

ggsave("output_log_reg/fig1_fmd_by_sleep.png", fig1, width = 7, height = 4.5, dpi = 300)

# Figuere 2: sleep_or across all model subsetted (Tier 2, module states)

# Helper function to create a data frame of odds ratios and confidence intervals from a model
# Odds ratios + 95% CIs from one model, with variable / level / domain columns

var_labels <- c(
  sleep_cat = "Sleep duration", age_cat = "Age (years)", sex = "Sex",
  race = "Race/ethnicity", income = "Household income", education = "Education",
  employment = "Employment", food_insecurity = "Food insecurity",
  bill_insecurity = "Bill insecurity", transportation_barrier = "Transportation barrier",
  social_isolation = "Social isolation", emotional_support = "Emotional support"
)

domain_map <- c(
  sleep_cat = "Sleep", age_cat = "Demographics", sex = "Demographics",
  race = "Demographics", income = "SES", education = "SES", employment = "SES",
  food_insecurity = "Psychosocial stressors", bill_insecurity = "Psychosocial stressors",
  transportation_barrier = "Psychosocial stressors",
  social_isolation = "Social connectedness", emotional_support = "Social connectedness"
)

domain_levels <- c("Sleep", "Demographics", "SES",
                   "Psychosocial stressors", "Social connectedness")

or_df <- function(m, label) {
  ci <- confint(m)
  df <- data.frame(term = names(coef(m)), OR = exp(coef(m)),
                   lo = exp(ci[, 1]), hi = exp(ci[, 2]),
                   model = label, row.names = NULL)
  df <- df[df$term != "(Intercept)", ]
  df$var    <- vapply(df$term, function(t)
    names(var_labels)[startsWith(t, names(var_labels))][1], character(1))
  df$level  <- substring(df$term, nchar(df$var) + 1)
  df$domain <- domain_map[df$var]
  # position of each level within its factor, so categories plot in natural order
  df$level_order <- mapply(function(v, l)
    match(l, levels(tier2_design$variables[[v]])), df$var, df$level)
  df
}

# Combine odds ratios from all three models into one data frame for plotting
or_all <- bind_rows(
  or_df(subset_model_set1, "Model 1: Sleep"),
  or_df(subset_model_set2, "Model 2: + SES & stressors"),
  or_df(subset_model_set3, "Model 3: + Connectedness")
) |>
  mutate(model  = factor(model, levels = unique(model)),
         domain = factor(domain, levels = domain_levels),
         var    = factor(var, levels = names(var_labels))) |>
  arrange(domain, var, level_order) |>
  mutate(label = paste0(var_labels[as.character(var)], ": ", level))
or_all$label <- factor(or_all$label, levels = rev(unique(or_all$label)))



sleep_or <- or_all |>
  filter(var == "sleep_cat") |>
  mutate(level = factor(level, levels = c("<6 h", "6 h", "9+ h")))

fig2 <- ggplot(sleep_or, aes(OR, level, colour = model)) + 
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") + 
  geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = 0.7)) + 
  geom_text(aes(label = sprintf("%.2f", OR)), position = position_dodge(width = 0.7), vjust = -1.2, size = 3, show.legend = FALSE) + 
  scale_x_log10(breaks = c(1, 1.5, 2, 3, 4, 5)) + 
  labs(
    title = "Odds ratio vs 7-8 h of sleep (95% CI, log scale)",
    subtitle = "Tier 2 (module states), weighted"
  ) + 
  theme_minimal(base_size = 12) + 
  theme(legend.position = "bottom",
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5)
  )

ggsave("output_log_reg/fig2_sleep_or_by_model.png", fig2, width = 8, height = 4.5, dpi = 300)





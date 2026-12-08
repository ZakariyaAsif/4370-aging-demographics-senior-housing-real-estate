# ADMS 4370 A (F26)
# Final Project
# Zakariya Asif
# Stage 3: Regression Analysis

# Initial regression models:
## Model 1: senior renter share ~ age share.
## Model 2: senior renter share ~ age share + income.
## Model 3: senior renter share ~ age share + income + log density.

getwd()

# ------------------------------------------------------------------------------
# 1. Importing the analysis dataset and defining the common model sample
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages("readr")
# install.packages("dplyr")
library(readr)
library(dplyr)

analysis_data <- read_csv(
  file.path(
    "processed_data",
    "ontario_senior_tenure_analysis_initial.csv"
  ),
  col_types = cols(data_quality_flag = col_character()
                   ),
  show_col_types = FALSE
)

model_variables <- c(
  "senior_renter_share",
  "age65_share",
  "income_10k",
  "log_density"
)

# Checking that the variables are available.
stopifnot(all(model_variables %in% names(analysis_data)))

# Defining one common sample for all three models.
model_data <- analysis_data |>
  filter(if_all(all_of(model_variables), ~ !is.na(.x)))

# Inspecting sample size, missing-values, and duplicate geography identifiers.
nrow(model_data)

colSums(is.na(model_data[model_variables]))

sum(duplicated(model_data$dguid))

# Number of observations excluded because of missing model variables.
nrow(analysis_data) - nrow(model_data)

# ------------------------------------------------------------------------------
# 2. Fitting the initial regression models
# ------------------------------------------------------------------------------

# Model 1: age alone.
model_1 <- lm(senior_renter_share ~ age65_share,
              data = model_data)

# Model 2: age and income.
model_2 <- lm(senior_renter_share ~ age65_share + income_10k,
              data = model_data)

# Model 3: age, income, and population density.
model_3 <- lm(senior_renter_share ~ age65_share + income_10k + log_density,
              data = model_data)

# Confirming that each model used the same number of observations.
c(
  model_1 = nobs(model_1),
  model_2 = nobs(model_2),
  model_3 = nobs(model_3)
)

# ------------------------------------------------------------------------------
# 3. Inspecting regression results and confidence intervals
# ------------------------------------------------------------------------------

summary(model_1)
summary(model_2)
summary(model_3)

# 95% confidence intervals for coefficients.
confint(model_1)
confint(model_2)
confint(model_3)

# ------------------------------------------------------------------------------
# 4. Residual diagnostics: Model 3
# ------------------------------------------------------------------------------

# Creating a dedicated regression outputs folder.
regression_output_dir <- file.path(
  "outputs",
  "regression"
)

dir.create(
  regression_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Opening the PNG device for model_3
png(filename = file.path(
  regression_output_dir, "model_3_standard_diagnostics.png"),
  width = 10,
  height = 8,
  units = "in",
  res = 600)

# Saving the current graphics settings for this device.
old_par <- par(no.readonly = TRUE)
par(mfrow = c(2, 2))

# Display R's four standard regression diagnostic plots.
plot(model_3)

# Restoring the previous graphics settings.
par(old_par)
dev.off()

# ------------------------------------------------------------------------------
# 5. Influence, leverage, and fitted-value checks
# ------------------------------------------------------------------------------

# Number of observations and estimated coefficients, including intercept.
n_model <- nobs(model_3)
p_model <- length(coef(model_3))

# Selected screening guidelines.
leverage_screen <- 2 * p_model / n_model
cooks_screen <- 4 / n_model

# Creating a diagnostic table corresponding to the rows used by Model 3.
diagnostic_table <- model_data |>
  mutate(
    fitted_share = fitted(model_3),
    residual = residuals(model_3),
    std_residual = rstandard(model_3),
    leverage = hatvalues(model_3),
    cooks_distance = cooks.distance(model_3),
    high_leverage = leverage > leverage_screen,
    high_cooks = cooks_distance > cooks_screen,
    outside_range = fitted_share < 0 | fitted_share > 100
  )

# Inspecting the screening guidelines.
leverage_screen
cooks_screen

# Municipalities with the largest Cook's distances.
diagnostic_table |>
  arrange(desc(cooks_distance)) |>
  select(
    geo,
    dguid,
    senior_renter_share,
    fitted_share,
    residual,
    std_residual,
    leverage,
    cooks_distance,
    data_quality_flag
  ) |>
  head(10) |>
  print(width = Inf)

# Municipalities with fitted shares outside the possible range.
diagnostic_table |>
  filter(outside_range) |>
  select(
    geo,
    dguid,
    senior_renter_share,
    fitted_share,
    residual,
    leverage,
    cooks_distance
  ) |>
  print(width = Inf)

# Number of observations above each screening guideline.
diagnostic_table |>
  summarise(
    high_leverage_count = sum(high_leverage),
    high_cooks_count = sum(high_cooks),
    outside_range_count = sum(outside_range)
  )

# ------------------------------------------------------------------------------
# 6. Multicollinearity: variance inflation factors
# ------------------------------------------------------------------------------

# For each predictor, I'll regress is onto the other two predictors.

# age65_share in terms of the other two.
age_aux <- lm(age65_share ~ income_10k + log_density,
              data = model_data)

# income_10k in terms of the other two.
income_aux <- lm(income_10k ~ age65_share + log_density,
                 data = model_data)

# log_density in terms of the other two.
density_aux <- lm(log_density ~ age65_share + income_10k,
                  data = model_data)

# VIF = 1 / (1 - R-squared from the auxiliary regression).
vif_results <- data.frame(
  predictor = c("age65_share", "income_10k", "log_density"),
  vif = c(
    1 / (1 - summary(age_aux)$r.squared),
    1 / (1 - summary(income_aux)$r.squared),
    1 / (1 - summary(density_aux)$r.squared)
  )
)

print(vif_results)

# ------------------------------------------------------------------------------
# 7. Sensitivity checks
# ------------------------------------------------------------------------------

# 7A. Checking how many observations fall in each quality-flag category.
table(model_data$data_quality_flag, useNA = "ifany")

# Retaining observations with an explicitly recorded zero quality flag.
no_flag_data <- model_data |>
  filter(!is.na(data_quality_flag), data_quality_flag == "00000")

# Refitting the same specification on the restricted sample.
model_3_no_flags <- lm(
  senior_renter_share ~ age65_share + income_10k + log_density,
  data = no_flag_data)

# 7B. Identifying the three observations with the largest Cook's distances.
top_3_influential <- diagnostic_table |>
  arrange(desc(cooks_distance)) |>
  slice_head(n = 3)

top_3_influential |>
  select(geo, dguid, cooks_distance) |>
  print(width = Inf)

# Excluding these three municipalities for a sensitivity comparison.
no_top3_data <- model_data |>
  filter(!dguid %in% top_3_influential$dguid)

model_3_no_top3 <- lm(
  senior_renter_share ~ age65_share + income_10k + log_density,
  data = no_top3_data)

# 7C. Comparing coefficients and sample sizes.
sensitivity_comparison <- data.frame(
  term = names(coef(model_3)),
  full_sample = unname(coef(model_3)),
  no_quality_flags = unname(coef(model_3_no_flags)),
  no_top_3_cooks = unname(coef(model_3_no_top3))
)

print(sensitivity_comparison, row.names = FALSE)

c(full_sample = nobs(model_3),
  no_quality_flags = nobs(model_3_no_flags),
  no_top_3_cooks = nobs(model_3_no_top3))

# Comparing full summaries and confidence intervals if coefficients change.
summary(model_3_no_flags)
confint(model_3_no_flags)

summary(model_3_no_top3)
confint(model_3_no_top3)

# ------------------------------------------------------------------------------
# 8. Out-of-sample performance: 10-fold cross-validation
# ------------------------------------------------------------------------------

# Fixing the random assignment so results may be easily reproduced.
set.seed(4370)

n <- nrow(model_data)
k <- 10

# Randomly assigning observations to approximately equal-sized folds.
fold_id <- sample(rep(1:k, length.out = n))

# Storing held-out predictions.
cv_predictions <- data.frame(
  geo = model_data$geo,
  dguid = model_data$dguid,
  observed = model_data$senior_renter_share,
  fold = fold_id,
  baseline = NA_real_,
  model_1 = NA_real_,
  model_2 = NA_real_,
  model_3 = NA_real_
)

for(i in 1:k) {
  
  # Hold out one fold; fit on the remaining nine.
  training_data <- model_data[fold_id != i, ]
  test_data <- model_data[fold_id == i, ]
  
  cv_model_1 <- lm(
    senior_renter_share ~ age65_share,
    data = training_data
  )
  
  cv_model_2 <- lm(
    senior_renter_share ~ age65_share + income_10k,
    data = training_data
  )
  
  cv_model_3 <- lm(
    senior_renter_share ~ age65_share + income_10k + log_density,
    data = training_data
  )
  
  # The baseline uses only the training data for that fold.
  cv_predictions$baseline[fold_id == i] <-
    mean(training_data$senior_renter_share)
  
  cv_predictions$model_1[fold_id == i] <-
    predict(cv_model_1, newdata = test_data)
  
  cv_predictions$model_2[fold_id == i] <-
    predict(cv_model_2, newdata = test_data)
  
  cv_predictions$model_3[fold_id == i] <-
    predict(cv_model_3, newdata = test_data)
}

# Verifying that every observation received a held-out prediction.
colSums(is.na(cv_predictions))

# Calculating error measures across all held-out predictions.
cv_metrics <- function(observed, predicted) {
  data.frame(
    RMSE = sqrt(mean((observed - predicted)^2)),
    MAE = mean(abs(observed - predicted)),
    outside_0_100 = sum(predicted < 0 | predicted > 100)
  )
}

cv_results <- bind_rows(
  baseline = cv_metrics(cv_predictions$observed, cv_predictions$baseline),
  model_1 = cv_metrics(cv_predictions$observed, cv_predictions$model_1),
  model_2 = cv_metrics(cv_predictions$observed, cv_predictions$model_2),
  model_3 = cv_metrics(cv_predictions$observed, cv_predictions$model_3),
  .id = "model"
)

print(cv_results)

# ------------------------------------------------------------------------------
# 9. Conventional and heteroskedasticity-robust inference
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages(c("sandwich", "lmtest"))

library(sandwich)
library(lmtest)

# Conventional coefficient results.
conventional_results <- summary(model_3)$coefficients

# HC3 heteroskedasticity-robust covariance matrix.
model_3_hc3_vcov <- vcovHC(model_3, type = "HC3")

# Using the model's residual degrees of freedom for both comparisons.
model_3_hc3_test <- coeftest(
  model_3,
  vcov. = model_3_hc3_vcov,
  df = df.residual(model_3)
)

# Comparing the estimates, standard errors, and p-values.
inference_comparison <- data.frame(
  term = rownames(conventional_results),
  estimate = conventional_results[, "Estimate"],
  conventional_se = conventional_results[, "Std. Error"],
  conventional_p = conventional_results[, "Pr(>|t|)"],
  hc3_se = model_3_hc3_test[, "Std. Error"],
  hc3_p = model_3_hc3_test[, "Pr(>|t|)"],
  row.names = NULL
)

print(inference_comparison, row.names = FALSE)

# Calculating 95% HC3 confidence intervals using the same t reference.

critical_value <- qt(0.975, df = df.residual(model_3))

hc3_intervals <- data.frame(
  term = names(coef(model_3)),
  estimate = unname(coef(model_3)),
  hc3_se = unname(model_3_hc3_test[, "Std. Error"]),
  lower_95 = unname(
    coef(model_3) -
      critical_value * model_3_hc3_test[, "Std. Error"]
    ),
  upper_95 = unname(
    coef(model_3) +
      critical_value * model_3_hc3_test[, "Std. Error"]
  ),
  hc3_p = unname(model_3_hc3_test[, "Pr(>|t|)"])
)

print(hc3_intervals, row.names = FALSE)

# ------------------------------------------------------------------------------
# 10. Inspecting unusual municipalities and Clarington
# ------------------------------------------------------------------------------

# Selecting the top three Cook's-distance observations.
top_3_ids <- top_3_influential$dguid

# Selecting observations with impossible in-sample fitted shares.
outside_range_ids <- diagnostic_table |>
  filter(outside_range) |>
  pull(dguid)

# Clarington's 2021 census geographic identifier.
clarington_id <- "2021A00053518017"

# Combine identifiers without duplicates.
review_ids <- unique(c(
  top_3_ids,
  outside_range_ids,
  clarington_id))

municipality_review <- diagnostic_table |>
  filter(dguid %in% review_ids) |>
  mutate(
    review_reason = case_when(
      dguid == clarington_id ~ "Market of interest",
      dguid %in% top_3_ids & outside_range ~
        "Top 3 Cook's distance; fitted share outside range",
      dguid %in% top_3_ids ~ "Top 3 Cook's distance",
      outside_range ~ "Fitted share outside range",
      TRUE ~ "Other"
    )
  ) |>
  select(
    geo,
    dguid,
    review_reason,
    population_2021,
    senior_households,
    senior_renter_households,
    senior_renter_share,
    age65_share,
    median_aftertax_income,
    density,
    fitted_share,
    residual,
    std_residual,
    leverage,
    cooks_distance,
    data_quality_flag,
    tnr_sf,
    tnr_lf
  ) |>
  arrange(desc(cooks_distance))

print(
  municipality_review,
  n = Inf,
  width = Inf)

# ------------------------------------------------------------------------------
# 11. Exporting regression results and diagnostics
# ------------------------------------------------------------------------------

library(ggplot2)

# 11A. Creating the model tables.

# Model fit summary: all models use the same observations.
model_fit_table <- data.frame(
  model = c("Model 1", "Model 2", "Model 3"),
  n = c(nobs(model_1), nobs(model_2), nobs(model_3)),
  r_squared = c(
    summary(model_1)$r.squared,
    summary(model_2)$r.squared,
    summary(model_3)$r.squared
  ),
  adjusted_r_squared = c(
    summary(model_1)$adj.r.squared,
    summary(model_2)$adj.r.squared,
    summary(model_3)$adj.r.squared
  ),
  residual_standard_error = c(
    summary(model_1)$sigma,
    summary(model_2)$sigma,
    summary(model_3)$sigma
  )
)

print(model_fit_table)

# Helper function: extracting conventional results for one model.
extract_coefficients <- function(model, model_name) {
  model_summary <- summary(model)$coefficients
  model_ci <- confint(model)
  data.frame(
    model = model_name,
    term = rownames(model_summary),
    estimate = model_summary[, "Estimate"],
    std_error = model_summary[, "Std. Error"],
    t_statistic = model_summary[, "t value"],
    p_value = model_summary[, "Pr(>|t|)"],
    lower_95 = model_ci[, 1],
    upper_95 = model_ci[, 2],
    row.names = NULL
  )
}

model_coefficients <- bind_rows(
  extract_coefficients(model_1, "Model 1"),
  extract_coefficients(model_2, "Model 2"),
  extract_coefficients(model_3, "Model 3")
)

print(model_coefficients, row.names = FALSE)

# 11B. Exporting the tables.

# Conventional coefficients for all three models.
write_csv(
  model_coefficients,
  file.path(regression_output_dir, "model_coefficients_conventional.csv")
)

# Model 3: conventional versus HC3 inference.
write_csv(
  inference_comparison,
  file.path(regression_output_dir, "model_3_inference_comparison.csv")
)

# Model 3: HC3 confidence intervals.
write_csv(
  hc3_intervals,
  file.path(regression_output_dir, "model_3_hc3_intervals.csv")
)

# In-sample model fit.
write_csv(
  model_fit_table,
  file.path(regression_output_dir, "model_fit_summary.csv")
)

# Cross-validation results.
write_csv(
  cv_results,
  file.path(regression_output_dir, "cross_validation_results.csv")
)

# Predictor multicollinearity.
write_csv(
  vif_results,
  file.path(regression_output_dir, "vif_results.csv")
)

# Coefficient sensitivity.
write_csv(
  sensitivity_comparison,
  file.path(regression_output_dir, "sensitivity_comparison.csv")
)

# Municipality-level review and diagnostics.
write_csv(
  municipality_review,
  file.path(regression_output_dir, "municipality_review.csv")
)

write_csv(
  diagnostic_table,
  file.path(regression_output_dir, "model_3_diagnostics_all.csv")
)

# Held-out predictions make the cross-validation results auditable.
write_csv(
  cv_predictions,
  file.path(regression_output_dir, "cross_validation_predictions.csv")
)

# 11C. Exporting the figures

# Shared source and note for regression figures.
regression_source <- paste(
  "Source: Statistics Canada, 2021 Census of Population,",
  "Table 98-10-0232-01 and Census Profile 98-401-X2021021;",
  "author's calculations."
)

# Figure 1: observed versus in-sample fitted renter shares.
plot_observed_fitted <- ggplot(
  diagnostic_table, aes(x = fitted_share, y = senior_renter_share)
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    colour = "darkorange3",
    linewidth = 0.8
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7,
    size = 2
  ) +
  geom_point(
    data = diagnostic_table |>
      filter(dguid == clarington_id),
    colour = "indianred",
    size = 3.5
  ) +
  labs(
    title = "Observed and Fitted Senior-Maintainer Renter Shares",
    subtitle = "Model 3: Ontario census subdivisions, 2021",
    x = "In-sample fitted renter share (%)",
    y = "Observed renter share (%)",
    caption = paste(
      "Note: Each point is one census subdivision; Clarington is red.",
      "\nThe diagonal represents an exact fit. Values are in-sample;",
      "some fitted shares are below zero.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_observed_fitted

ggsave(
  filename = file.path(
    regression_output_dir,
    "01_model_3_observed_vs_fitted.png"
  ),
  plot = plot_observed_fitted,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# Figure 2: residuals versus in-sample fitted values.
plot_residuals_fitted <- ggplot(
  diagnostic_table, aes(x = fitted_share, y = residual)
  ) +
  geom_hline(
    yintercept = 0,
    colour = "darkorange3",
    linewidth = 0.8
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7,
    size = 2
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "indianred",
    linewidth = 0.8
  ) +
  labs(
    title = "Model 3 Residuals",
    subtitle = "Ontario census subdivisions, 2021",
    x = "In-sample fitted renter share (%)",
    y = "Residual: observed minus fitted (percentage points)",
    caption = paste(
      "Note: Each point is one census subdivision.",
      "The red curve is a smoothed diagnostic guide.",
      "\nResiduals above zero indicate observed shares",
      "greater than fitted shares.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_residuals_fitted

ggsave(
  filename = file.path(
    regression_output_dir,
    "02_model_3_residuals_vs_fitted.png"
  ),
  plot = plot_residuals_fitted,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)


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

# ------------------------------------------------------------------------------
# 12. Functional-form checks
# ------------------------------------------------------------------------------

# Residuals against each predictor.
plot_residuals_age <- ggplot(
  diagnostic_table, aes(x = age65_share, y = residual)
  ) +
  geom_hline(yintercept = 0, colour = "darkorange3") +
  geom_point(colour = "darkslategray4", alpha = 0.7) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "indianred"
  ) +
  labs(
    title = "Residuals vs. Population Aged 65+",
    x = "Population aged 65+ (%)",
    y = "Residual (percentage points)",
    caption = paste(
      "Note: Each point represents one Ontario census subdivision.",
      "The red curve is a smoothed diagnostic guide.",
      "\nResiduals are observed minus fitted renter shares,",
      "measured in percentage points.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

plot_residuals_income <- ggplot(
  diagnostic_table, aes(x = income_10k, y = residual)
  ) +
  geom_hline(yintercept = 0, colour = "darkorange3") +
  geom_point(colour = "darkslategray4", alpha = 0.7) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "indianred"
  ) +
  labs(
    title = "Residuals vs. Median Household Income",
    x = "Median after-tax household income ($10,000s)",
    y = "Residual (percentage points)",
    caption = paste(
      "Note: Each point represents one Ontario census subdivision.",
      "The red curve is a smoothed diagnostic guide.",
      "\nResiduals are observed minus fitted renter shares,",
      "measured in percentage points.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

plot_residuals_density <- ggplot(
  diagnostic_table, aes(x = log_density, y = residual)
  ) +
  geom_hline(yintercept = 0, colour = "darkorange3") +
  geom_point(colour = "darkslategray4", alpha = 0.7) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "indianred"
  ) +
  labs(
    title = "Residuals vs. Log Population Density",
    x = "ln(1 + population density)",
    y = "Residual (percentage points)",
    caption = paste(
      "Note: Each point represents one Ontario census subdivision.",
      "The red curve is a smoothed diagnostic guide.",
      "\nResiduals are observed minus fitted renter shares,",
      "measured in percentage points.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

plot_residuals_age
plot_residuals_income
plot_residuals_density

# Saving the plots.
ggsave(
  file.path(regression_output_dir, "03_residuals_vs_age.png"),
  plot_residuals_age,
  width = 9, height = 6, units = "in", dpi = 600
)

ggsave(
  file.path(regression_output_dir, "04_residuals_vs_income.png"),
  plot_residuals_income,
  width = 9, height = 6, units = "in", dpi = 600
)

ggsave(
  file.path(regression_output_dir, "05_residuals_vs_log_density.png"),
  plot_residuals_density,
  width = 9, height = 6, units = "in", dpi = 600
)

# ------------------------------------------------------------------------------
# 13. Fractional logit sensitivity model
# ------------------------------------------------------------------------------

# Converting the percentage outcome to a fraction.
fractional_data <- model_data |>
  mutate(renter_fraction = senior_renter_share / 100)

# Verifying that every outcome is within the valid range.
stopifnot(all(fractional_data$renter_fraction >= 0),
          all(fractional_data$renter_fraction <= 1))

# Fitting the fractional-response model.
fractional_model <- glm(
  renter_fraction ~ age65_share + income_10k + log_density,
  data = fractional_data,
  family = quasibinomial(link = "logit")
)

# Stop if the full-sample fractional model did not converge.
if(!isTRUE(fractional_model$converged)) {
  stop("The full-sample fractional model did not converge.")
}

cat(
  "Full-sample fractional model converged in",
  fractional_model$iter,
  "iterations.\n"
)

summary(fractional_model)

# HC3 robust covariance matrix for the fractional model.
fractional_hc3_vcov <- sandwich::vcovHC(
  fractional_model,
  type = "HC3"
)

fractional_hc3_results <- lmtest::coeftest(
  fractional_model,
  vcov. = fractional_hc3_vcov,
  df = Inf
)

fractional_hc3_results

# Comparing fitted shares.
# Attached fitted shares in percentage units.
fractional_comparison <- model_data |>
  mutate(ols_fitted = fitted(model_3),
         fractional_fitted = 100 * predict(
           fractional_model,
           type = "response"
         ),
         fitted_difference = fractional_fitted - ols_fitted)

# Checking key municipalities. 
fractional_comparison |>
  filter(geo %in% c("Clarington", "Mono", "Puslinch")) |>
  select(
    geo,
    senior_renter_share,
    ols_fitted,
    fractional_fitted,
    fitted_difference
  ) |>
  print(width = Inf)

# Checking the range of fractional fitted shares.
range(fractional_comparison$fractional_fitted)

# Comparing held-out predictions using the existing folds.
# Matching the existing fold assignments to the model data.
fractional_cv_data <- model_data |>
  left_join(
    cv_predictions |>
      select(dguid, fold),
    by = "dguid"
  )

# Confirming that the join preserved one observation per municipality.
stopifnot(
  nrow(fractional_cv_data) == nrow(model_data),
  !anyDuplicated(fractional_cv_data$dguid),
  !anyNA(fractional_cv_data$fold)
)

fractional_cv_data <- fractional_cv_data |>
  mutate(
    renter_fraction = senior_renter_share / 100,
    fractional_prediction = NA_real_
  )

# Refit using the same ten training/test splits.
for(i in sort(unique(fractional_cv_data$fold))) {
  
  train_data <- fractional_cv_data |>
    filter(fold != i)
  
  test_data <- fractional_cv_data |>
    filter(fold == i)
  
  fold_model <- glm(
    renter_fraction ~ age65_share + income_10k + log_density,
    data = train_data,
    family = quasibinomial(link = "logit")
  )
  
  # Stop before using predictions if this fold did not converge.
  if(!isTRUE(fold_model$converged)) {
    stop(paste("Fractional model did not converge for fold",
               i))
  }
  
  fractional_cv_data$fractional_prediction[
    fractional_cv_data$fold == i
  ] <- 100 * predict(
    fold_model,
    newdata = test_data,
    type = "response"
  )
}

# Summarize held-out errors.
fractional_cv_results <- data.frame(
  model = "fractional_logit",
  RMSE = sqrt(mean(
    (fractional_cv_data$senior_renter_share -
       fractional_cv_data$fractional_prediction)^2
  )),
  MAE = mean(abs(
    fractional_cv_data$senior_renter_share -
      fractional_cv_data$fractional_prediction
  )),
  outside_0_100 = sum(
    fractional_cv_data$fractional_prediction < 0 |
      fractional_cv_data$fractional_prediction > 100
  )
)

# Comparing to the previously calculated OLS results.
bind_rows(
  cv_results |>
    filter(model %in% c("baseline", "model_3")),
  fractional_cv_results
)

# Saving the results.
write_csv(
  fractional_comparison,
  file.path(regression_output_dir, "fractional_fitted_comparison.csv")
)

write_csv(
  fractional_cv_data |>
    select(
      geo, dguid, fold,
      senior_renter_share,
      fractional_prediction
    ),
  file.path(regression_output_dir, "fractional_cv_predictions.csv")
)

write_csv(
  fractional_cv_results,
  file.path(regression_output_dir, "fractional_cv_results.csv")
)

# Creating a table of fractional-logit HC3 results.
# Coefficients and intervals are on the log-odds scale.
fractional_hc3_table <- data.frame(
  term = rownames(fractional_hc3_results),
  
  estimate = fractional_hc3_results[, "Estimate"],
  hc3_se = fractional_hc3_results[, "Std. Error"],
  z_statistic = fractional_hc3_results[, "z value"],
  p_value = fractional_hc3_results[, "Pr(>|z|)"],
  
  lower_95 = fractional_hc3_results[, "Estimate"] -
    qnorm(0.975) * fractional_hc3_results[, "Std. Error"],
  
  upper_95 = fractional_hc3_results[, "Estimate"] +
    qnorm(0.975) * fractional_hc3_results[, "Std. Error"],
  
  row.names = NULL
)

print(fractional_hc3_table, row.names = FALSE)

write_csv(
  fractional_hc3_table,
  file.path(
    regression_output_dir,
    "fractional_hc3_coefficients.csv"
  )
)

# ------------------------------------------------------------------------------
# 14. Geographic-dependence preparation
# ------------------------------------------------------------------------------

model_data |>
  select(dguid, geo, geo_name) |>
  head(15) |>
  print(width = Inf)

# Confirming that each subdivision identifier is unique.
sum(duplicated(model_data$dguid))

# Paused the geographic inference here until regional mapping is verified.
# The intended check is to join it by dguid, summarize residuals by region,
# and assess whether a clustered-standard-error comparison is defensible.

# Verified StatsCan specification regarding the structure of a seven-digit
# subdivision code, consisting of:
## 1. Two-digit province/territory code;
## 2. Two-digit census division code;
## 3. Three-digit subdivision code.
# Therefore, the first four digits of the seven-digit CSD code identify the
# census division. 
# For Claringon:
## DGUID: 2021A00053518017
## CSD code: 3518017
## Census division: 3518
# This provides a sensible way to derive the division code without relying on
# municipality names. For named divisions and a full audit, I can compare those
# derived codes against the 2021 StatsCan geographic attribute file or 
# GeoSuite/SGC 2021 crosswalk, matching the seven-digit CSD code and four-digit
# CD code.
# Further methodological details will be recorded in research notes and/or the
# finalized report.

# 14A. Deriving candidate CSD and census-division codes.

# Verifying the expected 2021 Ontario CSD DGUID format.
stopifnot(
  all(grepl("^2021A000535[0-9]{5}$", model_data$dguid))
)

geo_check <- diagnostic_table |>
  mutate(
    csd_uid = substr(dguid, nchar(dguid) - 6, nchar(dguid)),
    cd_uid = substr(csd_uid, 1, 4)
  )

# Checking Clarington.
geo_check |>
  filter(geo == "Clarington") |>
  select(geo, dguid, csd_uid, cd_uid)

# Inspecting the number and sizes of proposed divisions.
geo_check |>
  count(cd_uid, name = "n_subdivisions") |>
  arrange(n_subdivisions) |>
  print(n = Inf)

# 14B. Verifying the codes against the 2021 geographic crosswalk.

# The Geographic Attribute File is at dessemination-block level.
# Selecting only the fields needed to construct the crosswalk.

geographic_attribute_path <- file.path(
  "raw_data",
  "2021_92-151_X.csv"
)

stopifnot(file.exists(geographic_attribute_path))

geographic_attributes <- read_csv(
  geographic_attribute_path,
  
  col_select = c(
  PRUID_PRIDU,
  CSDUID_SDRIDU,
  CSDDGUID_SDRIDUGD,
  CSDNAME_SDRNOM,
  CDUID_DRIDU,
  CDNAME_DRNOM
  ),
  
  # Preserve geographic codes and leading zeroes.
  col_types = cols(
    .default = col_character()
  ),
  
  show_col_types = FALSE
)

# Retain Ontario and reduce the block-level records to distinct
# subdivision/division combinations.

ontario_crosswalk <- geographic_attributes |>
  filter(PRUID_PRIDU == "35") |>
  distinct(
    CSDUID_SDRIDU,
    CSDDGUID_SDRIDUGD,
    CSDNAME_SDRNOM,
    CDUID_DRIDU,
    CDNAME_DRNOM
  ) |>
  rename(
    csd_uid = CSDUID_SDRIDU,
    official_csd_dguid = CSDDGUID_SDRIDUGD,
    official_csd_name = CSDNAME_SDRNOM,
    official_cd_uid = CDUID_DRIDU,
    official_cd_name = CDNAME_DRNOM
  )

# Inspecting crosswalk size.
nrow(ontario_crosswalk)
n_distinct(ontario_crosswalk$csd_uid)

# Identifying subdivisions with more than one distinct combination of the
# selected geography fields.

crosswalk_conflicts <- ontario_crosswalk |>
  count(csd_uid, name = "n_crosswalk_rows") |>
  filter(n_crosswalk_rows > 1)

print(crosswalk_conflicts, n = Inf)

# Stop rather than join an ambiguous crosswalk.
if(nrow(crosswalk_conflicts) > 0) {
  stop("Some subdivision codes have multiple crosswalk records. ",
       "Inspect crosswalk_conflicts before proceeding.")
}

# Verifying the expected structure before joining.
stopifnot(
  !anyNA(ontario_crosswalk$csd_uid),
  !anyDuplicated(ontario_crosswalk$csd_uid)
)

# Joining the official crosswalk to the model diagnostics.
geo_verified <- geo_check |>
  left_join(
    ontario_crosswalk,
    by = "csd_uid"
  )

# Ensuring that the join did not add or remove model observations.
stopifnot(
  nrow(geo_verified) == nrow(geo_check),
  !anyDuplicated(geo_verified$dguid)
)

# Inspecting unmatched model subdivisions.
geo_unmatched <- geo_verified |>
  filter(is.na(official_cd_uid)) |>
  select(
    geo,
    dguid,
    csd_uid,
    cd_uid
  )

print(geo_unmatched, n = Inf, width = Inf)

# Inspecting disagreements between derived and official identifiers.
geo_mismatches <- geo_verified |>
  filter(
    !is.na(official_cd_uid) &
      (
        is.na(official_csd_dguid) |
          dguid != official_csd_dguid |
          cd_uid != official_cd_uid
      )
  ) |>
  select(
    geo,
    dguid,
    official_csd_dguid,
    csd_uid,
    cd_uid,
    official_cd_uid,
    official_cd_name
  )

print(geo_mismatches, n = Inf, width = Inf)

# Do not proceed with geographic inference if verification fails.
if(nrow(geo_unmatched) > 0 || nrow(geo_mismatches) > 0) {
  stop("Geographic crosswalk verification failed. ",
       "Inspect geo_unmatched and geo_mismatches.")
}

# Spot-check for Clarington.
geo_verified |>
  filter(geo == "Clarington") |>
  select(
    geo,
    dguid,
    csd_uid,
    official_csd_dguid,
    official_csd_name,
    cd_uid,
    official_cd_uid,
    official_cd_name
  ) |>
  print(width = Inf)

# Exporting the verified mapping for all model observations.
write_csv(
  geo_verified |>
    select(
      geo,
      dguid,
      csd_uid,
      official_csd_dguid,
      official_csd_name,
      cd_uid,
      official_cd_uid,
      official_cd_name
    ),
  file.path(
    regression_output_dir,
    "verified_csd_to_cd_crosswalk.csv"
  )
)

# 14C. Summarizing Model 3 residuals by census division.

# Each residual is observed renter share minus the fitted share.
# Positive mean residual: Model 3 underpredicts on average within the sampled
# subdivisions of that division.

regional_residuals_model_3 <- geo_verified |>
  group_by(
    official_cd_uid,
    official_cd_name
  ) |>
  summarise(
    n_subdivisions = n(),
    
    mean_residual = mean(residual),
    median_residual = median(residual),
    
    # A standard deviation requires at least two observations.
    sd_residual = if (n() > 1) sd(residual) else NA_real_,
    
    min_residual = min(residual),
    max_residual = max(residual),
    
    positive_residuals = sum(residual > 0),
    
    .groups = "drop"
  ) |>
  arrange(desc(abs(mean_residual)))

# Inspecting the full table.
print(
  regional_residuals_model_3,
  n = Inf,
  width = Inf
)

# Inspecting Durham separately.
regional_residuals_model_3 |>
  filter(official_cd_uid == "3518") |>
  print(width = Inf)

# Summarizing the number and sizes of census-division clusters.
cluster_size_summary <- regional_residuals_model_3 |>
  summarise(
    n_census_divisions = n(),
    n_singleton_divisions = sum(n_subdivisions == 1),
    min_cluster_size = min(n_subdivisions),
    median_cluster_size = median(n_subdivisions),
    max_cluster_size = max(n_subdivisions)
  )

print(cluster_size_summary)

# Exporting both tables.
write_csv(
  regional_residuals_model_3,
  file.path(
    regression_output_dir,
    "model_3_residuals_by_census_division.csv"
  )
)

write_csv(
  cluster_size_summary,
  file.path(
    regression_output_dir,
    "census_division_cluster_size_summary.csv"
  )
)


# 14D. Census-division-clustered inference: Model 3
# Install once if needed:
# install.packages("clubSandwich")
if(!requireNamespace("clubSandwich", quietly = TRUE)) {
  stop("Package 'clubSandwich' is required for Step 14D. ",
       "Install it with install.packages('clubSandwich').")
}

library(clubSandwich)

# Verifying that model_data and geo_verified have the same municipalities in
# the same order.

stopifnot(
  nrow(model_data) == nobs(model_3),
  nrow(geo_verified) == nobs(model_3),
  
  identical(
    as.character(model_data$dguid),
    as.character(geo_verified$dguid)
  ),
  
  !anyNA(geo_verified$official_cd_uid)
)

# Cluster labels correspond to the rows used in model_3.
model_3_clusters <- geo_verified$official_cd_uid

# Confirming the number of clusters.
length(unique(model_3_clusters))

# Cluster-robust covariance matrix with the CR2 adjustment.

model_3_cr2_vcov <- clubSandwich::vcovCR(
  model_3,
  cluster = model_3_clusters,
  type = "CR2"
)

# Satterthwaite-adjusted coefficient tests.

model_3_cr2_tests <- clubSandwich::coef_test(
  model_3,
  vcov = model_3_cr2_vcov,
  test = "Satterthwaite"
)

# Satterthwaite-adjusted 95% confidence intervals.
model_3_cr2_intervals <- clubSandwich::conf_int(
  model_3,
  vcov = model_3_cr2_vcov,
  test = "Satterthwaite",
  level = 0.95
)

print(model_3_cr2_tests)
print(model_3_cr2_intervals)

# Exporting the CR2 results alongside the existing HC3 comparison.
# In order to avoid relying on printed row names being preserved, I explicitly
# added a `term` column.

# Converting the CR2 outputs to ordinary data frames.
model_3_cr2_tests_table <- as.data.frame(
  model_3_cr2_tests
)

model_3_cr2_intervals_table <- as.data.frame(
  model_3_cr2_intervals
)

# Preserving coefficient names explicitly.
model_3_cr2_tests_table$term <- rownames(
  model_3_cr2_tests_table
)

model_3_cr2_intervals_table$term <- rownames(
  model_3_cr2_intervals_table
)

# Removing row names from the exported tables.
rownames(model_3_cr2_tests_table) <- NULL
rownames(model_3_cr2_intervals_table) <- NULL

# Ensuring the coefficient labels are usable.
stopifnot(
  !anyDuplicated(model_3_cr2_tests_table$term),
  !anyDuplicated(model_3_cr2_intervals_table$term),
  
  setequal(
    model_3_cr2_tests_table$term,
    names(coef(model_3))
  ),
  
  setequal(
    model_3_cr2_intervals_table$term,
    names(coef(model_3))
  )
)

# Placing the term column first.
model_3_cr2_tests_table <- model_3_cr2_tests_table |>
  select(term, everything())

model_3_cr2_intervals_table <- model_3_cr2_intervals_table |>
  select(term, everything())

# Exporting.
write_csv(
  model_3_cr2_tests_table,
  file.path(
    regression_output_dir,
    "model_3_cluster_cr2_tests.csv"
  )
)

write_csv(
  model_3_cr2_intervals_table,
  file.path(
    regression_output_dir,
    "model_3_cluster_cr2_intervals.csv"
  )
)

# ------------------------------------------------------------------------------
# 15. Clarington and nearby municipalities
# ------------------------------------------------------------------------------

local_municipalities <- c(
  "Clarington",
  "Oshawa",
  "Whitby",
  "Ajax",
  "Pickering",
  "Scugog",
  "Uxbridge",
  "Brock",
  "Port Hope",
  "Cobourg"
)

local_comparison <- diagnostic_table |>
  filter(geo %in% local_municipalities) |>
  select(
    geo,
    dguid,
    population_2021,
    senior_households,
    age65_share,
    median_aftertax_income,
    density,
    senior_renter_share,
    fitted_share,
    residual,
    data_quality_flag
  ) |>
  arrange(geo)

print(local_comparison, n = Inf, width = Inf)

# Identifying requested municipalities absent from the model sample.
setdiff(local_municipalities, local_comparison$geo)

# Checking whether Clarington's individual predictors lie inside the model
# sample's ranges.

# Clarington's predictor values.
clarington_values <- model_data |>
  filter(geo == "Clarington") |>
  select(
    geo,
    age65_share,
    median_aftertax_income,
    density,
    log_density
  )

print(clarington_values, width = Inf)

# Sample ranges for the same variables.
model_data |>
  summarise(
    age_min = min(age65_share),
    age_max = max(age65_share),
    income_min = min(median_aftertax_income),
    income_max = max(median_aftertax_income),
    density_min = min(density),
    density_max = max(density),
    log_density_min = min(log_density),
    log_density_max = max(log_density)
  ) |>
  print(width = Inf)

# Saving the comparison.
write_csv(
  local_comparison,
  file.path(regression_output_dir, "local_municipality_comparison.csv")
)

# ------------------------------------------------------------------------------
# 16. Quadratic-income sensitivity check
# ------------------------------------------------------------------------------

# 16A. Fitting the sensitivity model.

# Fitting the same model with an additional squared-income term.
# I() calculates income_10k squared within the formula.

model_3_income_quad <- lm(senior_renter_share ~ age65_share +
    income_10k + I(income_10k^2) + log_density,
    data = model_data
)

summary(model_3_income_quad)

# HC3 inference for the sensitivity model.
income_quad_hc3 <- lmtest::coeftest(
  model_3_income_quad,
  vcov. = sandwich::vcovHC(
    model_3_income_quad,
    type = "HC3"
  ),
  df = df.residual(model_3_income_quad)
)

print(income_quad_hc3)

# 16B. Comparing residuals against income.

# Keeping the original observations and attaching residuals from both models.
income_quad_diagnostics <- model_data |>
  mutate(
    original_fitted = fitted(model_3),
    original_residual = residuals(model_3),
    
    quadratic_fitted = fitted(model_3_income_quad),
    quadratic_residual = residuals(model_3_income_quad)
  )

# Residual plot for the quadratic-income model.
plot_quad_residuals_income <- ggplot(
  income_quad_diagnostics, aes(x = income_10k, y = quadratic_residual)
  ) +
  geom_hline(
    yintercept = 0,
    colour = "darkorange3"
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    colour = "indianred"
  ) +
  labs(
    title = "Quadratic-Income Model: Residuals vs. Income",
    x = "Median after-tax household income ($10,000s)",
    y = "Residual (percentage points)",
    caption = paste(
      "Note: Each point represents one Ontario census subdivision.",
      "The red curve is a smoothed diagnostic guide.",
      "\nResiduals are observed minus fitted renter shares,",
      "measured in percentage points.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_quad_residuals_income

ggsave(
  filename = file.path(
    regression_output_dir,
    "06_quadratic_model_residuals_vs_income.png"
  ),
  plot = plot_quad_residuals_income,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 16C. Comparing held-out predictions using the same folds.

# Attaching the original fold assignments and OLS predictions.

income_quad_cv <- model_data |>
  left_join(
    cv_predictions |>
      select(
        dguid,
        fold,
        original_prediction = model_3
      ),
    by = "dguid"
  ) |>
  mutate(
    quadratic_prediction = NA_real_
  )

# Checking the join before fitting.
stopifnot(
  nrow(income_quad_cv) == nrow(model_data),
  !anyDuplicated(income_quad_cv$dguid),
  !anyNA(income_quad_cv$fold),
  !anyNA(income_quad_cv$original_prediction)
)

# Fit on nine folds and predict the held-out fold.

for (i in sort(unique(income_quad_cv$fold))) {
  
  train_data <- income_quad_cv |>
    filter(fold != i)
  
  test_data <- income_quad_cv |>
    filter(fold == i)
  
  fold_quad_model <- lm(
    senior_renter_share ~ age65_share +
      income_10k + I(income_10k^2) +
      log_density,
    data = train_data
  )
  
  income_quad_cv$quadratic_prediction[
    income_quad_cv$fold == i
  ] <- predict(
    fold_quad_model,
    newdata = test_data
  )
}

# Confirm that all held-out predictions were produced.
stopifnot(
  !anyNA(income_quad_cv$quadratic_prediction),
  all(is.finite(income_quad_cv$quadratic_prediction))
)

# Calculating comparable metrics.
# Helper for pooled held-out error measures.
income_cv_metrics <- function(observed, predicted) {
  data.frame(
    RMSE = sqrt(mean((observed - predicted)^2)),
    MAE = mean(abs(observed - predicted)),
    outside_0_100 = sum(
      predicted < 0 | predicted > 100)
  )
}

income_quad_cv_results <- bind_rows(
  model_3 = income_cv_metrics(
    income_quad_cv$senior_renter_share,
    income_quad_cv$original_prediction
  ),
  
  model_3_quadratic_income = income_cv_metrics(
    income_quad_cv$senior_renter_share,
    income_quad_cv$quadratic_prediction
  ),
  
  .id = "model"
)

print(income_quad_cv_results)

# Checking Clarington's held-out predictions.
income_quad_cv |>
  filter(geo == "Clarington") |>
  select(
    geo,
    fold,
    senior_renter_share,
    original_prediction,
    quadratic_prediction
  ) |>
  print(width = Inf)

# 16D. Saving the tables.
# Saving municipality-level fitted values and residuals.
write_csv(
  income_quad_diagnostics |>
    select(
      geo,
      dguid,
      senior_renter_share,
      income_10k,
      original_fitted,
      original_residual,
      quadratic_fitted,
      quadratic_residual
    ),
  file.path(
    regression_output_dir,
    "income_quadratic_diagnostics.csv")
)

# Saving held-out predictions.
write_csv(
  income_quad_cv |>
    select(
      geo,
      dguid,
      fold,
      senior_renter_share,
      original_prediction,
      quadratic_prediction
    ),
  file.path(
    regression_output_dir,
    "income_quadratic_cv_predictions.csv")
)

# Saving the pooled comparison.
write_csv(
  income_quad_cv_results,
  file.path(
    regression_output_dir,
    "income_quadratic_cv_results.csv")
)

# Creating a table of quadratice-model HC3 results.
# It uses the same residual degrees of freedom as income_quad_hc3.

income_quad_df <- df.residual(model_3_income_quad)

income_quad_critical <- qt(0.975, df = income_quad_df)

income_quad_hc3_table <- data.frame(
  term = rownames(income_quad_hc3),
  
  estimate = income_quad_hc3[, "Estimate"],
  hc3_se = income_quad_hc3[, "Std. Error"],
  t_statistic = income_quad_hc3[, "t value"],
  p_value = income_quad_hc3[, "Pr(>|t|)"],
  
  lower_95 = income_quad_hc3[, "Estimate"] -
    income_quad_critical * income_quad_hc3[, "Std. Error"],
  
  upper_95 = income_quad_hc3[, "Estimate"] +
    income_quad_critical * income_quad_hc3[, "Std. Error"],
  
  row.names = NULL
)

print(income_quad_hc3_table, row.names = FALSE)

write_csv(
  income_quad_hc3_table,
  file.path(
    regression_output_dir,
    "income_quadratic_hc3_coefficients.csv")
)

# ------------------------------------------------------------------------------
# 17. Geographic sensitivity: quadratic-income model
# ------------------------------------------------------------------------------

# 17A. Joining quadratic-model residuals to the verified geography.

quadratic_geo <- geo_verified |>
  select(
    geo,
    dguid,
    official_cd_uid,
    official_cd_name
  ) |>
  left_join(
    income_quad_diagnostics |>
      select(
        dguid,
        quadratic_fitted,
        quadratic_residual
      ),
    by = "dguid"
  )

# Verifying the join and model-row alignment.
stopifnot(
  nrow(quadratic_geo) == nobs(model_3_income_quad),
  
  !anyDuplicated(quadratic_geo$dguid),
  !anyNA(quadratic_geo$official_cd_uid),
  !anyNA(quadratic_geo$quadratic_residual),
  
  identical(
    as.character(model_data$dguid),
    as.character(quadratic_geo$dguid)
  )
)

# 17B. Summarizing quadratic-model residuals by census division.

regional_residuals_quadratic <- quadratic_geo |>
  group_by(
    official_cd_uid,
    official_cd_name
  ) |>
  summarise(
    n_subdivisions = n(),
    
    mean_residual = mean(quadratic_residual),
    median_residual = median(quadratic_residual),
    
    sd_residual = if (n() > 1) {
      sd(quadratic_residual)
    } else {
      NA_real_
    },
    
    min_residual = min(quadratic_residual),
    max_residual = max(quadratic_residual),
    
    positive_residuals = sum(quadratic_residual > 0),
    
    .groups = "drop"
  ) |>
  arrange(desc(abs(mean_residual)))

print(
  regional_residuals_quadratic,
  n = Inf,
  width = Inf
)

# Inspecting Durham separately.
regional_residuals_quadratic |>
  filter(official_cd_uid == "3518") |>
  print(width = Inf)

# Creating a direct comparison of the mean residuals under the two models:
regional_model_comparison <- regional_residuals_model_3 |>
  select(
    official_cd_uid,
    official_cd_name,
    n_subdivisions,
    original_mean_residual = mean_residual
  ) |>
  left_join(
    regional_residuals_quadratic |>
      select(
        official_cd_uid,
        quadratic_mean_residual = mean_residual
      ),
    by = "official_cd_uid"
  ) |>
  mutate(
    change_in_mean_residual =
      quadratic_mean_residual - original_mean_residual
  ) |>
  arrange(desc(abs(original_mean_residual)))

print(
  regional_model_comparison,
  n = Inf,
  width = Inf
)

# Exporting.
write_csv(
  regional_residuals_quadratic,
  file.path(
    regression_output_dir,
    "quadratic_model_residuals_by_census_division.csv"
  )
)

write_csv(
  regional_model_comparison,
  file.path(
    regression_output_dir,
    "regional_residuals_model_comparison.csv"
  )
)

# 17C. Census-division-clustered inference for the quadratic-income model.

quadratic_clusters <- quadratic_geo$official_cd_uid

quadratic_cr2_vcov <- clubSandwich::vcovCR(
  model_3_income_quad,
  cluster = quadratic_clusters,
  type = "CR2"
)

quadratic_cr2_tests <- clubSandwich::coef_test(
  model_3_income_quad,
  vcov = quadratic_cr2_vcov,
  test = "Satterthwaite"
)

quadratic_cr2_intervals <- clubSandwich::conf_int(
  model_3_income_quad,
  vcov = quadratic_cr2_vcov,
  test = "Satterthwaite",
  level = 0.95
)

print(quadratic_cr2_tests)
print(quadratic_cr2_intervals)

# Preparing exports.
quadratic_cr2_tests_table <- as.data.frame(quadratic_cr2_tests)

quadratic_cr2_intervals_table <- as.data.frame(quadratic_cr2_intervals)

quadratic_cr2_tests_table$term <- rownames(quadratic_cr2_tests_table)

quadratic_cr2_intervals_table$term <- rownames(quadratic_cr2_intervals_table)

rownames(quadratic_cr2_tests_table) <- NULL
rownames(quadratic_cr2_intervals_table) <- NULL

stopifnot(
  !anyDuplicated(quadratic_cr2_tests_table$term),
  !anyDuplicated(quadratic_cr2_intervals_table$term),
  
  setequal(
    quadratic_cr2_tests_table$term,
    names(coef(model_3_income_quad))
  ),
  
  setequal(
    quadratic_cr2_intervals_table$term,
    names(coef(model_3_income_quad))
  )
)

quadratic_cr2_tests_table <- quadratic_cr2_tests_table |>
  select(term, everything())

quadratic_cr2_intervals_table <- quadratic_cr2_intervals_table |>
  select(term, everything())

# Saving:
# Primarily for comparing against the existing 
# `income_quadratic_hc3_coefficients.csv`
write_csv(
  quadratic_cr2_tests_table,
  file.path(
    regression_output_dir,
    "quadratic_model_cluster_cr2_tests.csv"
  )
)

write_csv(
  quadratic_cr2_intervals_table,
  file.path(
    regression_output_dir,
    "quadratic_model_cluster_cr2_intervals.csv"
  )
)

# ------------------------------------------------------------------------------
# 18. Influence sensitivity: quadratic-income model
# ------------------------------------------------------------------------------

# 18A. Identifying the quadratic model's influential observations.

# Confirming the model and data have matching observations.
stopifnot(nrow(model_data) == nobs(model_3_income_quad),
          !anyDuplicated(model_data$dguid))

# Attaching quadratic-model diagnostics to the model data.
quadratic_influence <- model_data |>
  mutate(
    quadratic_fitted = fitted(model_3_income_quad),
    quadratic_residual = residuals(model_3_income_quad),
    quadratic_std_residual = rstandard(model_3_income_quad),
    quadratic_leverage = hatvalues(model_3_income_quad),
    quadratic_cooks = cooks.distance(model_3_income_quad)
  ) |>
  arrange(desc(quadratic_cooks))

# Inspecting the ten largest Cook's distances.
quadratic_influence |>
  select(
    geo,
    dguid,
    senior_renter_share,
    quadratic_fitted,
    quadratic_residual,
    quadratic_std_residual,
    quadratic_leverage,
    quadratic_cooks,
    data_quality_flag
  ) |>
  head(10) |>
  print(width = Inf)

# Identifying the three largest Cook's distances.
quadratic_top_3 <- quadratic_influence |>
  slice_head(n = 3)

quadratic_top_3 |>
  select(
    geo,
    dguid,
    quadratic_cooks
  ) |>
  print(width = Inf)

# Saving the full diagnostics table and the selected cases.
write_csv(
  quadratic_influence,
  file.path(
    regression_output_dir,
    "quadratic_influence_all.csv"
  )
)

write_csv(
  quadratic_top_3,
  file.path(
    regression_output_dir,
    "quadratic_influence_top_3.csv"
  )
)

# 18B. Refitting without the three most-influential observations.

# Removing the three selected subdivisions for sensitivity analysis.
quadratic_no_top3_data <- model_data |>
  filter(!dguid %in% quadratic_top_3$dguid)

# Confirming that exactly three observations were removed.
stopifnot(nrow(quadratic_no_top3_data) == nrow(model_data) - 3)

# Refitting the same specification.
quadratic_no_top3 <- lm(senior_renter_share ~ age65_share + 
                          income_10k + I(income_10k^2) + log_density,
                        data = quadratic_no_top3_data)

# Comparing sample sizes.
c(full_sample = nobs(model_3_income_quad),
  no_top_3 = nobs(quadratic_no_top3))

# 18C. Comparing HC3 coefficients and intervals.
# This should create a long-format table with one row per coefficient per
# sample; saving both estimates and uncertainty, so as to compare them without
# relying on the console in my R environment.

# Extracting HC3 estimates and 95% confidence intervals for one linear model.

extract_hc3_table <- function(model, sample_name) {
  
  robust_test <- lmtest::coeftest(
    model,
    vcov. = sandwich::vcovHC(
      model,
      type = "HC3"
    ),
    df = df.residual(model)
  )
  
  critical_value <- qt(
    0.975,
    df = df.residual(model)
  )
  
  data.frame(
    sample = sample_name,
    n = nobs(model),
    
    term = rownames(robust_test),
    estimate = robust_test[, "Estimate"],
    hc3_se = robust_test[, "Std. Error"],
    t_statistic = robust_test[, "t value"],
    p_value = robust_test[, "Pr(>|t|)"],
    
    lower_95 = robust_test[, "Estimate"] -
      critical_value * robust_test[, "Std. Error"],
    
    upper_95 = robust_test[, "Estimate"] +
      critical_value * robust_test[, "Std. Error"],
    
    row.names = NULL
  )
}

# Comparing the full sample with the restricted sample.
quadratic_influence_hc3 <- bind_rows(
  extract_hc3_table(
    model_3_income_quad,
    "Full sample"
  ),
  
  extract_hc3_table(
    quadratic_no_top3,
    "Excluding top 3 Cook's distance"
  )
)

print(
  quadratic_influence_hc3,
  row.names = FALSE
)

write_csv(
  quadratic_influence_hc3,
  file.path(
    regression_output_dir,
    "quadratic_influence_hc3_comparison.csv"
  )
)

# 18D. Comparing the fitted income curves.
# The following code should create illustrative predictions across the full
# sample's observed income range, holding age share and log density fixed at
# their full-sample means.

# Creating an income grid across the observed sample range.
quadratic_income_grid <- data.frame(
  income_10k = seq(
    from = min(model_data$income_10k),
    to = max(model_data$income_10k),
    length.out = 100
  ),
  
  age65_share = mean(model_data$age65_share),
  log_density = mean(model_data$log_density)
)

# Predicting using both fitted models.
quadratic_income_grid <- quadratic_income_grid |>
  mutate(
    full_sample = predict(
      model_3_income_quad,
      newdata = quadratic_income_grid
    ),
    
    no_top_3 = predict(
      quadratic_no_top3,
      newdata = quadratic_income_grid
    ),
    
    difference = no_top_3 - full_sample
  )

# Inspecting the prediction differences.
summary(quadratic_income_grid$difference)

# Saving the curve values.
write_csv(
  quadratic_income_grid,
  file.path(
    regression_output_dir,
    "quadratic_influence_income_curve_data.csv"
  )
)

# Creating and exporting the figure.
plot_quadratic_influence <- ggplot(
  quadratic_income_grid, aes(x = income_10k)
  ) +
  geom_line(
    aes(
      y = full_sample,
      colour = "Full sample"
    ),
    linewidth = 0.9
  ) +
  geom_line(
    aes(
      y = no_top_3,
      colour = "Excluding top 3"
    ),
    linewidth = 0.9,
    linetype = "dashed"
  ) +
  scale_colour_manual(
    values = c(
      "Full sample" = "darkslategray4",
      "Excluding top 3" = "indianred"
    )
  ) +
  labs(
    title = "Quadratic Income Relationship: Influence Check",
    x = "Median after-tax household income ($10,000s)",
    y = "Fitted senior-maintainer renter share (%)",
    colour = "Model sample",
    
    caption = paste(
      "Note: Age share and log density are held at their",
      "full-sample means. Curves are fitted, not causal effects.",
      "\nThe dashed curve excludes the three observations",
      "with the largest quadratic-model Cook's distances.",
      "\n", regression_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_quadratic_influence

ggsave(
  filename = file.path(
    regression_output_dir,
    "07_quadratic_income_influence_comparison.png"
  ),
  plot = plot_quadratic_influence,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)
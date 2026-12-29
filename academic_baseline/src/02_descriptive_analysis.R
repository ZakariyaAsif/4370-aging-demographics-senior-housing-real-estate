# ADMS 4370 A (F26)
# Final Project
# Zakariya Asif
# Stage 2: Exploratory Data Analysis

# Importing finalized dataset from Stage 1: Data Preparation.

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
  col_types = cols( # Explicitly retaining data quality flag as text.
    data_quality_flag = col_character() 
  ),
  show_col_types = FALSE
)

# Shared source line for the EDA figures.
eda_source <- paste(
  "Source: Statistics Canada, 2021 Census of Population,",
  "Table 98-10-0232-01 and Census Profile 98-401-X2021021;",
  "author's calculations."
)

# Quick checks
dim(analysis_data)

sum(duplicated(analysis_data$dguid))

table(
  analysis_data$data_quality_flag,
  useNA = "ifany"
)

getwd()

# ------------------------------------------------------------------------------
# 1. Checking the analysis variables
# ------------------------------------------------------------------------------

# Variables for the planned regression analysis.
analysis_variables <- c(
  "senior_renter_share",
  "age65_share",
  "median_aftertax_income",
  "income_10k",
  "density",
  "log_density",
  "senior_households"
)

# Confirming that all expected variables exist.
stopifnot(all(
  analysis_variables %in% names(analysis_data))
)

# Checking missing values for each analysis variable.
sapply(analysis_data[analysis_variables],
       function(x) sum(is.na(x)))

# Range checks for the main variables.
summary(analysis_data[
  ,
  analysis_variables
])

# ------------------------------------------------------------------------------
# 2. Numerical summaries
# ------------------------------------------------------------------------------

# Function to calculate descriptive statistics for one variable.
describe_variable <- function(x) {
  data.frame(
    n = sum(!is.na(x)),
    missing = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    minimum = min(x, na.rm = TRUE),
    q1 = unname(quantile(x, 0.25, na.rm = TRUE)),
    q3 = unname(quantile(x, 0.75, na.rm = TRUE)),
    maximum = max(x, na.rm = TRUE),
    iqr = IQR(x, na.rm = TRUE)
  )
}

# Variables to include in the descriptive table.
summary_variables <- c(
  "senior_renter_share",
  "age65_share",
  "median_aftertax_income",
  "density",
  "log_density",
  "senior_households"
)

# Applying the function to each variable.
descriptive_summary <- do.call(
  rbind,
  lapply(
    summary_variables,
    function(variable_name) {
      result <- describe_variable(
        analysis_data[[variable_name]]
      )
      data.frame(
        variable = variable_name,
        result
      )
    }
  )
)

# Displaying the summary table for inspection.
print(descriptive_summary,
      row.names = FALSE)

# ------------------------------------------------------------------------------
# 3. Distribution of the response variable
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages("ggplot2")

library(ggplot2)

# Numerical summary
summary(analysis_data$senior_renter_share)

sd(analysis_data$senior_renter_share,
   na.rm = TRUE)

IQR(analysis_data$senior_renter_share,
    na.rm = TRUE)

# Histogram
plot_senior_renter_hist <- ggplot(
  analysis_data, aes(x = senior_renter_share)
  ) +
  geom_histogram(
    bins = 20,
    color = "white",
    fill = "darkslategray4"
  ) +
  labs(
    title = "Distribution of Senior-Maintainer Household Renter Shares",
    subtitle = "Ontario census subdivisions in the initial analysis sample",
    x = "Senior-maintainer renter households (%)",
    y = "Number of census subdivisions",
    caption = paste(
      "Note: Share of households with a primary maintainer aged 65+",
      "that rent; each census subdivision has equal weight.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, face = "bold"),
        plot.caption = element_text(hjust = 0, size = 8))

# Boxplot
plot_senior_renter_box <- ggplot(
  analysis_data, aes(y = senior_renter_share)
  ) +
  geom_boxplot(
    fill = "darkslategray3",
    colour = "black"
  ) +
  labs(
    title = "Senior-Maintainer Household Renter Shares",
    y = "Senior-maintainer renter households (%)",
    x = NULL,
    caption = paste(
      "Note: Share of households with a primary maintainer aged 65+",
      "that rent; each census subdivision has equal weight.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

# Identifying lowest and highest observations.
# Lowest observed senior-maintainer renter shares.
analysis_data |>
  arrange(senior_renter_share) |>
  select(
    geo,
    senior_households,
    senior_renter_households,
    senior_renter_share
  ) |>
  head(10)

# Highest observed senior-maintainer renter shares.
analysis_data |>
  arrange(desc(senior_renter_share)) |>
  select(
    geo,
    senior_households,
    senior_renter_households,
    senior_renter_share
  ) |>
  head(10)

# ------------------------------------------------------------------------------
# 4. Examining predictor distributions
# ------------------------------------------------------------------------------

# 4A. Distribution of population aged 65+

plot_65_plus_hist <- ggplot(
  analysis_data, aes(x = age65_share)
  ) +
  geom_histogram(
    bins = 20,
    colour = "white",
    fill = "darkslategray4"
  ) +
  labs(
    title = "Distribution of Population Aged 65 and Over",
    x = "Population aged 65+ (%)",
    y = "Number of census subdivisions",
    caption = paste(
      "Note: Percentage of each subdivision's total population",
      "aged 65 or over; each subdivision has equal weight.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

# 4B. Distribution of median household after-tax income

plot_med_household_income_hist <- ggplot(
  analysis_data, aes(x = income_10k)
  ) +
  geom_histogram(
    bins = 20,
    colour = "white",
    fill = "darkslategray4"
  ) +
  labs(
    title = "Distribution of Median Household After-Tax Income",
    subtitle = "2020 household income, by census subdivision",
    x = "Median after-tax household income ($10,000s)",
    y = "Number of census subdivisions",
    caption = paste(
      "Note: Median after-tax income of all households,",
      "not specifically senior households; 2020 income.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, face = "bold"),
        plot.caption = element_text(hjust = 0, size = 8))

# 4C. Distribution of population density

plot_pop_density_hist <- ggplot(
  analysis_data, aes(x = density)
  ) +
  geom_histogram(
    bins = 25,
    colour = "white",
    fill = "darkslategray4"
  ) +
  labs(
    title = "Distribution of Population Density",
    x = "Population density (persons per square kilometre)",
    y = "Number of census subdivisions",
    caption = paste(
      "Note: Population per square kilometre;",
      "each census subdivision has equal weight.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0, size = 8))

# 4D. Distribution of transformed population density
# log_density = ln(1 + density)

plot_pop_density_log_hist <- ggplot(
  analysis_data, aes(x = log_density)
  ) +
  geom_histogram(
    bins = 20,
    colour = "white",
    fill = "darkslategray4"
  ) +
  labs(
    title = "Distribution of Transformed Population Density",
    subtitle = "Natural logarithm of 1 + population density",
    x = "log(1 + density)",
    y = "Number of census subdivisions",
    caption = paste(
      "Note: Density transformed using the natural logarithm",
      "of 1 + persons per square kilometre.",
      "\n",
      eda_source)
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, face = "bold"),
        plot.caption = element_text(hjust = 0, size = 8))

# ------------------------------------------------------------------------------
# 5. Clarington's observed characteristics
# ------------------------------------------------------------------------------

clarington_eda <- analysis_data |>
  filter(
    dguid == "2021A00053518017"
  ) |>
  select(
    geo,
    senior_households,
    senior_renter_households,
    senior_renter_share,
    age65_share,
    median_aftertax_income,
    density
  )

print(clarington_eda,
  width = Inf)

# ------------------------------------------------------------------------------
# 6. Exporting distribution plots & descriptive table
# ------------------------------------------------------------------------------

# Creating a subfolder for EDA exports.
dir.create(
  file.path("outputs", "eda"),
  recursive = TRUE,
  showWarnings = FALSE
)

# 6A. plot_senior_renter_hist

plot_senior_renter_hist

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "01_senior_renter_share_histogram.png"
  ),
  plot = plot_senior_renter_hist,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6B. plot_senior_renter_box

plot_senior_renter_box

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "02_senior_renter_share_boxplot.png"
  ),
  plot = plot_senior_renter_box,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6C. plot_65_plus_hist

plot_65_plus_hist

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "03_65_plus_population_histogram.png"
  ),
  plot = plot_65_plus_hist,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6D. plot_med_household_income_hist

plot_med_household_income_hist

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "04_median_household_income_histogram.png"
  ),
  plot = plot_med_household_income_hist,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6E. plot_pop_density_hist

plot_pop_density_hist

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "05_population_density_histogram.png"
  ),
  plot = plot_pop_density_hist,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6F. plot_pop_density_log_hist

plot_pop_density_log_hist

ggsave(
  filename = file.path(
    "outputs",
    "eda",
    "06_transformed_log_population_density_histogram.png"
  ),
  plot = plot_pop_density_log_hist,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# 6G. Descriptive table
write_csv(
  descriptive_summary,
  file.path(
    "outputs",
    "eda",
    "descriptive_summary.csv"
  )
)

# ------------------------------------------------------------------------------
# 7. Senior-maintainer renter share versus population aged 65+
# ------------------------------------------------------------------------------

# Checking whether exactly one Clarington observation is available.
sum(analysis_data$dguid == "2021A00053518017",
    na.rm = TRUE)

plot_renter_vs_age <- ggplot(
  analysis_data, aes(
    x = age65_share,
    y = senior_renter_share)
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7,
    size = 2
  ) +
  
  # Unadjusted simple linear regression line.
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    colour = "darkorange3"
  ) +
  
  # Highlight Clarington.
  geom_point(
    data = analysis_data |>
      filter(dguid == "2021A00053518017"),
    colour = "indianred",
    size = 4
  ) +
  labs(
    title = "Senior-Maintainer Renter Share and Population Age",
    subtitle = "Ontario census subdivisions, 2021",
    x = "Population aged 65+ (%)",
    y = "Senior-maintainer renter households (%)",
    caption = paste(
      "Note: Each point represents one census subdivision;",
      "Clarington is highlighted in red.",
      "\nThe line shows the unadjusted linear relationship;",
      "the shaded band is a 95% confidence band for the mean.",
      "\n",
      eda_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_renter_vs_age

# ------------------------------------------------------------------------------
# 8. Senior-maintainer renter share versus median household income
# ------------------------------------------------------------------------------

plot_renter_vs_income <- ggplot(
  analysis_data, aes(
    x = income_10k,
    y = senior_renter_share)
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    colour = "darkorange3"
  ) +
  geom_point(
    data = analysis_data |>
      filter(dguid == "2021A00053518017"),
    colour = "indianred",
    size = 4
  ) +
  labs(
    title = "Senior-Maintainer Renter Share and Household Income",
    subtitle = "Ontario census subdivisions, 2021",
    x = "Median after-tax household income, 2020 ($10,000s)",
    y = "Senior-maintainer renter households (%)",
    caption = paste(
      "Note: Income describes all households, not only seniors;",
      "Clarington is highlighted in red.",
      "\nThe line is unadjusted; the shaded band is a",
      "95% confidence band for the mean.",
      "\n",
      eda_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_renter_vs_income

# ------------------------------------------------------------------------------
# 9. Senior-maintainer renter share versus transformed density
# ------------------------------------------------------------------------------

plot_renter_vs_density <- ggplot(
  analysis_data, aes(
    x = log_density,
    y = senior_renter_share
  )
  ) +
  geom_point(
    colour = "darkslategray4",
    alpha = 0.7,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    colour = "darkorange3"
  ) +
  geom_point(
    data = analysis_data |>
      filter(dguid == "2021A00053518017"),
    colour = "indianred",
    size = 4
  ) +
  labs(
    title = "Senior-Maintainer Renter Share and Population Density",
    subtitle = "Ontario census subdivisions, 2021",
    x = "log(1 + population density)",
    y = "Senior-maintainer renter households (%)",
    caption = paste(
      "Note: Density is persons per square kilometre;",
      "Clarington is highlighted in red.",
      "\nThe line is unadjusted; the shaded band is a",
      "95% confidence band for the mean.",
      "\n",
      eda_source
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(hjust = 0, size = 8)
  )

plot_renter_vs_density

# ------------------------------------------------------------------------------
# 10. Predictor correlation matrix
# ------------------------------------------------------------------------------

predictor_data <- analysis_data |>
  select(
    age65_share,
    income_10k,
    log_density
  )

# Confirming that all selected predictor values are present.
colSums(is.na(predictor_data))

# Pearson correlation matrix.
predictor_correlations <- cor(
  predictor_data,
  method = "pearson",
  use = "complete.obs"
)

round(predictor_correlations, 3)

# ------------------------------------------------------------------------------
# 11. Exporting bivariate EDA
# ------------------------------------------------------------------------------

ggsave(
  filename = file.path(
    "outputs", "eda",
    "07_senior_renter_share_vs_age65.png"
  ),
  plot = plot_renter_vs_age,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

ggsave(
  filename = file.path(
    "outputs", "eda",
    "08_senior_renter_share_vs_income.png"
  ),
  plot = plot_renter_vs_income,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

ggsave(
  filename = file.path(
    "outputs", "eda",
    "09_senior_renter_share_vs_log_density.png"
  ),
  plot = plot_renter_vs_density,
  width = 9,
  height = 6,
  units = "in",
  dpi = 600
)

# Preserving row names as an explicit column before writing the matrix.
predictor_correlation_table <- data.frame(
  predictor = rownames(predictor_correlations),
  predictor_correlations,
  row.names = NULL,
  check.names = FALSE
)

write_csv(
  predictor_correlation_table,
  file.path(
    "outputs", "eda",
    "predictor_correlation_matrix.csv"))
# ADMS 4370 A (F26)
# Final Project
# Zakariya Asif
# Stage 4: Demand, Scenarios, and Economics

getwd()

# I'll start with the demographic and household baseline, with the intent to
# establish what is known before introducing assumptions about future renters,
# product preference, or project capture.

# The previously prepared files for Clarington region are:
## A 2021 Clarington household-tenure baseline in the analysis dataset.
## A prepared Durham population-projection workbook covering 2025-2051, with
## counts for ages 65+, 75+, and 85+ (Ontario Ministry of Finance).
## Separate extracts for Clarington's broader population and household
## projections, which may be inspected in the coming steps.

# Keeping two distinctions visible from the very outset:
## 1. Clarington and Durham are different geographies. Durham population
## projections provide regional context; but they are not Clarington-specific
## forecasts.
## 2. People and households are fundamentally different units. Durham's
## projected 65+ population cannot be directly treated as the number of future
## senior-maintainer households or prospective renters.

# ------------------------------------------------------------------------------
# 1. Packages and output folder
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages(c("readr", "dplyr", "readxl"))

library(readr)
library(dplyr)
library(readxl)

# Creating a dedicated folder for this stage's outputs.
scenario_output_dir <- file.path(
  "outputs",
  "scenarios_and_economics"
)

dir.create(
  scenario_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------------------------
# 2. Clarington: 2021 census baseline
# ------------------------------------------------------------------------------
analysis_data <- read_csv(
  file.path(
    "processed_data",
    "ontario_senior_tenure_analysis_initial.csv"
  ),
  
  col_types = cols(
    data_quality_flag = col_character()
  ),
  
  show_col_types = FALSE
)

# Selecting Clarington using its 2021 census geographic identifier.
clarington_baseline <- analysis_data |>
  filter(dguid == "2021A00053518017") |>
  transmute(
    geography = geo,
    census_year = 2021,
    
    population_2021,
    age65_share,
    
    senior_households,
    senior_renter_households,
    senior_renter_share
  )

# Ensuring that the identifier matched exactly one record.
stopifnot(nrow(clarington_baseline) == 1)

print(clarington_baseline, width = Inf)

# Exporting the baseline.
write_csv(
  clarington_baseline,
  file.path(
    scenario_output_dir,
    "clarington_2021_baseline.csv"
  )
)

# ------------------------------------------------------------------------------
# 3. Durham Region: population projections by age
# ------------------------------------------------------------------------------

durham_projection_path <- file.path(
  "processed_data",
  "durham_age_population_projections_extract.xlsx"
)

stopifnot(file.exists(durham_projection_path))

durham_projection_raw <- read_excel(
  path = durham_projection_path,
  sheet = "durham_pop_projection_by_age"
)

# Inspecting the imported column names and first observations.
names(durham_projection_raw)

head(durham_projection_raw) |>
  print(width = Inf)

# Selecting the total population series for Durham.
durham_projection <- durham_projection_raw |>
  filter(
    `REGION NAME` == "DURHAM",
    GENDER == "TOTAL BOTH GENDERS"
  ) |>
  transmute(
    year = `YEAR (JULY 1)`,
    
    geography = `REGION NAME`,
    
    total_population = TOTAL,
    population_65_plus = `65 Plus`,
    population_75_plus = `75 Plus`,
    population_85_plus = `85 Plus`
  ) |>
  arrange(year)

# Basic checks before using the projections.
stopifnot(
  nrow(durham_projection) > 0,
  !anyDuplicated(durham_projection$year),
  !anyNA(durham_projection$year),
  !anyNA(durham_projection$population_65_plus),
  all(durham_projection$population_65_plus >= 0),
  all(durham_projection$population_75_plus <=
        durham_projection$population_65_plus),
  all(durham_projection$population_85_plus <=
        durham_projection$population_75_plus)
)

# Inspecting selected years.
durham_projection |>
  filter(year %in% c(2025, 2035, 2051)) |>
  print(width = Inf)

# Saving the selected projection series.
write_csv(
  durham_projection,
  file.path(
    scenario_output_dir,
    "durham_population_projections_by_age.csv"
  )
)

# ------------------------------------------------------------------------------
# 4. Durham: projected change in older population
# ------------------------------------------------------------------------------

# Extracting the start and end values for the selected years.
durham_selected_years <- durham_projection |>
  filter(year %in% c(2025, 2035, 2051))

stopifnot(setequal(durham_selected_years$year, c(2025, 2035, 2051)))

durham_2025 <- durham_selected_years |>
  filter(year == 2025)

durham_2035 <- durham_selected_years |>
  filter(year == 2035)

durham_2051 <- durham_selected_years |>
  filter(year == 2051)

# One row per age category and projection period.
durham_growth_summary <- data.frame(
  geography = "Durham Region",
  
  age_group = rep(
    c("65+", "75+", "85+"),
    times = 2
  ),
  
  start_year = rep(2025, 6),
  
  end_year = rep(
    c(2035, 2051),
    each = 3
  ),
  
  start_population = rep(
    c(
      durham_2025$population_65_plus,
      durham_2025$population_75_plus,
      durham_2025$population_85_plus
    ),
    times = 2
  ),
  
  end_population = c(
    durham_2035$population_65_plus,
    durham_2035$population_75_plus,
    durham_2035$population_85_plus,
    
    durham_2051$population_65_plus,
    durham_2051$population_75_plus,
    durham_2051$population_85_plus
  )) |>
  mutate(
    absolute_change = end_population - start_population,
    
    percentage_change =
      100 * absolute_change / start_population)

print(durham_growth_summary, row.names = FALSE)

# Exporting Durham's growth summary.
write_csv(
  durham_growth_summary,
  file.path(
    scenario_output_dir,
    "durham_older_population_growth_summary.csv"
  )
)

# ------------------------------------------------------------------------------
# 5. Clarington population and household context
# ------------------------------------------------------------------------------

clarington_growth_path <- file.path(
  "processed_data",
  "growth_study_and_housing_assessment_manual_extract.xlsx"
)

stopifnot(file.exists(clarington_growth_path))

# Importing the manually prepared growth-study extract.
clarington_growth_raw <- read_excel(
  path = clarington_growth_path,
  sheet = "growth_study"
)

# Inspecting source columns and rows.
names(clarington_growth_raw)

print(clarington_growth_raw, n = Inf, width = Inf)

# Keeping the historical and forecast level rows.
# The worksheet's second column contains the year.
# The prepared worksheet also includes historical, forecast, and incremental-
# change-rows, alongside source notes. The code below retains only rows whose
# second column is a single four-digit year.

clarington_growth <- clarington_growth_raw |>
  filter(
    !is.na(.data[["...2"]]),
    grepl("^[0-9]{4}$", .data[["...2"]])
  ) |>
  transmute(
    geography = "Clarington",
    
    year = as.integer(.data[["...2"]]),
    
    # The extract distinguishes historical and forecast periods.
    series_type = if_else(
      year <= 2021,
      "Historical",
      "Forecast"
    ),
    
    population_including_undercount =
      `Population (Including Census Undercount)`,
    
    population_excluding_undercount =
      `Population Excluding Undercount`,
    
    institutional_population =
      `Institutional Population`,
    
    population_excluding_institutional =
      `Population Excluding Institutional Population`,
    
    total_households =
      `Total Housholds`
  ) |>
  arrange(year)

# Confirming imported column name; due to a previous error.
names(clarington_growth_raw)

# Confirming that the year series is present and unique.
stopifnot(
  nrow(clarington_growth) > 0,
  !anyDuplicated(clarington_growth$year),
  !anyNA(clarington_growth$year),
  
  !anyNA(clarington_growth$population_excluding_undercount),
  !anyNA(clarington_growth$total_households),
  
  all(clarington_growth$population_excluding_undercount >= 0),
  all(clarington_growth$total_households >= 0)
)

print(clarington_growth, n = Inf, width = Inf)

# Exporting the cleaned context table.
write_csv(
  clarington_growth,
  file.path(
    scenario_output_dir,
    "clarington_growth_study_population_households.csv"
  )
)

# ------------------------------------------------------------------------------
# 6. Comparing baseline 2021 population figures
# ------------------------------------------------------------------------------

# The census baseline reports Clarington's 2021 population as 101,427.
# The growth-study extract reports 101,430 for population excluding undercount.
# Whilst the figures are very close, their published values should be retained
# and their separate sources should be explicitly identified, rather than being
# forced to match.

clarington_growth_2021 <- clarington_growth |>
  filter(year == 2021)

stopifnot(nrow(clarington_growth_2021) == 1)

clarington_2021_comparison <- data.frame(
  geography = "Clarington", 
  year = 2021,
  
  census_population =
    clarington_baseline$population_2021,
  
  growth_study_population_excluding_undercount =
    clarington_growth_2021$population_excluding_undercount,
  
  growth_study_population_including_undercount =
    clarington_growth_2021$population_including_undercount
  ) |>
  mutate(
    difference_excluding_undercount =
      growth_study_population_excluding_undercount - census_population)

print(clarington_2021_comparison, row.names = FALSE)

# Exporting the audit table.
write_csv(
  clarington_2021_comparison,
  file.path(
    scenario_output_dir,
    "clarington_2021_population_comparison.csv"
  )
)

# ------------------------------------------------------------------------------
# 7. Clarington Housing Needs Assessment: 2035 context
# ------------------------------------------------------------------------------

# This workbook was already assigned in Step 5:
# clarington_growth_path

hna_population_raw <- read_excel(
  path = clarington_growth_path,
  sheet = "housing_assessment_6.3.1"
)

hna_households_raw <- read_excel(
  path = clarington_growth_path,
  sheet = "housing_assessment_6.3.2"
)

# Inspecting the imported extracts before selecting values.
print(hna_population_raw, n = Inf, width = Inf)

print(hna_households_raw, n = Inf, width = Inf)

# Creating a header to select one value safely.
# Some labels in the manual extract occur on rows where `Characteristic` is
# blank, as the source table uses merged cells. The helper below selects the
# relevant row and stops if it finds anything other than one value.

# Select exactly one value from the prepared extract.

extract_one_value <- function(data, row_condition, label) {
  
  selected <- data |>
    filter({{ row_condition }}) |>
    pull(Value)
  
  if (length(selected) != 1 || is.na(selected)) {
    stop(paste("Expected exactly one non-missing value for:", label))}
  selected}

# ------------------------------------------------------------------------------
# 8. Extracting selected 2035 population and household figures
# ------------------------------------------------------------------------------

# The age-band label in the prepared workbook uses an en dash. The `gsub()`
# step below normalizes it to an ordinary hyphen before selecting the values.

# Normalizing the age-band dash in the population extract.
hna_population_checked <- hna_population_raw |>
  mutate(data_label = gsub("\u2013", "-", Data))

# Population values.
hna_population_2035 <- extract_one_value(
  hna_population_checked,
  Characteristic == "Anticipated population" &
    data_label == "Total",
  "2035 total population"
)

hna_population_65_84 <- extract_one_value(
  hna_population_checked,
  data_label == "65-84",
  "2035 population aged 65-84"
)

hna_population_85_plus <- extract_one_value(
  hna_population_checked,
  data_label == "85+",
  "2035 population aged 85+"
)

# The household worksheet imports `Values` as text because the sheet also
# contains symbols such as `*`. Selecting only the numeric fields needed and
# checking conversion explicitly.

# Household values.
hna_households_2035_text <- extract_one_value(
  hna_households_raw,
  Characteristic == "Anticipated number of households" &
    Data == "Total",
  "2035 total households"
)

hna_renter_2035_text <- extract_one_value(
  hna_households_raw,
  Data == "Renter",
  "2035 renter households"
)

hna_owner_2035_text <- extract_one_value(
  hna_households_raw,
  Data == "Owner" &
    !is.na(Value) &
    grepl("^[0-9]+$", trimws(Value)),
  "2035 owner households"
)

# Check as I ran into an error with matching rows for 2035 owner households.
hna_owner_2035_text

# Additional more explicit inspection of the two rows in the extract itself.
hna_households_raw |>
  filter(Data == "Owner") |>
  print(width = Inf)

# Converting the selected values to numbers.
hna_households_2035 <- as.numeric(hna_households_2035_text)
hna_renter_2035 <- as.numeric(hna_renter_2035_text)
hna_owner_2035 <- as.numeric(hna_owner_2035_text)

stopifnot(
  !is.na(hna_households_2035),
  !is.na(hna_renter_2035),
  !is.na(hna_owner_2035)
)

# Now creating the context table.

# One-row summary.
clarington_hna_2035 <- data.frame(
  geography = "Clarington",
  projection_year = 2035,
  
  population_total = hna_population_2035,
  population_65_84 = hna_population_65_84,
  population_85_plus = hna_population_85_plus,
  
  households_total = hna_households_2035,
  renter_households_all_ages = hna_renter_2035,
  owner_households_all_ages = hna_owner_2035
  ) |>
  mutate(
    # Derived from the two reported age categories.
    population_65_plus =
      population_65_84 + population_85_plus,
    
    # All-age household renter share.
    renter_share_all_ages =
      100 * renter_households_all_ages / households_total,
    
    # Preserving and exposing the published one-household difference.
    tenure_sum_difference =
      renter_households_all_ages +
      owner_households_all_ages -
      households_total
  )

print(clarington_hna_2035)
print(as_tibble(clarington_hna_2035), width = Inf)

# Exporting the context table.
write_csv(
  clarington_hna_2035,
  file.path(
    scenario_output_dir,
    "clarington_housing_needs_2035_context.csv"
  )
)

# ------------------------------------------------------------------------------
# 9. Auditing the 2035 projected population age bands
# ------------------------------------------------------------------------------

# This step checks the population-band discrepancy and saves it for the
# research trail.

# Select the six reported age bands.
hna_age_bands <- hna_population_checked |>
  filter(
    data_label %in% c(
      "0-14",
      "15-19",
      "20-24",
      "25-64",
      "65-84",
      "85+"
    )
  ) |>
  transmute(
    geography = "Clarington",
    projection_year = 2035,
    age_band = data_label,
    projected_population = Value
  )

# Verifying that each age band is present exactly once.
expected_age_bands <- c(
  "0-14",
  "15-19",
  "20-24",
  "25-64",
  "65-84",
  "85+"
)

stopifnot(
  nrow(hna_age_bands) == length(expected_age_bands),
  !anyDuplicated(hna_age_bands$age_band),
  setequal(hna_age_bands$age_band, expected_age_bands),
  !anyNA(hna_age_bands$projected_population)
)

hna_age_audit <- data.frame(
  geography = "Clarington",
  projection_year = 2035,
  
  reported_population_total =
    hna_population_2035,
  
  sum_of_reported_age_bands =
    sum(hna_age_bands$projected_population)
  ) |>
  mutate(
    age_band_sum_difference =
      sum_of_reported_age_bands -
      reported_population_total
  )

print(hna_age_audit, row.names = FALSE)

# Exporting both the age bands and the audit.
write_csv(
  hna_age_bands,
  file.path(
    scenario_output_dir,
    "clarington_hna_2035_age_bands.csv"
  )
)

write_csv(
  hna_age_audit,
  file.path(
    scenario_output_dir,
    "clarington_hna_2035_age_audit.csv"
  )
)

# ------------------------------------------------------------------------------
# 10. Illustrative 2035 senior-maintainer household scenarios
# ------------------------------------------------------------------------------

# The HNA reports projected headship rates for people aged 65+ in 2031 and 
# 2036, but does not provide a 2035 rate in Table 4.
# As such, we linearly interpolate between the two published rates.

# Source: Municipality of Clarington Housing Needs Assessment (2025),
# Table 4, p. 41. Rates are expressed here as decimals.

hna_headship_65_2021 <- 0.559
hna_headship_65_2031 <- 0.544
hna_headship_65_2036 <- 0.537

hna_headship_65_2035 <-
  hna_headship_65_2031 +
  (2035 - 2031) / (2036 - 2031) *
  (hna_headship_65_2036 - hna_headship_65_2031)

# Selecting the two published 2035 age bands covering people aged 65+.
senior_age_bands_2035 <- hna_age_bands |>
  filter(age_band %in% c("65-84", "85+"))

stopifnot(
  nrow(senior_age_bands_2035) == 2,
  setequal(senior_age_bands_2035$age_band, c("65-84", "85+")),
  !anyNA(senior_age_bands_2035$projected_population)
)

senior_population_2035 <-
  sum(senior_age_bands_2035$projected_population)

# Reading the baseline export created earlier in the script.
# These are households by the age of their primary maintainer.
senior_baseline <- read_csv(
  file.path(scenario_output_dir, "clarington_2021_baseline.csv"),
  show_col_types = FALSE
  ) |>
  filter(geography == "Clarington", census_year == 2021)

stopifnot(
  nrow(senior_baseline) == 1,
  !is.na(senior_baseline$senior_households),
  !is.na(senior_baseline$senior_renter_households),
  senior_baseline$senior_households > 0,
  senior_baseline$senior_renter_households >= 0,
  senior_baseline$senior_renter_households <=
    senior_baseline$senior_households
)

senior_renter_share_2021 <-
  senior_baseline$senior_renter_households /
  senior_baseline$senior_households

# Both scenarios hold the 2021 senior renter share constant.
# The results are illustrative estimates, not published HNA projections.
clarington_senior_household_scenarios <- tibble(
  geography = "Clarington",
  projection_year = 2035,
  
  scenario = c(
    "Interpolated HNA headship trend",
    "Constant HNA 2021 headship rate"
  ),
  
  senior_population = senior_population_2035,
  
  senior_headship_rate = c(
    hna_headship_65_2035,
    hna_headship_65_2021
  ),
  
  assumed_senior_renter_share = senior_renter_share_2021
  ) |>
  mutate(
    estimated_senior_households =
      senior_population * senior_headship_rate,
    
    estimated_senior_renter_households =
      estimated_senior_households * assumed_senior_renter_share,
    
    # Rounding only for the final displayed/exported household counts.
    estimated_senior_households_rounded =
      round(estimated_senior_households),
    
    estimated_senior_renter_households_rounded =
      round(estimated_senior_renter_households)
  )

print(clarington_senior_household_scenarios, width = Inf)

write_csv(
  clarington_senior_household_scenarios,
  file.path(
    scenario_output_dir,
    "clarington_senior_household_scenarios_2035.csv"
  )
)

# ------------------------------------------------------------------------------
# 11. Historical affordability and rental-market benchmarks
# ------------------------------------------------------------------------------

# The HNA reports 2020 median BEFORE-TAX household incomes for:
# 1. All Clarington households
# 2. Clarington renter households

# These are historical municipality-wide benchmarks. They do not identify
# the income of households with a primary maintainer aged 65+.

# Source: Municipality of Clarington Housing Needs Assessment (2025),
# section 3.1.1, p. 36.

clarington_income_benchmarks <- tibble(
  geography = "Clarington",
  
  income_year = 2020,
  
  household_group = c(
    "All households",
    "Renter households"
  ),
  
  income_measure = "Median annual before-tax household income",
  
  annual_income = c(
    112000,
    67000
  ),
  
  source = paste(
    "Clarington Housing Needs Assessment (2025),",
    "section 3.1.1, p. 36"
  )
)

# Calculating the monthly shelter-cost threshold corresponding to 30% of 
# before-tax income.

# Shelter costs are broader than rent alone. The calculation does not
# estimate how much rent can be paid after utilities or other costs.

shelter_cost_share <- 0.30

stopifnot(
  all(!is.na(clarington_income_benchmarks$annual_income)),
  all(clarington_income_benchmarks$annual_income > 0),
  shelter_cost_share > 0,
  shelter_cost_share < 1
)

clarington_affordability_benchmarks <-
  clarington_income_benchmarks |>
  mutate(
    assumed_shelter_cost_share = shelter_cost_share,
    monthly_shelter_cost_threshold =
      annual_income * assumed_shelter_cost_share / 12
  )

print(clarington_affordability_benchmarks, width = Inf)

write_csv(
  clarington_affordability_benchmarks,
  file.path(
    scenario_output_dir,
    "clarington_historical_affordability_benchmarks.csv"
  )
)


# Recording historical average rents separately. The HNA reports these for
# all unit sizes; they are not senior-specific or new-development rents.

# Source: Clarington Housing Needs Assessment (2025), section 5.4.1,
# p. 67; CMHC Rental Market Survey as reported in the HNA.

clarington_historical_rents <- tibble(
  geography = "Clarington",
  
  rent_year = c(2021, 2024),
  
  rent_measure = "Nominal average monthly rent, all unit sizes",
  
  monthly_rent = c(1267, 1563),
  
  source = paste(
    "Clarington Housing Needs Assessment (2025),",
    "section 5.4.1, p. 67;",
    "CMHC Rental Market Survey as reported in the HNA"
  )
)

stopifnot(
  !anyNA(clarington_historical_rents$monthly_rent),
  all(clarington_historical_rents$monthly_rent > 0),
  !anyDuplicated(clarington_historical_rents$rent_year)
)

print(clarington_historical_rents, width = Inf)

write_csv(
  clarington_historical_rents,
  file.path(
    scenario_output_dir,
    "clarington_historical_average_rents.csv"
  )
)

# ------------------------------------------------------------------------------
# 12. Clarington Gardens: illustrative rent and affordability screen
# ------------------------------------------------------------------------------

# These are advertised asking rents for two specific units, not confirmed
# lease rates or representative rents for the entire development.
# Listing details were inspected on 9 December 2026. Listings may change
# or be removed. 

clarington_gardens_listings <- tibble(
  geography = "Clarington",
  
  property = "Clarington Gardens",
  
  address = "1687 Durham Regional Highway 2, Courtice",
  
  unit = c("410", "207"),
  
  bedrooms = c(1, 2),
  
  # Approximate floor areas stated in the listing descriptions.
  area_sq_ft = c(576, 741),
  
  asking_rent_monthly = c(2150, 2450),
  
  utilities = "Additional; individual utilities and cost not specified",
  
  parking_monthly_if_used = 30,
  
  observed_date = as.Date("2026-12-09"),
  
  listing_id = c("E14123780", "E14124030"),
  
  source_url = c(
    paste0(
      "https://www.realtor.ca/real-estate/30451915/",
      "410-1687-durham-regional-hwy-2-clarington-courtice"
    ),
    paste0(
      "https://ontario.onepercentrealty.com/properties/",
      "1575662582/Clarington_(Courtice)-",
      "207_-_1687_DURHAM_REGIONAL_HWY_2"
    )
  )
)

stopifnot(
  nrow(clarington_gardens_listings) == 2,
  !anyDuplicated(clarington_gardens_listings$listing_id),
  all(clarington_gardens_listings$asking_rent_monthly > 0),
  all(clarington_gardens_listings$bedrooms > 0)
)

print(clarington_gardens_listings, width = Inf)

write_csv(
  clarington_gardens_listings,
  file.path(
    scenario_output_dir,
    "clarington_gardens_listing_benchmarks.csv"
  )
)


# Utility amounts are illustrative assumptions, not observed bills.
# The $0 case is a rent-only lower bound; utilities are not assumed free.

# Parking is excluded from this initial screen because it is optional
# and subject to availability. Other applicable costs are also excluded.

utility_assumptions <- tibble(
  utility_case = c(
    "Rent only: no utility amount added",
    "Illustrative utilities: $100",
    "Illustrative utilities: $200"
  ),
  
  resident_utilities_monthly = c(0, 100, 200)
)

stopifnot(
  !anyNA(utility_assumptions$resident_utilities_monthly),
  all(utility_assumptions$resident_utilities_monthly >= 0)
)

# Creating every combination of listing and utility assumption.
# `merge()` with by = NULL creates the combinations; converting back
# to a tibble makes the results easier to inspect with width = Inf.

clarington_gardens_affordability <- merge(
  clarington_gardens_listings,
  utility_assumptions,
  by = NULL
  ) |>
  as_tibble() |>
  mutate(
    shelter_cost_share = 0.30,
    
    # This excludes optional parking and any other separately paid costs.
    monthly_rent_and_assumed_utilities =
      asking_rent_monthly + resident_utilities_monthly,
    
    required_annual_before_tax_income =
      monthly_rent_and_assumed_utilities * 12 / shelter_cost_share
  ) |>
  arrange(bedrooms, resident_utilities_monthly)

stopifnot(
  nrow(clarington_gardens_affordability) ==
    nrow(clarington_gardens_listings) *
    nrow(utility_assumptions),
  
  all(clarington_gardens_affordability$
      required_annual_before_tax_income > 0)
  )

# Printing the key columns first.
clarington_gardens_affordability |>
  select(
    unit,
    bedrooms,
    asking_rent_monthly,
    utility_case,
    resident_utilities_monthly,
    monthly_rent_and_assumed_utilities,
    required_annual_before_tax_income
  ) |>
  print(width = Inf)

# Exporting the complete table, including sources and assumptions.
write_csv(
  clarington_gardens_affordability,
  file.path(
    scenario_output_dir,
    "clarington_gardens_affordability_screen.csv"
  )
)

# ------------------------------------------------------------------------------
# 13. Adjusting historical income benchmarks using Ontario CPI
# ------------------------------------------------------------------------------

# Source: Statistics Canada, Table 18-10-0004-01.
# Ontario all-items CPI, monthly, not seasonally adjusted.

# The 2020 annual-average index is calculated from the 12 monthly values.
# October 2026 is the latest month in the downloaded file.

# This is a purchasing-power adjustment, not an estimate of actual
# Clarington household income in 2026.

cpi_path <- file.path(
  "raw_data",
  "statscan_cpi_monthly_jan2020_to_latest_available_month_1810000401-eng.csv"
)

stopifnot(file.exists(cpi_path))

# The downloaded CSV is a formatted table:
# - the column headings begin after the first nine lines;
# - the first data row gives the index base;
# - the second data row contains the all-items series.

# Windows-1252 is specified because of characters in the downloaded
# Statistics Canada file.

cpi_extract <- read_csv(
  cpi_path,
  skip = 9,
  n_max = 2,
  locale = locale(encoding = "Windows-1252"),
  show_col_types = FALSE
)

# Confirming that the selected row is the all-items series.
stopifnot(
  nrow(cpi_extract) == 2,
  cpi_extract[[1]][2] == "All-items"
)

# Selecting the 12 month columns from 2020.
cpi_2020_columns <- grep(
  " 2020$",
  names(cpi_extract),
  value = TRUE
)

stopifnot(
  length(cpi_2020_columns) == 12,
  "October 2026" %in% names(cpi_extract)
)

cpi_2020_values <- as.numeric(
  unlist(cpi_extract[2, cpi_2020_columns])
)

cpi_2020_average <- mean(cpi_2020_values)

cpi_october_2026 <- as.numeric(
  cpi_extract[["October 2026"]][2]
)

stopifnot(
  !anyNA(cpi_2020_values),
  !is.na(cpi_october_2026),
  cpi_2020_average > 0,
  cpi_october_2026 > 0
)

cpi_adjustment_factor <-
  cpi_october_2026 / cpi_2020_average

# Applying the same price adjustment to each historical income benchmark.
clarington_income_cpi_adjusted <-
  clarington_income_benchmarks |>
  mutate(
    cpi_geography = "Ontario",
    cpi_series = "All-items, not seasonally adjusted",
    cpi_base_period = "2020 annual average",
    cpi_comparison_period = "October 2026",
    
    cpi_2020_average = cpi_2020_average,
    cpi_october_2026 = cpi_october_2026,
    cpi_adjustment_factor = cpi_adjustment_factor,
    
    income_in_october_2026_dollars =
      annual_income * cpi_adjustment_factor,
    
    monthly_shelter_threshold_in_october_2026_dollars =
      income_in_october_2026_dollars * 0.30 / 12
  )

print(clarington_income_cpi_adjusted, width = Inf)

write_csv(
  clarington_income_cpi_adjusted,
  file.path(
    scenario_output_dir,
    "clarington_income_cpi_adjusted_october_2026.csv"
  )
)

# ------------------------------------------------------------------------------
# 14. Comparing Clarington Gardens advertised starting rents
# ------------------------------------------------------------------------------

# The property-management listing advertises starting rents for one- and
# two-bedroom units. These are building-level starting prices, not verified
# rents for specific units or confirmed lease rates.

# Source inspected: 10 December 2026.
# Utilities are additional; their amounts are not specified.

# Source:
# https://genedco.managebuilding.com/Resident/public/rentals/154221

clarington_gardens_starting_rents <- tibble(
  geography = "Clarington",
  
  property = "Clarington Gardens",
  
  observation_type = "Advertised starting rent",
  
  bedrooms = c(1, 2),
  
  area_min_sq_ft = c(549, 740),
  area_max_sq_ft = c(640, 840),
  
  monthly_starting_rent = c(2140, 2190),
  
  utilities = "Additional; amount not specified",
  
  observed_date = as.Date("2026-12-10"),
  
  source_url = paste0(
    "https://genedco.managebuilding.com/",
    "Resident/public/rentals/154221"
  )
)

stopifnot(
  nrow(clarington_gardens_starting_rents) == 2,
  !anyDuplicated(clarington_gardens_starting_rents$bedrooms),
  all(clarington_gardens_starting_rents$monthly_starting_rent > 0)
)

print(clarington_gardens_starting_rents, width = Inf)

write_csv(
  clarington_gardens_starting_rents,
  file.path(
    scenario_output_dir,
    "clarington_gardens_starting_rents.csv"
  )
)


# Applying the same illustrative utility assumptions used in Step 12.
# The $0 case is rent only; it does not mean utilities are free.
# Optional parking and other separately paid costs are excluded.

starting_rent_affordability <- merge(
  clarington_gardens_starting_rents,
  utility_assumptions,
  by = NULL
) |>
  as_tibble() |>
  mutate(
    shelter_cost_share = 0.30,
    
    monthly_rent_and_assumed_utilities =
      monthly_starting_rent + resident_utilities_monthly,
    
    required_annual_before_tax_income =
      monthly_rent_and_assumed_utilities * 12 / shelter_cost_share
  ) |>
  arrange(bedrooms, resident_utilities_monthly)

stopifnot(
  nrow(starting_rent_affordability) ==
    nrow(clarington_gardens_starting_rents) *
    nrow(utility_assumptions),
  
  all(
    starting_rent_affordability$
      required_annual_before_tax_income > 0
  )
)

starting_rent_affordability |>
  select(
    bedrooms,
    monthly_starting_rent,
    utility_case,
    resident_utilities_monthly,
    monthly_rent_and_assumed_utilities,
    required_annual_before_tax_income
  ) |>
  print(width = Inf)

write_csv(
  starting_rent_affordability,
  file.path(
    scenario_output_dir,
    "clarington_gardens_starting_rent_affordability.csv"
  )
)

# ------------------------------------------------------------------------------
# 15. Illustrative operating income and development-cost sensitivity
# ------------------------------------------------------------------------------

# Hypothetical project assumptions, expressed in 2026 dollars.
# This is not a reconstruction or valuation of Clarington Gardens.

# The advertised starting rents are used as provisional inputs.
# Unit mix, vacancy, expense ratios and yield thresholds are illustrative
# assumptions, not observed project results.

project_units <- tibble(
  bedrooms = c(1, 2),
  
  number_of_units = c(30, 15)
  ) |>
  left_join(
    clarington_gardens_starting_rents |>
      select(bedrooms, monthly_starting_rent),
    by = "bedrooms"
  ) |>
  mutate(
    potential_annual_rent =
      number_of_units * monthly_starting_rent * 12
  )

stopifnot(
  nrow(project_units) == 2,
  !anyNA(project_units$monthly_starting_rent),
  all(project_units$number_of_units > 0),
  sum(project_units$number_of_units) == 45
)

print(project_units, width = Inf)

potential_annual_rent <- sum(
  project_units$potential_annual_rent
)


# Assumption grid.

# Vacancy includes an illustrative allowance for vacant units and
# uncollected rent. Operating expenses are expressed as a percentage
# of effective rental income.

# No other income is assumed. Debt service, income taxes, capital
# expenditures and development profit are not included in NOI.

economic_assumptions <- expand.grid(
  vacancy_and_collection_loss = c(0.05, 0.10),
  
  operating_expense_ratio = c(0.35, 0.45),
  
  target_yield_on_cost = c(0.05, 0.06, 0.07)
) |>
  as_tibble()

stopifnot(
  all(economic_assumptions$vacancy_and_collection_loss >= 0),
  all(economic_assumptions$vacancy_and_collection_loss < 1),
  
  all(economic_assumptions$operating_expense_ratio >= 0),
  all(economic_assumptions$operating_expense_ratio < 1),
  
  all(economic_assumptions$target_yield_on_cost > 0)
)


# Calculating stabilized rental income and NOI, then the total project cost
# that would produce each selected yield.

# The calculated cost is a sensitivity threshold. It is not an estimate
# of the cost to build, an appraisal, or a funding commitment.

development_cost_sensitivity <- economic_assumptions |>
  mutate(
    price_basis = "2026 nominal dollars",
    
    total_units = sum(project_units$number_of_units),
    
    potential_annual_rent = potential_annual_rent,
    
    effective_annual_rental_income =
      potential_annual_rent *
      (1 - vacancy_and_collection_loss),
    
    estimated_operating_expenses =
      effective_annual_rental_income *
      operating_expense_ratio,
    
    estimated_stabilized_noi =
      effective_annual_rental_income -
      estimated_operating_expenses,
    
    cost_at_target_yield =
      estimated_stabilized_noi /
      target_yield_on_cost,
    
    cost_per_unit_at_target_yield =
      cost_at_target_yield / total_units
  ) |>
  arrange(
    vacancy_and_collection_loss,
    operating_expense_ratio,
    target_yield_on_cost
  )

stopifnot(
  nrow(development_cost_sensitivity) == 12,
  
  all(development_cost_sensitivity$estimated_stabilized_noi > 0),
  
  all(development_cost_sensitivity$cost_at_target_yield > 0)
)

print(development_cost_sensitivity, n = Inf, width = Inf)


# Exporting both the unit-level inputs and sensitivity results.

write_csv(
  project_units,
  file.path(
    scenario_output_dir,
    "illustrative_project_unit_mix_and_rents.csv"
  )
)

write_csv(
  development_cost_sensitivity,
  file.path(
    scenario_output_dir,
    "illustrative_development_cost_sensitivity.csv"
  )
)

# ------------------------------------------------------------------------------
# 16. Preliminary building-area and hard-cost sensitivity
# ------------------------------------------------------------------------------

# Suite areas use the midpoints of the Clarington Gardens advertised ranges.
# The hypothetical project is not a reconstruction of that development.

# Efficiency ratios are illustrative assumptions.

# The $245-$390/sq. ft. GTA apartment hard-cost range is provisional:
# verifying the category, measurement basis and exclusions against the
# downloaded 2026 Altus guide before final reporting.

suite_area_assumptions <- clarington_gardens_starting_rents |>
  transmute(
    bedrooms,
    
    assumed_suite_area_sq_ft =
      (area_min_sq_ft + area_max_sq_ft) / 2
  )

project_area_inputs <- project_units |>
  left_join(suite_area_assumptions, by = "bedrooms") |>
  mutate(
    total_suite_area_sq_ft =
      number_of_units * assumed_suite_area_sq_ft
  )

stopifnot(
  nrow(project_area_inputs) == 2,
  !anyNA(project_area_inputs$assumed_suite_area_sq_ft),
  all(project_area_inputs$assumed_suite_area_sq_ft > 0)
)

total_suite_area <- sum(
  project_area_inputs$total_suite_area_sq_ft
)


# Testing three assumed building efficiencies and two provisional hard-cost 
# rates.
area_cost_assumptions <- expand.grid(
  assumed_suite_to_building_area = c(0.75, 0.80, 0.85),
  
  hard_cost_per_sq_ft = c(245, 390)
) |>
  as_tibble()

hard_cost_sensitivity <- area_cost_assumptions |>
  mutate(
    price_basis = "2026 nominal dollars",
    
    total_suite_area_sq_ft = total_suite_area,
    
    assumed_building_area_sq_ft =
      total_suite_area_sq_ft /
      assumed_suite_to_building_area,
    
    estimated_hard_cost =
      assumed_building_area_sq_ft *
      hard_cost_per_sq_ft,
    
    estimated_hard_cost_per_unit =
      estimated_hard_cost /
      sum(project_units$number_of_units)
  ) |>
  arrange(
    assumed_suite_to_building_area,
    hard_cost_per_sq_ft
  )

stopifnot(
  nrow(hard_cost_sensitivity) == 6,
  
  all(hard_cost_sensitivity$assumed_suite_to_building_area > 0),
  all(hard_cost_sensitivity$assumed_suite_to_building_area <= 1),
  
  all(hard_cost_sensitivity$estimated_hard_cost > 0)
)

print(project_area_inputs, width = Inf)
print(hard_cost_sensitivity, n = Inf, width = Inf)


# Comparing hard cost alone with the Step 15 total-cost thresholds.
# The difference is the amount remaining for all costs outside the
# provisional hard-cost benchmark. It is not development profit.

hard_cost_comparison <- merge(
  development_cost_sensitivity,
  hard_cost_sensitivity |>
    select(
      assumed_suite_to_building_area,
      hard_cost_per_sq_ft,
      assumed_building_area_sq_ft,
      estimated_hard_cost
    ),
  by = NULL
) |>
  as_tibble() |>
  mutate(
    amount_remaining_for_other_costs =
      cost_at_target_yield - estimated_hard_cost
  ) |>
  arrange(
    vacancy_and_collection_loss,
    operating_expense_ratio,
    target_yield_on_cost,
    assumed_suite_to_building_area,
    hard_cost_per_sq_ft
  )

stopifnot(
  nrow(hard_cost_comparison) ==
    nrow(development_cost_sensitivity) *
    nrow(hard_cost_sensitivity)
)

write_csv(
  project_area_inputs,
  file.path(
    scenario_output_dir,
    "illustrative_project_area_inputs.csv"
  )
)

write_csv(
  hard_cost_sensitivity,
  file.path(
    scenario_output_dir,
    "illustrative_hard_cost_sensitivity.csv"
  )
)

write_csv(
  hard_cost_comparison,
  file.path(
    scenario_output_dir,
    "illustrative_hard_cost_comparison.csv"
  )
)

# ------------------------------------------------------------------------------
# 17. Indicative municipal development-charge allowance
# ------------------------------------------------------------------------------

# Clarington's development-charge background study reports the following
# apartment rates supporting municipal By-law 2025-070.

# These are used as an illustrative allowance only. The operative rates,
# calculation date, project eligibility and any reductions or deferrals
# must be verified before presenting a project budget.

# Regional, education and other charges are not included here.

municipal_dc_assumptions <- tibble(
  bedrooms = c(1, 2),
  
  municipal_dc_per_unit = c(14184, 20388),
  
  rate_description = c(
    "Apartment: one bedroom or smaller",
    "Apartment: two bedrooms or larger"
  ),
  
  source = paste(
    "Municipality of Clarington development-charge",
    "background study, amended apartment rates"
  )
)

municipal_dc_detail <- project_units |>
  select(bedrooms, number_of_units) |>
  left_join(
    municipal_dc_assumptions,
    by = "bedrooms"
  ) |>
  mutate(
    indicative_municipal_dc =
      number_of_units * municipal_dc_per_unit
  )

stopifnot(
  nrow(municipal_dc_detail) == 2,
  !anyNA(municipal_dc_detail$municipal_dc_per_unit),
  all(municipal_dc_detail$indicative_municipal_dc >= 0)
)

total_indicative_municipal_dc <- sum(
  municipal_dc_detail$indicative_municipal_dc
)

print(municipal_dc_detail, width = Inf)

# Subtracting the indicative municipal allowance from each existing
# hard-cost comparison.

# The remainder is the amount available for all other costs whilst
# meeting the selected yield-on-cost threshold. It is NOT profit and
# is NOT a complete feasibility assessment.

cost_comparison_with_municipal_dc <- hard_cost_comparison |>
  mutate(
    indicative_municipal_dc = total_indicative_municipal_dc,
    
    amount_remaining_after_hard_cost_and_municipal_dc =
      cost_at_target_yield -
      estimated_hard_cost -
      indicative_municipal_dc
  )

stopifnot(
  nrow(cost_comparison_with_municipal_dc) ==
    nrow(hard_cost_comparison)
)

write_csv(
  municipal_dc_detail,
  file.path(
    scenario_output_dir,
    "illustrative_municipal_dc_allowance.csv"
  )
)

write_csv(
  cost_comparison_with_municipal_dc,
  file.path(
    scenario_output_dir,
    "illustrative_cost_comparison_with_municipal_dc.csv"
  )
)

# ------------------------------------------------------------------------------
# 18. Indicative Durham regional development-charge allowance
# ------------------------------------------------------------------------------

# Durham Region, region-wide development-charge schedule,
# current as of July 1, 2026, p. 2.

# Assumptions:
# - The hypothetical project is a serviced Courtice apartment building.
# - The schedule's water and sanitary components apply.
# - Published total rates are used without applying unverified
#   reductions, exemptions or deferrals.

# These figures are an indicative scenario, not a determination of
# charges payable. Education charges and other fees are excluded.

regional_dc_assumptions <- tibble(
  bedrooms = c(1, 2),
  
  regional_dc_per_unit = c(27224, 44320),
  
  rate_description = c(
    "Apartment: one bedroom or smaller",
    "Apartment: two bedrooms or larger"
  ),
  
  rate_date = as.Date("2026-07-01"),
  
  source = paste(
    "Durham Region, region-wide development-charge",
    "information, July 1, 2026, p. 2"
  )
)

regional_dc_detail <- project_units |>
  select(bedrooms, number_of_units) |>
  left_join(
    regional_dc_assumptions,
    by = "bedrooms"
  ) |>
  mutate(
    indicative_regional_dc =
      number_of_units * regional_dc_per_unit
  )

stopifnot(
  nrow(regional_dc_detail) == 2,
  !anyNA(regional_dc_detail$regional_dc_per_unit),
  all(regional_dc_detail$indicative_regional_dc >= 0)
)

total_indicative_regional_dc <- sum(
  regional_dc_detail$indicative_regional_dc
)

print(regional_dc_detail, width = Inf)

# Sanity check for the currently assumed 30/15 unit mix.
stopifnot(
  total_indicative_regional_dc == 1481520
)


# Adding the regional allowance to the existing cost comparison.

# The remaining amount must cover land, parking, site works, education
# charges, professional fees, financing, contingency and all other
# costs outside the hard-cost estimate and the two allowances.

# It is not profit and does not establish financial viability.

cost_comparison_with_regional_dc <-
  cost_comparison_with_municipal_dc |>
  mutate(
    indicative_regional_dc =
      total_indicative_regional_dc,
    
    combined_indicative_municipal_and_regional_dc =
      indicative_municipal_dc +
      indicative_regional_dc,
    
    amount_remaining_after_hard_cost_and_dc =
      cost_at_target_yield -
      estimated_hard_cost -
      combined_indicative_municipal_and_regional_dc
  )

stopifnot(
  nrow(cost_comparison_with_regional_dc) ==
    nrow(cost_comparison_with_municipal_dc)
)

# Inspecting the case discussed in the notes.
cost_comparison_with_regional_dc |>
  filter(
    vacancy_and_collection_loss == 0.05,
    operating_expense_ratio == 0.35,
    target_yield_on_cost == 0.06,
    assumed_suite_to_building_area == 0.80
  ) |>
  select(
    hard_cost_per_sq_ft,
    cost_at_target_yield,
    estimated_hard_cost,
    indicative_municipal_dc,
    indicative_regional_dc,
    amount_remaining_after_hard_cost_and_dc
  ) |>
  print(width = Inf)


write_csv(
  regional_dc_detail,
  file.path(
    scenario_output_dir,
    "illustrative_regional_dc_allowance.csv"
  )
)

write_csv(
  cost_comparison_with_regional_dc,
  file.path(
    scenario_output_dir,
    "illustrative_cost_comparison_with_regional_dc.csv"
  )
)

# ------------------------------------------------------------------------------
# 19. Illustrative all-in cost, required rent and financing sensitivities
# ------------------------------------------------------------------------------

# Static 2026-dollar screen.

# These allowances are illustrative, not project-specific quotes.
# The hard-cost range remains provisional pending verification against
# the original Altus guide. Development-charge applicability and
# potential reductions or deferrals remain unverified.

# The construction-financing allowance is included in total cost below.
# It is not derived from the permanent-loan assumptions.

land_allowance <- 2000000

soft_cost_ratio <- 0.20
contingency_ratio <- 0.05
construction_financing_allowance_ratio <- 0.05

assumed_loan_to_cost <- 0.65
amortization_years <- 30

# Selecting the 80% building-efficiency cases from Step 16.
# Retaining both provisional hard-cost inputs.

cost_inputs <- hard_cost_sensitivity |>
  filter(assumed_suite_to_building_area == 0.80) |>
  mutate(
    land_allowance = land_allowance,
    
    soft_cost_allowance =
      estimated_hard_cost * soft_cost_ratio,
    
    contingency_allowance =
      estimated_hard_cost * contingency_ratio,
    
    construction_financing_allowance =
      estimated_hard_cost *
      construction_financing_allowance_ratio,
    
    municipal_dc = total_indicative_municipal_dc,
    
    regional_dc = total_indicative_regional_dc,
    
    # Education charges and other site-specific costs are not separately
    # estimated. The allowances may not cover them.
    illustrative_total_cost =
      estimated_hard_cost +
      land_allowance +
      soft_cost_allowance +
      contingency_allowance +
      construction_financing_allowance +
      municipal_dc +
      regional_dc
  )

stopifnot(
  nrow(cost_inputs) == 2,
  all(cost_inputs$illustrative_total_cost > 0),
  all(cost_inputs$estimated_hard_cost > 0)
)

print(cost_inputs, width = Inf)


# Reading the previously downloaded Government of Canada benchmark yields.
# The file contains metadata before the observations header.

bond_path <- file.path(
  "raw_data",
  "boc_bond_yields_2y_5y_10y_daily-2019-12-26-ed-2026-12-09.csv"
)

stopifnot(file.exists(bond_path))

bond_yields <- read_csv(
  bond_path,
  skip = 18,
  show_col_types = FALSE
)

# Fixing the observation date for reproducibility. The downloaded file's
# latest observation is December 8, 2026.
benchmark_date <- as.Date("2026-12-08")

benchmark_row <- bond_yields |>
  filter(as.Date(date) == benchmark_date)

stopifnot(
  nrow(benchmark_row) == 1,
  "BD.CDN.5YR.DQ.YLD" %in% names(benchmark_row),
  !is.na(benchmark_row[["BD.CDN.5YR.DQ.YLD"]])
)

# The source reports yields in percent; converting to decimal.
five_year_benchmark <-
  benchmark_row[["BD.CDN.5YR.DQ.YLD"]] / 100


# Illustrative stabilized permanent-loan spreads above the government
# benchmark. These are assumptions, not lender quotes.

financing_assumptions <- tibble(
  benchmark_date = benchmark_date,
  
  five_year_government_yield = five_year_benchmark,
  
  assumed_lender_spread = c(0.015, 0.025, 0.035)
) |>
  mutate(
    assumed_annual_loan_rate =
      five_year_government_yield + assumed_lender_spread
  )

stopifnot(
  all(financing_assumptions$assumed_annual_loan_rate > 0),
  assumed_loan_to_cost > 0,
  assumed_loan_to_cost < 1,
  amortization_years > 0
)


# Using the existing operating assumptions and the 6% yield-on-cost
# threshold. Vacancy and expense assumptions remain sensitivities.

# `merge(..., by = NULL)` creates the combinations of assumptions.

operating_cases <- economic_assumptions |>
  filter(target_yield_on_cost == 0.06)

economics_sensitivity <- merge(
  cost_inputs,
  operating_cases,
  by = NULL
) |>
  as_tibble()

economics_sensitivity <- merge(
  economics_sensitivity,
  financing_assumptions,
  by = NULL
) |>
  as_tibble() |>
  mutate(
    potential_annual_rent = potential_annual_rent,
    
    effective_annual_rental_income =
      potential_annual_rent *
      (1 - vacancy_and_collection_loss),
    
    estimated_stabilized_noi =
      effective_annual_rental_income *
      (1 - operating_expense_ratio),
    
    # Unlevered stabilized yield on illustrative total cost.
    yield_on_cost =
      estimated_stabilized_noi / illustrative_total_cost,
    
    # Proportional increase/decrease in both starting rents required
    # to reach the selected yield, holding the unit mix and all other
    # operating assumptions fixed.
    required_rent_multiplier =
      (target_yield_on_cost * illustrative_total_cost) /
      estimated_stabilized_noi,
    
    required_one_bedroom_monthly_rent =
      project_units$monthly_starting_rent[
        match(1, project_units$bedrooms)
      ] * required_rent_multiplier,
    
    required_two_bedroom_monthly_rent =
      project_units$monthly_starting_rent[
        match(2, project_units$bedrooms)
      ] * required_rent_multiplier,
    
    # Illustrative permanent loan at stabilization.
    assumed_loan_amount =
      illustrative_total_cost * assumed_loan_to_cost,
    
    assumed_equity_before_other_adjustments =
      illustrative_total_cost - assumed_loan_amount,
    
    monthly_interest_rate =
      assumed_annual_loan_rate / 12,
    
    number_of_monthly_payments =
      amortization_years * 12,
    
    # Monthly-payment convention: annual rate divided by 12.
    monthly_debt_service =
      assumed_loan_amount *
      monthly_interest_rate /
      (1 - (1 + monthly_interest_rate)^(-number_of_monthly_payments)),
    
    annual_debt_service =
      monthly_debt_service * 12,
    
    debt_service_coverage_ratio =
      estimated_stabilized_noi / annual_debt_service,
    
    annual_cash_flow_after_debt_service =
      estimated_stabilized_noi - annual_debt_service
  ) |>
  arrange(
    hard_cost_per_sq_ft,
    vacancy_and_collection_loss,
    operating_expense_ratio,
    assumed_lender_spread
  )

stopifnot(
  nrow(economics_sensitivity) ==
    nrow(cost_inputs) *
    nrow(operating_cases) *
    nrow(financing_assumptions),
  
  all(is.finite(economics_sensitivity$yield_on_cost)),
  all(is.finite(economics_sensitivity$debt_service_coverage_ratio)),
  all(economics_sensitivity$annual_debt_service > 0)
)

# Printing a compact selection. The CSV retains the full assumptions.
economics_sensitivity |>
  select(
    hard_cost_per_sq_ft,
    vacancy_and_collection_loss,
    operating_expense_ratio,
    assumed_lender_spread,
    illustrative_total_cost,
    estimated_stabilized_noi,
    yield_on_cost,
    required_one_bedroom_monthly_rent,
    required_two_bedroom_monthly_rent,
    assumed_annual_loan_rate,
    debt_service_coverage_ratio
  ) |>
  print(n = Inf, width = Inf)


write_csv(
  cost_inputs,
  file.path(
    scenario_output_dir,
    "illustrative_all_in_cost_inputs.csv"
  )
)

write_csv(
  financing_assumptions,
  file.path(
    scenario_output_dir,
    "illustrative_financing_assumptions.csv"
  )
)

write_csv(
  economics_sensitivity,
  file.path(
    scenario_output_dir,
    "illustrative_economics_and_financing_sensitivity.csv"
  )
)

# ------------------------------------------------------------------------------
# 20. Updated development-charge and rental-reduction sensitivity
# ------------------------------------------------------------------------------

# Clarington municipal rates: July 1, 2026 to June 30, 2027.
# Durham regional rates: July 1, 2026 schedule, including water and sewer.

# Rental-reduction case:
# - 15% for qualifying one-bedroom-or-smaller rental units.
# - 20% for qualifying two-bedroom rental units.

# Applicability, rate-freezing dates, exemptions, deferrals and other
# project-specific rules are not verified. Education charges and other
# applicable charges remain outside this calculation.

updated_dc_rates <- tibble(
  bedrooms = c(1, 2),
  
  municipal_dc_per_unit_2026 = c(14596, 20980),
  
  regional_dc_per_unit_2026 = c(27224, 44320),
  
  assumed_rental_reduction = c(0.15, 0.20)
)

updated_dc_detail <- project_units |>
  select(bedrooms, number_of_units) |>
  left_join(updated_dc_rates, by = "bedrooms") |>
  mutate(
    combined_rate_per_unit =
      municipal_dc_per_unit_2026 +
      regional_dc_per_unit_2026,
    
    undiscounted_charge =
      number_of_units * combined_rate_per_unit,
    
    # Conditional scenario: assumes the stated reductions apply to
    # both included charges for each unit category.
    conditional_discounted_charge =
      undiscounted_charge *
      (1 - assumed_rental_reduction)
  )

stopifnot(
  nrow(updated_dc_detail) == 2,
  !anyNA(updated_dc_detail$combined_rate_per_unit),
  all(updated_dc_detail$assumed_rental_reduction >= 0),
  all(updated_dc_detail$assumed_rental_reduction < 1)
)

updated_undiscounted_dc <- sum(
  updated_dc_detail$undiscounted_charge
)

conditional_discounted_dc <- sum(
  updated_dc_detail$conditional_discounted_charge
)

print(updated_dc_detail, width = Inf)

stopifnot(
  updated_undiscounted_dc == 2234100,
  conditional_discounted_dc == 1850010
)


# Replacing only the old municipal and regional charge allowances in each
# Step 19 scenario. All other assumptions remain unchanged.

dc_cases <- tibble(
  dc_scenario = c(
    "Updated published rates; no rental reduction",
    "Updated rates; conditional rental reductions"
  ),
  
  scenario_municipal_and_regional_dc = c(
    updated_undiscounted_dc,
    conditional_discounted_dc
  )
)

updated_economics_sensitivity <- merge(
  economics_sensitivity,
  dc_cases,
  by = NULL
) |>
  as_tibble() |>
  mutate(
    revised_total_cost =
      illustrative_total_cost -
      municipal_dc -
      regional_dc +
      scenario_municipal_and_regional_dc,
    
    revised_yield_on_cost =
      estimated_stabilized_noi / revised_total_cost,
    
    revised_required_rent_multiplier =
      (target_yield_on_cost * revised_total_cost) /
      estimated_stabilized_noi,
    
    revised_required_one_bedroom_rent =
      project_units$monthly_starting_rent[
        match(1, project_units$bedrooms)
      ] * revised_required_rent_multiplier,
    
    revised_required_two_bedroom_rent =
      project_units$monthly_starting_rent[
        match(2, project_units$bedrooms)
      ] * revised_required_rent_multiplier,
    
    revised_assumed_loan_amount =
      revised_total_cost * assumed_loan_to_cost,
    
    revised_monthly_debt_service =
      revised_assumed_loan_amount *
      monthly_interest_rate /
      (1 - (1 + monthly_interest_rate)^(-number_of_monthly_payments)),
    
    revised_annual_debt_service =
      revised_monthly_debt_service * 12,
    
    revised_debt_service_coverage =
      estimated_stabilized_noi / revised_annual_debt_service
  ) |>
  arrange(
    hard_cost_per_sq_ft,
    vacancy_and_collection_loss,
    operating_expense_ratio,
    assumed_lender_spread,
    dc_scenario
  )

stopifnot(
  nrow(updated_economics_sensitivity) ==
    nrow(economics_sensitivity) * nrow(dc_cases),
  
  all(updated_economics_sensitivity$revised_total_cost > 0),
  
  all(is.finite(
    updated_economics_sensitivity$revised_debt_service_coverage
  ))
)

# Printing a focused comparison using the previously discussed operating
# and financing assumptions.

updated_economics_sensitivity |>
  filter(
    vacancy_and_collection_loss == 0.05,
    operating_expense_ratio == 0.35,
    assumed_lender_spread == 0.025
  ) |>
  select(
    hard_cost_per_sq_ft,
    dc_scenario,
    scenario_municipal_and_regional_dc,
    revised_total_cost,
    revised_yield_on_cost,
    revised_required_one_bedroom_rent,
    revised_required_two_bedroom_rent,
    revised_debt_service_coverage
  ) |>
  print(n = Inf, width = Inf)

write_csv(
  updated_dc_detail,
  file.path(
    scenario_output_dir,
    "updated_development_charge_detail.csv"
  )
)

write_csv(
  updated_economics_sensitivity,
  file.path(
    scenario_output_dir,
    "updated_dc_economics_sensitivity.csv"
  )
)

# ------------------------------------------------------------------------------
# 21. Rent hurdle: hard costs and development-charge sensitivity
# ------------------------------------------------------------------------------

library(ggplot2)

# Holding the previously discussed operating and financing assumptions fixed:
# - 5% vacancy and collection loss
# - 35% operating-expense ratio
# - 6% target yield on cost
# - 2.5 percentage-point assumed lender spread

# The lender spread does not affect the unlevered required-rent calculation;
# selecting one spread prevents duplicate rows in the figure.

rent_hurdle_cases <- updated_economics_sensitivity |>
  filter(
    vacancy_and_collection_loss == 0.05,
    operating_expense_ratio == 0.35,
    target_yield_on_cost == 0.06,
    assumed_lender_spread == 0.025
  )

stopifnot(nrow(rent_hurdle_cases) == 4)

# Converting the two required-rent columns into a plotting table.

one_bedroom_hurdles <- rent_hurdle_cases |>
  transmute(
    unit_type = "1 bedroom",
    hard_cost_per_sq_ft,
    dc_scenario,
    required_monthly_rent =
      revised_required_one_bedroom_rent
  )

two_bedroom_hurdles <- rent_hurdle_cases |>
  transmute(
    unit_type = "2 bedrooms",
    hard_cost_per_sq_ft,
    dc_scenario,
    required_monthly_rent =
      revised_required_two_bedroom_rent
  )

rent_hurdle_plot_data <- bind_rows(
  one_bedroom_hurdles,
  two_bedroom_hurdles
) |>
  mutate(
    cost_case = if_else(
      hard_cost_per_sq_ft == 245,
      "Low hard cost\n$245/sq. ft.",
      "High hard cost\n$390/sq. ft."
    ),
    
    charge_case = if_else(
      dc_scenario ==
        "Updated published rates; no rental reduction",
      "No reduction",
      "Conditional rental reduction"
    )
  )

stopifnot(nrow(rent_hurdle_plot_data) == 8)


# Starting rents are building-level advertised starting prices.
# They are not confirmed lease rates or a broad sample of the market.

starting_rent_lines <- clarington_gardens_starting_rents |>
  transmute(
    unit_type = if_else(
      bedrooms == 1,
      "1 bedroom",
      "2 bedrooms"
    ),
    
    observed_starting_rent = monthly_starting_rent
  )

stopifnot(
  nrow(starting_rent_lines) == 2,
  !anyDuplicated(starting_rent_lines$unit_type)
)


rent_hurdle_plot <- ggplot(
  rent_hurdle_plot_data,
  aes(
    x = cost_case,
    y = required_monthly_rent,
    fill = charge_case
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_hline(
    data = starting_rent_lines,
    aes(yintercept = observed_starting_rent),
    inherit.aes = FALSE,
    linetype = "dashed",
    colour = "black",
    linewidth = 0.7
  ) +
  facet_wrap(~ unit_type) +
  scale_y_continuous(
    labels = scales::label_dollar(prefix = "$"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "Illustrative rents required to reach a 6% yield on cost",
    
    subtitle = paste(
      "Hypothetical 45-unit project;",
      "5% vacancy and 35% operating-expense ratio"
    ),
    
    x = NULL,
    y = "Monthly rent per unit",
    
    fill = "Development-charge case",
    
    caption = paste(
      "Dashed lines: advertised Clarington Gardens starting rents.",
      "Bars: modeled rent hurdles, excluding resident-paid utilities.",
      "\nSource: Clarington Gardens listing; Altus Group (2026);",
      "Clarington and Durham development-charge schedules;",
      "author's calculations.",
      "\nRental reductions are conditional; costs, unit mix, efficiency,",
      "vacancy, expenses and yield hurdle are scenario assumptions."
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0)
  )

print(rent_hurdle_plot)

write_csv(
  rent_hurdle_plot_data,
  file.path(
    scenario_output_dir,
    "rent_hurdle_plot_data.csv"
  )
)

write_csv(
  starting_rent_lines,
  file.path(
    scenario_output_dir,
    "rent_hurdle_reference_rents.csv"
  )
)

ggsave(
  filename = file.path(
    scenario_output_dir,
    "rent_hurdle_and_charge_sensitivity.png"
  ),
  plot = rent_hurdle_plot,
  width = 11,
  height = 7,
  dpi = 600
)

# ------------------------------------------------------------------------------
# 22. Regression-to-demographic scenario bridge
# ------------------------------------------------------------------------------

# The quadratic regression predicts 2021 senior-maintainer renter shares.
# This step applies historical observed and modeled shares to the same
# illustrative 2035 household estimate.

# These are stock sensitivities, not forecasts of future demand,
# prospective tenants, project capture or occupancy.

quadratic_diagnostics_path <- file.path(
  "outputs",
  "regression",
  "income_quadratic_diagnostics.csv"
)

quadratic_cv_path <- file.path(
  "outputs",
  "regression",
  "income_quadratic_cv_predictions.csv"
)

stopifnot(
  file.exists(quadratic_diagnostics_path),
  file.exists(quadratic_cv_path)
)

clarington_diagnostics <- read_csv(
  quadratic_diagnostics_path,
  show_col_types = FALSE
) |>
  filter(dguid == "2021A00053518017")

clarington_quadratic_cv <- read_csv(
  quadratic_cv_path,
  show_col_types = FALSE
) |>
  filter(dguid == "2021A00053518017")

stopifnot(
  nrow(clarington_diagnostics) == 1,
  nrow(clarington_quadratic_cv) == 1,
  !is.na(clarington_diagnostics$senior_renter_share),
  !is.na(clarington_diagnostics$quadratic_fitted),
  !is.na(clarington_quadratic_cv$quadratic_prediction)
)


# Using the existing 2035 interpolated-headship scenario.
# Keeping the unrounded household estimate for the calculation.

household_scenario <- clarington_senior_household_scenarios |>
  filter(scenario == "Interpolated HNA headship trend")

stopifnot(
  nrow(household_scenario) == 1,
  !is.na(household_scenario$estimated_senior_households),
  household_scenario$estimated_senior_households > 0
)


regression_demographic_bridge <- tibble(
  geography = "Clarington",
  
  historical_benchmark_year = 2021,
  
  scenario_year = 2035,
  
  share_benchmark = c(
    "Observed 2021 census share",
    "Quadratic held-out 2021 prediction",
    "Quadratic full-sample 2021 fitted share"
  ),
  
  senior_renter_share_percent = c(
    clarington_diagnostics$senior_renter_share,
    clarington_quadratic_cv$quadratic_prediction,
    clarington_diagnostics$quadratic_fitted
  ),
  
  illustrative_2035_senior_households =
    household_scenario$estimated_senior_households
) |>
  mutate(
    illustrative_2035_senior_renter_households =
      illustrative_2035_senior_households *
      senior_renter_share_percent / 100,
    
    illustrative_2035_senior_renter_households_rounded =
      round(illustrative_2035_senior_renter_households),
    
    hypothetical_project_units =
      sum(project_units$number_of_units)
  )

stopifnot(
  all(!is.na(regression_demographic_bridge$senior_renter_share_percent)),
  all(regression_demographic_bridge$senior_renter_share_percent >= 0),
  all(regression_demographic_bridge$senior_renter_share_percent <= 100)
)

print(regression_demographic_bridge, width = Inf)

write_csv(
  regression_demographic_bridge,
  file.path(
    scenario_output_dir,
    "regression_demographic_scenario_bridge.csv"
  )
)




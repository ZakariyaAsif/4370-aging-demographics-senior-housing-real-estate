# ADMS 4370 A (F26)
# Final Project
# Zakariya Asif
# Stage 1: Data Preparation

# checking working directory
getwd()

# Extracting relevant Ontario municipality data from CSV download.

# ------------------------------------------------------------------------------
# 1. Packages and file paths
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages("readr")

library(readr)

# Working directory: Final report/
raw_file <- file.path(
  "raw_data",
  "age_of_primary_household_maint_by_tenure_98-10-0232-01_extract",
  "98100232.csv"
)

metadata_file <- file.path(
  "raw_data",
  "age_of_primary_household_maint_by_tenure_98-10-0232-01_extract",
  "98100232_MetaData.csv"
)

output_dir <- "processed_data"

# Stop immediately if a path is incorrect.
stopifnot(file.exists(raw_file))
stopifnot(file.exists(metadata_file))

# ------------------------------------------------------------------------------
# 2. Assigning clear names to the raw CSV columns
# ------------------------------------------------------------------------------

column_names <- c(
  "ref_date",
  "geo",
  "dguid",
  "dwelling_type",
  "household_type",
  "statistic",
  "age_maintainer",
  "coordinate",
  "total_tenure",
  "total_tenure_symbol",
  "owner",
  "owner_symbol",
  "renter",
  "renter_symbol",
  "band_housing",
  "band_housing_symbol"
)

# ------------------------------------------------------------------------------
# 3. Defining the extraction criteria
# ------------------------------------------------------------------------------

senior_age_groups <- c(
  "65 to 74 years",
  "75 to 84 years",
  "85 years and over"
)

ontario_csd_prefix <- "2021A000535"

# ------------------------------------------------------------------------------
# 4. Reading the large CSV file in chunks and retaining matching rows
# ------------------------------------------------------------------------------

# A list to hold the filtered part of each chunk.
filtered_chunks <- list()

# Count chunks that coutain at least one matching row.
matching_chunk_count <- 0L

# Counting the total number of raw rows processed.
rows_processed <- 0

extract_chunk <- function(chunk, pos) {
  
  # 'pos' is supplied by read_csv_chunked().
  rows_processed <<- rows_processed + nrow(chunk)
  
  keep <- !is.na(chunk$dguid) &
    startsWith(chunk$dguid, ontario_csd_prefix) &
    chunk$dwelling_type == "Total - Structural type of dwelling" &
    chunk$household_type == "Total - Household type including family structure" &
    chunk$statistic == "Number of private households" &
    chunk$age_maintainer %in% senior_age_groups
  
  # Avoid retaining rows where a filter evaluates to NA.
  keep[is.na(keep)] <- FALSE
  
  selected <- chunk[keep, ]
  
  if(nrow(selected) > 0) {
    matching_chunk_count <<- matching_chunk_count + 1L
    filtered_chunks[[matching_chunk_count]] <<- selected
  }
  
  # Progress message after approximately each 500,000 rows.
  if(rows_processed %% 500000 == 0) {
    message("Rows processed: ", 
            format(rows_processed, big.mark = ","))
  }
}

callback <- SideEffectChunkCallback$new(extract_chunk)

read_csv_chunked(
  file = raw_file,
  callback = callback,
  chunk_size = 50000,
  
  # Supplying own column names and skipping the source header.
  col_names = column_names,
  skip = 1,
  
  # Read values as text initially, including symbols and missing values.
  col_types = cols(.default = col_character()),
  
  # Preserve blank status fields as blank strings.
  na = character(),
  
  show_col_types = FALSE,
  progress = TRUE
)

message(
  "Finished. Raw rows processed: ",
  format(rows_processed, big.mark = ",")
)

# ------------------------------------------------------------------------------
# 5. Combining and inspecting the extracted data
# ------------------------------------------------------------------------------

if(length(filtered_chunks) == 0) {
  stop("No matching rows were found. Check the DGUID prefix ",
       "and the exact category labels in the metadata.")
}

senior_tenure_extract <- do.call(rbind, filtered_chunks)

# Basic structure
dim(senior_tenure_extract)
names(senior_tenure_extract)
head(senior_tenure_extract)

# Checking the categories that actually survived the filter.
unique(senior_tenure_extract$dwelling_type)
unique(senior_tenure_extract$household_type)
unique(senior_tenure_extract$statistic)
unique(senior_tenure_extract$age_maintainer)

# Number of distinct geographic identifiers
length(unique(senior_tenure_extract$dguid))

# Number of rows by age group
table(senior_tenure_extract$age_maintainer, useNA = "ifany")

# ------------------------------------------------------------------------------
# 6. Checking Clarington
# ------------------------------------------------------------------------------

clarington <- senior_tenure_extract[
  senior_tenure_extract$dguid == "2021A00053518017",
  c(
    "geo",
    "dguid",
    "age_maintainer",
    "total_tenure",
    "total_tenure_symbol",
    "renter",
    "renter_symbol"
  )
]

clarington

# ------------------------------------------------------------------------------
# 7. Checking for duplicate municipality / age-group rows
# ------------------------------------------------------------------------------

duplicate_rows <- duplicated(
  senior_tenure_extract[
    ,
    c("dguid", "age_maintainer")
  ]
)

sum(duplicate_rows)

# ------------------------------------------------------------------------------
# 8. Inspecting symbols and unavailable values
# ------------------------------------------------------------------------------
table(senior_tenure_extract$total_tenure_symbol,
  useNA = "ifany"
)

table(senior_tenure_extract$renter_symbol,
      useNA = "ifany")

# Inspecting rows where either required symbol is non-blank.
flagged_rows <- senior_tenure_extract[
  senior_tenure_extract$total_tenure_symbol != "" |
    senior_tenure_extract$renter_symbol != "",
  c(
    "geo",
    "dguid",
    "age_maintainer",
    "total_tenure",
    "total_tenure_symbol",
    "renter",
    "renter_symbol"
  )
]

head(flagged_rows, 20)
nrow(flagged_rows)

# ------------------------------------------------------------------------------
# 9. Saving the filtered extract
# ------------------------------------------------------------------------------

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

extract_path <- file.path(
  output_dir,
  "ontario_senior_household_tenure_extract.csv"
)

write_csv(
  senior_tenure_extract,
  file = extract_path,
  na = ""
)

message("Saved extract to: ", normalizePath(extract_path))

# ------------------------------------------------------------------------------
# 10. Preparing tenure counts and status flags
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages("dplyr")

library(dplyr)

tenure_checked <- senior_tenure_extract |>
  mutate(
    
    # Keeping original text columns; creating separate numeric versions.
    total_tenure_num = suppressWarnings(
      as.numeric(total_tenure)
    ),
    
    renter_num = suppressWarnings(
      as.numeric(renter)
    ),
    
    # A non-blank symbol is flagged for review.
    # This is deliberately conservative until symbol definitions have been reviewed in the metadata
    total_flagged = !is.na(total_tenure_symbol) &
      total_tenure_symbol != "",
    
    renter_flagged = !is.na(renter_symbol) &
      renter_symbol != ""
  )

# ------------------------------------------------------------------------------
# 11. Calculating the combined senior-maintainer renter share
# ------------------------------------------------------------------------------

senior_tenure_by_csd <- tenure_checked |>
  group_by(dguid) |>
  summarise(
    
    geo = first(geo),
    
    n_age_rows = n(),
    
    n_age_groups = n_distinct(age_maintainer),
    
    any_flag = any(total_flagged | renter_flagged),
    
    complete_counts = all(
      !is.na(total_tenure_num) &
        !is.na(renter_num)
    ),
    
    # Do not use na.rm = TRUE here:
    # a missing age-band count should make the sum unavailable.
    senior_households = sum(total_tenure_num),
    
    senior_renter_households = sum(renter_num),
    
    .groups = "drop"
  ) |>
  mutate(
    
    usable_tenure =
      n_age_rows == 3 &
      n_age_groups == 3 &
      !any_flag &
      complete_counts &
      !is.na(senior_households) &
      !is.na(senior_renter_households) &
      senior_households > 0 &
      senior_renter_households >= 0 &
      senior_renter_households <= senior_households,
    
    senior_renter_share = if_else(
      usable_tenure,
      100 * senior_renter_households / senior_households,
      NA_real_
    )
  )

# ------------------------------------------------------------------------------
# 12. Checking the combined outcome
# ------------------------------------------------------------------------------

# Number of subdivisions
nrow(senior_tenure_by_csd)

# Usable versus unusable rates
table(senior_tenure_by_csd$usable_tenure,
  useNA = "ifany")

# Reasons to investigate
sum(senior_tenure_by_csd$any_flag)

sum(senior_tenure_by_csd$senior_households == 0,
    na.rm = TRUE)

# Distribution amongst usable subdivisions
summary(senior_tenure_by_csd$senior_renter_share)

# Checking Clarington
senior_tenure_by_csd |>
  filter(dguid == "2021A00053518017")

print(senior_tenure_by_csd |>
        filter(dguid == "2021A00053518017"),
      width = Inf)

# ------------------------------------------------------------------------------
# 13. Joining to the preliminary predictor data (Temporary)
# ------------------------------------------------------------------------------
# TEMPORARY FEASIBILITY CHECK ONLY
# Uses the presentation-stage predictor file.
# Not used to create the final analysis dataset.

predictor_file <- file.path(
  "..",
  "Presentation",
  "Unorganized Presentation Files",
  "ontario_census_preliminary.csv"
)

# Optional check in reproducible workflow;
# I want to avoid any dependency- and reproducibility- related issues.
# As such, wrapping the entire block in the following:

if(file.exists(predictor_file)) {
  
  predictors_preliminary <- read_csv(
  predictor_file,
  show_col_types = FALSE
)
  # Confirming the predictor file has one row per DGUID.
  sum(duplicated(predictors_preliminary$DGUID))
  
  # Confirming the tenure table has one row per DGUID.
  sum(duplicated(senior_tenure_by_csd$dguid))
  # Join without discarding unmatched predictor observations.
  feasibility_join <- predictors_preliminary |>
  left_join(senior_tenure_by_csd,
            by = c("DGUID" = "dguid"))
  # Checking the join
  # Number of predictor observations
  nrow(predictors_preliminary)
  
  # Number of rows after the join
  nrow(feasibility_join)

  # Predictor municipalities without a tenure match
  sum(is.na(feasibility_join$n_age_rows))

  # Municipalities with a usable senior-tenure outcome
  sum(feasibility_join$usable_tenure %in% TRUE)

  # Checking Clarington's joined data
  feasibility_join |>
    filter(DGUID == "2021A00053518017") |>
    select(
      municipality,
      population,
      age65_share,
      median_aftertax_income,
      density,
      senior_households,
      senior_renter_households,
      senior_renter_share,
      usable_tenure
    )

  print(feasibility_join |>
        filter(DGUID == "2021A00053518017") |>
        select(
          municipality,
          population,
          age65_share,
          median_aftertax_income,
          density,
          senior_households,
          senior_renter_households,
          senior_renter_share,
          usable_tenure
        ),
      width = Inf)
  
} else {
  
  message( "Temporary presentation-stage predictor file not found; ",
           "skipping Step 13."
  )
}
# ------------------------------------------------------------------------------
# 14. Original Census Profile source and temporary extraction
# ------------------------------------------------------------------------------

profile_zip <- file.path(
  "raw_data",
  "98-401-X2021021_eng_CSV.zip"
)

stopifnot(file.exists(profile_zip))

# Inspecting the files inside the ZIP
profile_zip_contents <- unzip(
  profile_zip,
  list=TRUE
)

profile_zip_contents

# Extracting the profile CSV to a temporary directory
profile_data_name <- "98-401-X2021021_English_CSV_data.csv"

stopifnot(profile_data_name %in% profile_zip_contents$Name)

profile_temp_dir <- file.path(
  tempdir(),
  "adms4370_census_profile"
)

dir.create(
  profile_temp_dir,
  recursive=TRUE,
  showWarnings = FALSE
)

unzip(
  profile_zip,
  files = profile_data_name,
  exdir = profile_temp_dir
)

profile_data_file <- file.path(
  profile_temp_dir,
  profile_data_name
)

stopifnot(file.exists(profile_data_file))

# ------------------------------------------------------------------------------
# 15. Census Profile column names
# ------------------------------------------------------------------------------

profile_column_names <- c(
  "census_year",
  "dguid",
  "alt_geo_code",
  "geo_level",
  "geo_name",
  "tnr_sf",
  "tnr_lf",
  "data_quality_flag",
  "characteristic_id",
  "characteristic_name",
  "characteristic_note",
  "c1_count_total",
  "c1_symbol",
  "c2_count_men",
  "c2_symbol",
  "c3_count_women",
  "c3_symbol",
  "c10_rate_total",
  "c10_symbol",
  "c11_rate_men",
  "c11_symbol",
  "c12_rate_women",
  "c12_symbol"
)

# Verifying header separately
profile_header <- readLines(
  profile_data_file,
  n = 1,
  warn = FALSE
)

profile_header
length(profile_column_names)

# ------------------------------------------------------------------------------
# 16. Extracting the predictor characteristics
# ------------------------------------------------------------------------------

profile_characteristic_ids <- c(
  "1",    # Population, 2021
  "6",    # Population density
  "24",   # Population aged 65 and over
  "244"   # Median after-tax household income
)

profile_chunks <- list()
profile_matching_chunks <- 0L
profile_rows_processed <- 0

extract_profile_chunk <- function(chunk, pos) {
  
  profile_rows_processed <<-
    profile_rows_processed + nrow(chunk)
  
  keep <- !is.na(chunk$dguid) &
    startsWith(chunk$dguid, "2021A000535") &
    chunk$geo_level == "Census subdivision" &
    chunk$characteristic_id %in% profile_characteristic_ids
  
  keep[is.na(keep)] <- FALSE
  
  selected <- chunk[keep, ]
  
  if (nrow(selected) > 0) {
    profile_matching_chunks <<-
      profile_matching_chunks + 1L
    
    profile_chunks[[profile_matching_chunks]] <<-
      selected
  }
}

profile_callback <- SideEffectChunkCallback$new(
  extract_profile_chunk
)

read_csv_chunked(
  file = profile_data_file,
  callback = profile_callback,
  chunk_size = 50000,
  
  col_names = profile_column_names,
  skip = 1,
  
  col_types = cols(.default = col_character()),
  
  # Preserve blank symbol fields.
  na = character(),
  
  # Explicit source encoding.
  locale = locale(encoding = "Windows-1252"),
  
  show_col_types = FALSE,
  progress = TRUE
)

# Combining extracted rows.
if(length(profile_chunks) == 0) {
  stop(
    "No profile records found. Check the geographic prefix, ",
    "geographic level and characteristic IDs."
  )
}

profile_extract <- do.call(
  rbind,
  profile_chunks
)

message(
  "Profile rows processed: ",
  format(profile_rows_processed, big.mark = ",")
)

dim(profile_extract)

table(
  profile_extract$characteristic_id,
  useNA = "ifany"
)

length(unique(profile_extract$dguid))

# Validation check: characteristic names.
profile_extract |>
  distinct(
    characteristic_id,
    characteristic_name
  ) |>
  arrange(
    as.integer(characteristic_id)
  )

# Checking uniqueness of record for each subdivision and selected characteristic.
profile_duplicates <- profile_extract |>
  count(
    dguid,
    characteristic_id,
    name = "n"
  ) |>
  filter(n > 1)

profile_duplicates

# Checking Clarington against the source
profile_clarington <- profile_extract |>
  filter(dguid == "2021A00053518017") |>
  select(
    geo_name,
    characteristic_id,
    characteristic_name,
    c1_count_total,
    c1_symbol,
    c10_rate_total,
    c10_symbol,
    data_quality_flag,
    tnr_sf,
    tnr_lf
  ) |>
  arrange(as.integer(characteristic_id))

print(
  profile_clarington,
  width = Inf
)

# Inspecting symbols and quality flags
table(
  profile_extract$c1_symbol,
  useNA = "ifany"
)

table(
  profile_extract$c10_symbol,
  useNA = "ifany"
)

table(
  profile_extract$data_quality_flag,
  useNA = "ifany"
)

# ------------------------------------------------------------------------------
# 17. Selecting predictor values and corresponding status symbols
# ------------------------------------------------------------------------------

profile_long <- profile_extract |>
  mutate(
    
    predictor = case_when(
      characteristic_id == "1"   ~ "population_2021",
      characteristic_id == "6"   ~ "density",
      characteristic_id == "24"  ~ "age65_share",
      characteristic_id == "244" ~ "median_aftertax_income",
      TRUE ~ NA_character_
    ),
    
    value_text = if_else(
      characteristic_id == "24",
      c10_rate_total,
      c1_count_total
    ),
    
    value_symbol = if_else(
      characteristic_id == "24",
      c10_symbol,
      c1_symbol
    ),
    
    # Keep the source text and symbol as well as the numeric value.
    value_numeric = suppressWarnings(
      as.numeric(value_text)
    )
  )

# Checking conversion problems
profile_conversion_issues <- profile_long |>
  filter(
    value_text != "",
    !is.na(value_text),
    is.na(value_numeric)
  ) |>
  select(
    geo_name,
    dguid,
    predictor,
    value_text,
    value_symbol
  )

profile_conversion_issues

# ------------------------------------------------------------------------------
# 18. Reshaping predictors to one row per subdivision
# ------------------------------------------------------------------------------

# Install once if needed:
# install.packages("tidyr")
library(tidyr)

# Constructing numeric predictor table.
profile_values <- profile_long |>
  select(
    dguid,
    predictor,
    value_numeric
  ) |>
  pivot_wider(
    names_from = predictor,
    values_from = value_numeric
  )

# Creating a parallel table of the corresponding symbols.
profile_symbols <- profile_long |>
  select(
    dguid,
    predictor,
    value_symbol
  ) |>
  pivot_wider(
    names_from = predictor,
    values_from = value_symbol,
    names_glue = "{predictor}_symbol"
  )

# Retain geographic information.
profile_geography <- profile_long |>
  distinct(
    dguid,
    geo_name,
    geo_level,
    data_quality_flag,
    tnr_sf,
    tnr_lf,
  )

# Checking to make sure there's one row per subdivision.
sum(duplicated(profile_geography$dguid))
sum(duplicated(profile_values$dguid))
sum(duplicated(profile_symbols$dguid))

# Joining the three pieces.
profile_predictors <- profile_geography |>
  left_join(
    profile_values,
    by = "dguid"
  ) |>
  left_join(
    profile_symbols,
    by = "dguid"
  )

# Inspecting result
dim(profile_predictors)

names(profile_predictors)

profile_predictors |>
  filter(dguid == "2021A00053518017") |>
  print(width = Inf)

# ------------------------------------------------------------------------------
# 19. Joining the tenure outcome to the original-profile predictors
# ------------------------------------------------------------------------------

analysis_joined <- senior_tenure_by_csd |>
  full_join(
    profile_predictors,
    by = "dguid"
  )

# Checking both directions:
# Tenure subdivision identifiers missing from the profile
tenure_not_in_profile <- anti_join(
  senior_tenure_by_csd,
  profile_predictors,
  by = "dguid"
)

# Profile subdivision identifiers missing from the tenure table
profile_not_in_tenure <- anti_join(
  profile_predictors,
  senior_tenure_by_csd,
  by = "dguid"
)

nrow(tenure_not_in_profile)
nrow(profile_not_in_tenure)

tenure_not_in_profile
profile_not_in_tenure

sum(duplicated(analysis_joined$dguid))

# ------------------------------------------------------------------------------
# 20. Defining initial analysis criteria
# ------------------------------------------------------------------------------

analysis_flagged <- analysis_joined |>
  mutate(
    
    # Missing symbols are treated as needing review rather than automatically 
    # interpreted as clean.
    population_symbol_ok = 
      !is.na(population_2021_symbol) &
      population_2021_symbol == "",
    
    density_symbol_ok =
      !is.na(density_symbol) &
      density_symbol == "",
    
    age_symbol_ok = 
      !is.na(age65_share_symbol) &
      age65_share_symbol == "",
    
    income_symbol_ok =
      !is.na(median_aftertax_income_symbol) &
      median_aftertax_income_symbol == "",
    
    population_ok =
      !is.na(population_2021) &
      population_2021 >= 5000 &
      population_symbol_ok,
    
    age_ok =
      !is.na(age65_share) &
      age65_share >= 0 &
      age65_share <= 100 &
      age_symbol_ok,
    
    income_ok =
      !is.na(median_aftertax_income) &
      median_aftertax_income > 0 &
      income_symbol_ok,
    
    density_ok =
      !is.na(density) &
      density >= 0 &
      density_symbol_ok,
    
    outcome_ok =
      !is.na(usable_tenure) &
      usable_tenure,
    
    include_initial =
      population_ok &
      age_ok &
      income_ok &
      density_ok &
      outcome_ok
  )

# ------------------------------------------------------------------------------
# 21. Initial sample checks
# ------------------------------------------------------------------------------

nrow(analysis_flagged)

table(
  analysis_flagged$outcome_ok,
  useNA = "ifany"
)

table(
  analysis_flagged$population_ok,
  useNA = "ifany"
)

table(
  analysis_flagged$include_initial,
  useNA = "ifany"
)

# Non-mutually-exclusive failure counts
sample_checks <- data.frame(
  check = c(
    "No usable tenure outcome",
    "Population criterion not met",
    "Age predictor unavailable or flagged",
    "Income predictor unavailable or flagged",
    "Density predictor unavailable or flagged"
  ),
  
  n = c(
    sum(!analysis_flagged$outcome_ok),
    sum(!analysis_flagged$population_ok),
    sum(!analysis_flagged$age_ok),
    sum(!analysis_flagged$income_ok),
    sum(!analysis_flagged$density_ok)
  )
)

sample_checks

# Inspecting Clarington:
analysis_flagged |>
  filter(dguid == "2021A00053518017") |>
  select(
    dguid,
    geo,
    geo_name,
    population_2021,
    density,
    age65_share,
    median_aftertax_income,
    senior_households,
    senior_renter_households,
    senior_renter_share,
    outcome_ok,
    include_initial
  ) |>
  print(width = Inf)

# ------------------------------------------------------------------------------
# 22. Creating and saving analysis-ready datasets
# ------------------------------------------------------------------------------

analysis_data_initial <- analysis_flagged |>
  filter(include_initial) |>
  mutate(
    
    # Convenient units for regression interpretation.
    income_10k = median_aftertax_income / 10000,
    
    # Proposed urbanization proxy.
    log_density = log1p(density)
  )

# Audit table: includes excluded rows and flags.
write_csv(
  analysis_flagged,
  file.path(
    output_dir,
    "ontario_analysis_joined_with_flags.csv"
  ),
  na = ""
)

# Initial complete-case analysis dataset.
write_csv(
  analysis_data_initial,
  file.path(
    output_dir,
    "ontario_senior_tenure_analysis_initial.csv"
  ),
  na = ""
)

# ------------------------------------------------------------------------------
# 23. Inspecting the distribution of senior-household denominators
# ------------------------------------------------------------------------------

summary(analysis_data_initial$senior_households)

quantile(
  analysis_data_initial$senior_households,
  probs = c(0, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 1)
)

analysis_data_initial |>
  arrange(senior_households) |>
  select(
    geo,
    senior_households,
    senior_renter_households,
    senior_renter_share
  ) |>
  print(n = 15, width = Inf)

# ------------------------------------------------------------------------------
# 24. Inspecting the 10 quality-flagged municipalities
# ------------------------------------------------------------------------------

quality_flagged <- analysis_data_initial |>
  filter(data_quality_flag != "00000") |>
  select(
    geo,
    data_quality_flag,
    tnr_sf,
    tnr_lf,
    senior_households,
    senior_renter_share
  )

print(
  quality_flagged,
  n = Inf,
  width = Inf
)
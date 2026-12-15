# 04_descriptive_results.R

library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)

# Use the imported dataset
data <- fdata

# Remove accidental spaces around column names
names(data) <- trimws(names(data))

# Check for duplicate column names
stopifnot(!anyDuplicated(names(data)))

# --------------------------------------------------
# 1. Identify variables
# --------------------------------------------------

# Respondent profile
profile_vars <- c(
  "State (Location)",
  "Emirate within which the Facility is located",
  "Local Government Area within which the Facility is located",
  "What is your role in this facility?",
  "Gender"
)

profile_numeric <- c(
  "Age",
  "How many years have you worked in immunization services?"
)

# Facility readiness indicators
readiness_vars <- c(
  "A2_Committee",
  "A3_Microplan",
  "A4_StaffTrainedNVDP",
  "A5_SupervisionFrequency",
  "A6_Feedback",
  "B1_Trained Vaccinators",
  "B2_Number of vaccinators",
  "B2_SupportStaff",
  "B3_AEFITraining",
  "B4_Training12mo",
  "C1_ColdChainEquip",
  "C2_TempMonitoring",
  "C3_BackupPower",
  "C4_StockMgmt",
  "C5_Stockout",
  "C7_WhichVaccine",
  "C8_StockoutDays",
  "D1_Budget",
  "D2_PastFunding",
  "E1_Registers",
  "E2_TimelyReporting",
  "E3_AEFITools",
  "E4_MonitoringTools",
  "F1_OutreachH2R",
  "F2_PPE",
  "F3_ReverseLogistics",
  "F4. Functional cold box and vaccine carrier availability",
  "G1_CommunityMobilization",
  "G2_RiskComm",
  "G3_CommunityEngagement",
  "G4_StakeholderParticipation",
  "G5_SessionDelays",
  "G6_DelayReasons",
  "Workforce readiness"
)

# Primary outcomes
outcome_vars <- c(
  "respondent-reported timely rollout",
  "respondent-reported effective deployment",
  "Community Turnout"
)

# Variables expected to contain numerical measurements
numeric_candidates <- c(
  profile_numeric,
  "B2_Number of vaccinators",
  "C8_StockoutDays",
  "Turnout percentage"
)

# Identify which candidate variables are actually numeric
numeric_vars <- intersect(numeric_candidates, names(data))
numeric_vars <- numeric_vars[
  vapply(data[numeric_vars], is.numeric, logical(1))
]

# Include non-numeric age and experience in frequency tables
profile_frequency_vars <- c(
  profile_vars,
  setdiff(profile_numeric, numeric_vars)
)

# Keep count-type readiness variables in the frequency tables
readiness_frequency_vars <- setdiff(
  readiness_vars,
  numeric_vars
)

# Include turnout percentage in the frequency table if it is not numeric
outcome_frequency_vars <- c(
  outcome_vars,
  setdiff("Turnout percentage", numeric_vars)
)

# Check that all expected columns exist
required_vars <- unique(c(
  profile_vars,
  profile_numeric,
  readiness_vars,
  outcome_vars,
  "Turnout percentage"
))

missing_vars <- setdiff(required_vars, names(data))

if (length(missing_vars) > 0) {
  stop(paste("Check these missing column names:",
             paste(missing_vars, collapse = ", ")))
}

# Check the total number of records
nrow(data)

if (nrow(data) != 619) {
  warning("The dataset does not contain the expected 619 records.")
}

# --------------------------------------------------
# 2. Create frequency tables
# --------------------------------------------------

# Calculate counts and percentages using valid denominators
make_frequency <- function(df, vars) {
  
  df %>%
    select(all_of(vars)) %>%
    mutate(across(everything(), as.character)) %>%
    pivot_longer(
      everything(),
      names_to = "variable",
      values_to = "response"
    ) %>%
    mutate(
      response = trimws(response),
      response = if_else(
        is.na(response) | response == "",
        "<missing>",
        response
      )
    ) %>%
    count(variable, response, name = "n") %>%
    group_by(variable) %>%
    mutate(
      total_N = sum(n),
      missing_n = sum(n[response == "<missing>"]),
      valid_N = total_N - missing_n,
      percentage = if_else(
        response == "<missing>",
        NA_real_,
        100 * n / valid_N
      )
    ) %>%
    ungroup()
}

# Respondent profile
profile_summary <- make_frequency(
  data, profile_frequency_vars
)

# Readiness indicators
readiness_summary <- make_frequency(
  data, readiness_frequency_vars
)

# Outcomes
outcome_summary <- make_frequency(
  data, outcome_frequency_vars
)

# --------------------------------------------------
# 3. Summarise numerical variables
# --------------------------------------------------

numeric_summary <- data %>%
  summarise(across(
    all_of(numeric_vars),
    list(
      valid_n = ~ sum(!is.na(.x)),
      missing_n = ~ sum(is.na(.x)),
      mean = ~ mean(.x, na.rm = TRUE),
      SD = ~ sd(.x, na.rm = TRUE),
      median = ~ median(.x, na.rm = TRUE),
      IQR = ~ IQR(.x, na.rm = TRUE)
    )
  ))

# --------------------------------------------------
# 4. Check denominators
# --------------------------------------------------

frequency_tables <- bind_rows(
  profile_summary,
  readiness_summary,
  outcome_summary
)

frequency_checks <- frequency_tables %>%
  group_by(variable) %>%
  summarise(
    total_N = first(total_N),
    valid_N = first(valid_N),
    missing_n = first(missing_n),
    category_n = sum(n[response != "<missing>"]),
    .groups = "drop"
  ) %>%
  mutate(
    check = total_N == nrow(data) &
      category_n == valid_N &
      valid_N + missing_n == total_N
  )

numeric_checks <- tibble(
  variable = numeric_vars,
  total_N = nrow(data),
  valid_N = vapply(data[numeric_vars],
                   function(x) sum(!is.na(x)), numeric(1)),
  missing_n = vapply(data[numeric_vars],
                     function(x) sum(is.na(x)), numeric(1)),
  category_n = NA_real_
) %>%
  mutate(check = valid_N + missing_n == total_N)

denominator_checks <- bind_rows(
  frequency_checks,
  numeric_checks
)

# View denominator checks
View(denominator_checks)


# --------------------------------------------------
# 6. Export results
# --------------------------------------------------

write_xlsx(profile_summary,
          "outputs/tables/respondent_profile.xlsx")

write_xlsx(numeric_summary,
          "outputs/tables/numeric_summary.xlsx")

write_xlsx(readiness_summary,
          "outputs/tables/readiness_indicators.xlsx")

write_xlsx(outcome_summary,
          "outputs/tables/outcome_distributions.xlsx" )

write_xlsx(denominator_checks,
          "outputs/tables/denominator_checks.xlsx")

message("Descriptive analysis completed.")
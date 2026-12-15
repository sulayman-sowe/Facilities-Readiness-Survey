

library(readxl)

fname <- file.choose()
fname

file.exists(fname)

fdata <- read_xlsx(fname)


# Check spacing/capitalization inconsistencies detected among the matching facility-location groups.

library(dplyr)

facility_name_check <- fdata %>%
  mutate(
    name_clean = tolower(gsub("\\s+", " ", trimws(`Facility Name`)))
  ) %>%
  filter(!is.na(name_clean), name_clean != "") %>%
  group_by(
    `State (Location)`,
    `Emirate within which the Facility is located`,
    `Local Government Area within which the Facility is located`,
    name_clean
  ) %>%
  summarise(
    records = n(),
    different_names = n_distinct(`Facility Name`),
    names_entered = paste(unique(`Facility Name`), collapse = " | "),
    .groups = "drop"
  ) %>%
  filter(records > 1, different_names > 1)

facility_name_check  # No rows returned: no spacing/capitalization inconsistencies detected among 
                     # the matching facility-location groups.
# Save data from the largest outbreak

# Import libraries

library(readr)
library(dplyr)
library(tidyr)

# Import functions

source("functions/outbreak_detection_function.R")

# Import data

pcr_data <- read_csv("X:/Pseudononymised data/pcr_data.csv")
pii_data <- read_csv("X:/Pseudononymised data/pii_data.csv")

# Prepare the data

pcr_data <- pcr_data %>%
  mutate(
    sample_date = as.Date(sample_date),
    result = tolower(result)
  ) %>%
  filter(result == "positive") %>%
  arrange(carehome_letter, sample_date)

# Detect outbreaks

outbreak_cases <- detect_outbreaks(pcr_data)

# Outbreak summary
# Size of the outbreak based total cases with unique id
# One person can test positive multiple times but it is only one case

outbreak_summary <- outbreak_cases %>%
  group_by(carehome_letter, outbreak_id) %>%
  summarise(
    n_cases = n_distinct(person_id),
    first_case = min(sample_date),
    last_case = max(sample_date),
    duration = as.numeric(last_case - first_case) + 1,
    .groups = "drop"
  ) %>%
  arrange(desc(n_cases))

# Identify the largest outbreak

largest_outbreak <- outbreak_summary %>%
  slice_max(
    order_by = n_cases,
    n = 1,
    with_ties = FALSE
  )

# Extract PCR records from the largest outbreak

largest_outbreak_PCR <- outbreak_cases %>%
  semi_join(
    largest_outbreak,
    by = c("carehome_letter", "outbreak_id")
  )

# Extract PII data for individuals in the largest outbreak

largest_outbreak_PII <- pii_data %>%
  semi_join(
    largest_outbreak_PCR %>%
      distinct(carehome_letter, person_id),
    by = c("carehome_letter", "person_id")
  )

# Save both datasets

output_folder <- "C:/Users/Irene.GarciaMunoz/OneDrive - UK Health Security Agency/Documents/GitHub/care_home_inference_project/data"

dir.create(
  output_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  largest_outbreak_PCR,
  file.path(output_folder, "largest_outbreak_PCR.csv")
)

write_csv(
  largest_outbreak_PII,
  file.path(output_folder, "largest_outbreak_PII.csv")
)
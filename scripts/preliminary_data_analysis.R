#Preliminary data analysis

# Import libraries

library(dplyr)
library(readr)
library(lubridate)

# Import data

pcr_data <- read_csv("X:/Pseudononymised data/pcr_data.csv")
pii_data <- read_csv("X:/Pseudononymised data/pii_data.csv")

# When was the first and last test sampled?
first_date <- min(pcr_data$sample_date, na.rm = TRUE)
last_date  <- max(pcr_data$sample_date, na.rm = TRUE)

# How many people participated in the study?
total_people <- pcr_data %>%
  summarise(n_people = n_distinct(person_id))

# How many tests where done during the study?
total_tests <- nrow(pcr_data)
tests_by_home <- pcr_data %>%
  group_by(carehome_letter) %>%
  summarise(
    total_tests = n(),
    .groups = "drop"
  )

# How many of those were positive tests?
positive_tests <- pcr_data %>%
  filter(tolower(result) == "positive") %>%
  nrow()

# What was the positivity rate?
positivity_rate <- (positive_tests / total_tests) * 100

# Can we do the above questions by care home?
carehome_summary <- pcr_data %>%
  group_by(carehome_letter) %>%
  summarise(
    total_tests = n(),
    unique_people = n_distinct(person_id),
    positive_tests = sum(tolower(result) == "positive", na.rm = TRUE),
    positivity_rate = round((positive_tests / total_tests) * 100, 2),
    .groups = "drop"
  )

# Positive cases by home
positive_by_home <- pcr_data %>%
  filter(tolower(result) == "positive") %>%
  group_by(carehome_letter) %>%
  summarise(
    positive_cases = n(),
    unique_positive_people = n_distinct(person_id),
    .groups = "drop"
  ) %>%
  arrange(desc(positive_cases))

print(positive_by_home)

# STAFF VS RESIDENT ANALYSIS
# Count unique people in pii_data by role
staff_resident_people <- pii_data %>%
  group_by(carehome_role) %>%
  summarise(
    unique_people = n_distinct(person_id),
    .groups = "drop"
  )


# Positive tests by role
# Get all people with at least one positive PCR result
positive_people <- pcr_data %>%
  filter(tolower(result) == "positive") %>%
  distinct(person_id)

# Match positive people to their role
positive_role_summary <- pii_data %>%
  semi_join(positive_people, by = "person_id") %>%
  group_by(carehome_role) %>%
  summarise(
    positive_people = n_distinct(person_id),
    .groups = "drop"
  )

print(positive_role_summary)

# Total tests by role
# Count total PCR tests performed on residents/staff
tests_by_role <- pcr_data %>%
  
  # Keep only person IDs and tests
  select(person_id) %>%
  
  # Match to role information
  inner_join(
    pii_data %>%
      select(person_id, carehome_role),
    by = "person_id"
  ) %>%
  
  group_by(carehome_role) %>%
  summarise(
    total_tests = n(),
    .groups = "drop"
  )

# Put it together
staff_resident_summary <- staff_resident_people %>%
  left_join(positive_role_summary,
            by = "carehome_role") %>%
  left_join(tests_by_role,
            by = "carehome_role") %>%
  mutate(
    positivity_rate =
      round((positive_people / unique_people) * 100, 2)
  )

# Do the same but per care home
people_by_home_role <- pii_data %>%
  group_by(carehome_letter, carehome_role) %>%
  summarise(
    unique_people = n_distinct(person_id),
    .groups = "drop"
  )
#print(people_by_home_role)

positive_people_by_home <- pcr_data %>%
  filter(tolower(result) == "positive") %>%
  distinct(person_id, carehome_letter) %>%
  group_by(carehome_letter) %>%
  summarise(
    positive_people = n(),
    .groups = "drop"
  )

carehome_summary <- people_by_home_role %>%
  
  # total people per home (sum staff + residents)
  group_by(carehome_letter) %>%
  summarise(
    total_people = sum(unique_people),
    .groups = "drop"
  ) %>%
  
  left_join(tests_by_home, by = "carehome_letter") %>%
  left_join(positive_people_by_home, by = "carehome_letter") %>%
  
  mutate(
    positivity_per_person = round((positive_people / total_people) * 100, 2),
    test_intensity = round(total_tests / total_people, 2)
  )
staff_resident_by_home <- pii_data %>%
  group_by(carehome_letter, carehome_role) %>%
  summarise(
    total_people = n_distinct(person_id),
    .groups = "drop"
  )
positive_by_home_role <- pcr_data %>%
  filter(tolower(result) == "positive") %>%
  distinct(person_id, carehome_letter) %>%
  inner_join(
    pii_data %>% select(person_id, carehome_letter, carehome_role),
    by = c("person_id", "carehome_letter")
  ) %>%
  group_by(carehome_letter, carehome_role) %>%
  summarise(
    positive_people = n_distinct(person_id),
    .groups = "drop"
  )

# Mising data check

missing_summary <- pcr_data %>%
  summarise(
    missing_person_id = sum(is.na(person_id)),
    missing_carehome = sum(is.na(carehome_letter)),
    missing_sample_date = sum(is.na(sample_date)),
    missing_result = sum(is.na(result))
  )

# Duplicate record check

duplicate_records <- pcr_data %>%
  duplicated() %>%
  sum()

#Preliminary analysis

print(first_date)
print(last_date)
print(paste("Total number of participants", total_people))
cat("Total number of tests:", total_tests, "\n")
print(tests_by_home)
cat("Total positive tests:", positive_tests, "\n")
cat("Positivity rate:", round(positivity_rate, 2), "%\n")
print(carehome_summary)
print(positive_by_home)
print(staff_resident_people)
print(positive_role_summary)
print(tests_by_role)
print(staff_resident_summary)
print(positive_by_home_role)
print(missing_summary)
cat("Number of duplicate rows:", duplicate_records, "\n\n")
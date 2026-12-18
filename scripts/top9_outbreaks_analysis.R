# Top 9 outbreaks with the most cases

# Import libraries

library(readr)
library(dplyr)
library(ggplot2)
library(zoo)

# Import functions

source("functions/outbreak_detection_function.R")

# Import data

pcr_data <- read_csv("X:/Pseudononymised data/pcr_data.csv")
pii_data <- read_csv("X:/Pseudononymised data/pii_data.csv")

# Prepare data

all_tests <- pcr_data %>%
  mutate(
    sample_date = as.Date(sample_date),
    result = tolower(result)
  )

# Detect outbreaks

outbreak_cases <- detect_outbreaks(pcr_data)

# Prepare care home population data

carehome_population <- pii_data %>%
  mutate(
    carehome_role = ifelse(
      is.na(carehome_role),
      "NA",
      carehome_role
    )
  ) %>%
  group_by(carehome_letter) %>%
  summarise(
    total_people = n_distinct(person_id),
    total_residents = n_distinct(
      person_id[carehome_role == "resident"]
    ),
    total_staff = n_distinct(
      person_id[carehome_role == "staff"]
    ),
    .groups = "drop"
  )

# Outbreak summary

outbreak_summary <- outbreak_cases %>%
  group_by(carehome_letter, outbreak_id) %>%
  summarise(
    outbreak_start = min(sample_date),
    outbreak_end = max(sample_date),
    n_cases = n_distinct(person_id),
    n_positive_tests = n(),
    .groups = "drop"
  ) %>%
  left_join(
    carehome_population,
    by = "carehome_letter"
  )

# Look only at the top 9 outbreaks with the most cases

top9_outbreaks <- outbreak_summary %>%
  arrange(desc(n_cases)) %>%
  slice_head(n = 9)


top9_cases <- outbreak_cases %>%
  inner_join(
    top9_outbreaks,
    by = c("carehome_letter", "outbreak_id")
  )

# Top 9 outbreaks analysis
# 1. Top 9 outbreaks positive cases

epi_top9 <- top9_cases %>%
  group_by(
    carehome_letter,
    outbreak_id,
    person_id
  ) %>%
  summarise(
    sample_date = min(sample_date),
    .groups = "drop"
  ) %>%
  group_by(
    carehome_letter,
    outbreak_id,
    sample_date
  ) %>%
  summarise(
    daily_cases = n_distinct(person_id),
    .groups = "drop"
  ) %>%
  mutate(
    outbreak_label = paste0(
      carehome_letter,
      " | Outbreak ",
      outbreak_id
    )
  )

ggplot(
  epi_top9,
  aes(x = sample_date, y = daily_cases)
) +
  geom_col() +
  facet_wrap(
    ~ outbreak_label,
    ncol = 3,
    scales = "free_x"
  ) +
  labs(
    title = "Top 9 Outbreaks (Positive Cases Only)",
    x = "Date",
    y = "Daily Positive Cases"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8)
  )

# 2. Top 9 outbreaks all test

top9_all_tests <- all_tests %>%
  inner_join(
    top9_outbreaks %>%
      select(
        carehome_letter,
        outbreak_id,
        outbreak_start,
        outbreak_end
      ),
    by = "carehome_letter"
  ) %>%
  filter(
    sample_date >= outbreak_start &
      sample_date <= outbreak_end
  ) %>%
  mutate(
    outbreak_label = paste0(
      carehome_letter,
      " | Outbreak ",
      outbreak_id
    )
  )

top9_results_daily <- top9_all_tests %>%
  group_by(
    outbreak_label,
    sample_date,
    result
  ) %>%
  summarise(
    n_tests = n(),
    .groups = "drop"
  )

ggplot(
  top9_results_daily,
  aes(
    x = sample_date,
    y = n_tests,
    fill = result
  )
) +
  geom_col() +
  facet_wrap(
    ~ outbreak_label,
    ncol = 3,
    scales = "free_x"
  ) +
  labs(
    title = "All PCR Test Results During Top 9 Outbreaks",
    x = "Date",
    y = "Number of Tests",
    fill = "Result"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8)
  )

# 3. PCR Positivity

top9_positivity <- top9_all_tests %>%
  filter(result %in% c("positive", "negative")) %>%
  group_by(
    outbreak_label,
    sample_date
  ) %>%
  summarise(
    total_tests = n(),
    positive_tests = sum(result == "positive"),
    positivity = positive_tests / total_tests,
    .groups = "drop"
  )

ggplot(
  top9_positivity,
  aes(
    x = sample_date,
    y = positivity * 100
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1) +
  facet_wrap(
    ~ outbreak_label,
    ncol = 3,
    scales = "free_x"
  ) +
  labs(
    title = "PCR Positivity During Top 9 Outbreaks",
    x = "Date",
    y = "Positivity (%)"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8)
  )

# 4: Cases by role (staff and resident)

top9_cases_roles <- top9_cases %>%
  left_join(
    pii_data %>%
      select(person_id, carehome_letter, carehome_role) %>%
      distinct(person_id, carehome_letter, .keep_all = TRUE),
    by = c("person_id", "carehome_letter")
  ) %>%
  mutate(
    carehome_role = ifelse(
      is.na(carehome_role),
      "NA",
      carehome_role
    )
  )

epi_top9_roles <- top9_cases_roles %>%
  group_by(
    carehome_letter,
    outbreak_id,
    person_id
  ) %>%
  slice_min(
    sample_date,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  group_by(
    carehome_letter,
    outbreak_id,
    carehome_role,
    sample_date,
    total_people,
    total_residents,
    total_staff
  ) %>%
  summarise(
    daily_cases = n_distinct(person_id),
    .groups = "drop"
  ) %>%
  mutate(
    outbreak_label = paste0(
      carehome_letter,
      " | Outbreak ",
      outbreak_id
    )
  )

ggplot(
  epi_top9_roles,
  aes(
    x = sample_date,
    y = daily_cases,
    fill = carehome_role
  )
) +
  geom_col(position = "dodge") +
  facet_wrap(
    ~ outbreak_label,
    ncol = 3,
    scales = "free_x"
  ) +
  labs(
    title = "Top 9 Outbreaks Stratified by Care Home Role",
    subtitle = "Residents vs Staff vs Unknown",
    x = "Date",
    y = "Daily Positive Cases",
    fill = "Role"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8)
  )


# 5. Symtom status

top9_cases_symptoms <- top9_cases %>%
  arrange(sample_date) %>%
  group_by(carehome_letter, outbreak_id, person_id) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    symptom_status = ifelse(
      is.na(symptom_status),
      "Unknown",
      symptom_status
    )
  )

epi_top9_symptoms <- top9_cases_symptoms %>%
  group_by(
    carehome_letter,
    outbreak_id,
    symptom_status,
    sample_date
  ) %>%
  summarise(
    daily_cases = n_distinct(person_id),
    .groups = "drop"
  ) %>%
  group_by(carehome_letter, outbreak_id) %>%
  mutate(
    n_positive_people = sum(daily_cases),
    outbreak_label = paste0(
      carehome_letter,
      " | Outbreak ", outbreak_id,
      "\nPositive people=", n_positive_people
    )
  ) %>%
  ungroup()

ggplot(
  epi_top9_symptoms,
  aes(
    x = sample_date,
    y = daily_cases,
    fill = symptom_status
  )
) +
  geom_col(position = "dodge") +
  facet_wrap(
    ~ outbreak_label,
    ncol = 3,
    scales = "free_x"
  ) +
  labs(
    title = "Top 9 Outbreaks Stratified by Symptom Status",
    subtitle = "Daily positive cases grouped by symptom category",
    x = "Date",
    y = "Daily Positive Cases",
    fill = "Symptom Status"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8)
  )
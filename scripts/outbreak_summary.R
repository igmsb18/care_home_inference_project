# Outbreak summary

# Import libraries

library(readr)
library(dplyr)
library(ggplot2)

# Load functions

source("functions/outbreak_detection_function.R")

# Import data

pcr_data <- read_csv("X:/Pseudononymised data/pcr_data.csv")

# Detect outbreaks

outbreak_cases <- detect_outbreaks(pcr_data)

# Create outbreak summary

outbreak_summary <- outbreak_cases %>%
  group_by(carehome_letter, outbreak_id) %>%
  summarise(
    outbreak_start = min(sample_date),
    outbreak_end = max(sample_date),
    n_cases = n_distinct(person_id),
    n_positive_tests = n(),
    .groups = "drop"
  )

print(outbreak_summary)

# Plotting

ggplot(
  outbreak_summary,
  aes(
    x = outbreak_start,
    xend = outbreak_end,
    y = carehome_letter,
    yend = carehome_letter,
    color = factor(outbreak_id)
  )
) +
  geom_segment(linewidth = 5) +
  geom_point(aes(x = outbreak_start), size = 3) +
  geom_point(aes(x = outbreak_end), size = 3) +
  labs(
    title = "COVID Outbreaks by Care Home",
    subtitle = "Outbreak definition: >=2 positive cases within 14 days",
    x = "Date",
    y = "Care Home",
    color = "Outbreak ID"
  ) +
  theme_minimal()

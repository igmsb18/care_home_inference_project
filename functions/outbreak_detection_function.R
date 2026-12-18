# Outbreak detection algorithm
# Outbreak definition >= 2 cases (from distinct individuals) within 14 days

detect_outbreaks <- function(data, window_days = 14) {
  
  outbreak_data <- data %>%
    mutate(
      sample_date = as.Date(sample_date),
      result = tolower(result)
    ) %>%
    filter(result == "positive") %>%
    arrange(carehome_letter, sample_date) %>%
    group_by(carehome_letter) %>%
    arrange(sample_date, .by_group = TRUE) %>%
    mutate(
      days_since_prev = as.numeric(sample_date - lag(sample_date)),
      
      # Start a new outbreak if gap > window_days
      new_outbreak = ifelse(
        is.na(days_since_prev) | days_since_prev > window_days,
        1, 0
      ),
      
      # Assign outbreak ID within each care home
      outbreak_id = cumsum(new_outbreak)
    ) %>%
    group_by(carehome_letter, outbreak_id) %>%
    mutate(
      # Count unique individuals within each outbreak
      n_cases_outbreak = n_distinct(person_id)
    ) %>%
    ungroup() %>%
    filter(n_cases_outbreak >= 2) %>%
    select(
      -days_since_prev,
      -new_outbreak,
      -n_cases_outbreak
    )
  
  return(outbreak_data)
}
# Run SIR model POMP and do a full parameter estimation

# Import libraries

library(readr)
library(dplyr)
library(tidyr)
library(pomp)
library(ggplot2)

# Import functions

source("functions/sir_pomp_functions.R")

# Import data

largest_outbreak_PCR <- read_csv(
  "data/largest_outbreak_PCR.csv"
)

largest_outbreak_PII <- read_csv(
  "data/largest_outbreak_PII.csv"
)

# Prepare epidemic data

carehomes <- unique(
  largest_outbreak_PCR$carehome_letter
)

epi <- prepare_epidemic(
  largest_outbreak_PCR
)

# Plot observed epidemic

ggplot(epi, aes(sample_date, cases)) +
  geom_col() +
  theme_minimal()

# Get total care home population data

N_home <- get_population(
  largest_outbreak_PII
)

message("Care home: ", carehomes)
message("Total care home population: ", N_home)

# Define the SIR POMP model

sir_setup <- define_sir_model(
  epi = epi,
  N = N_home
)

sir_model <- sir_setup$model
start_params <- sir_setup$start_params

# Fit the model

mif_fit <- fit_sir_model(
  sir_model = sir_model,
  start_params = start_params,
  Nmif = 100,
  Np = 2000,
  seed = 123
)

fitted_params <- coef(mif_fit)

print(fitted_params)

# Evaluate likelihood

likelihood_results <- evaluate_likelihood(
  sir_model = sir_model,
  fitted_params = fitted_params,
  Np = 10000,
  n_reps = 10,
  seed = 456
)

message("Particle filter log-likelihood replicates:")

print(likelihood_results$replicates)

message(
  "Estimated log-likelihood: ",
  likelihood_results$loglik
)

# Filter the epidemic

filter_results <- filter_epidemic(
  sir_model = sir_model,
  fitted_params = fitted_params,
  epi = epi,
  Np = 10000,
  seed = 789
)

filtered_data <- filter_results$filtered_data

# Plot observed and fitted positive PCR tests

plot_data <- filtered_data %>%
  select(t, day_inc) %>%
  mutate(
    expected_cases =
      fitted_params["p_reported"] * day_inc
  ) %>%
  left_join(
    epi %>% select(t, cases, sample_date),
    by = "t"
  )

ggplot(
  plot_data,
  aes(x = sample_date)
) +
  geom_col(
    aes(y = cases),
    alpha = 0.6
  ) +
  geom_line(
    aes(y = expected_cases),
    linewidth = 1
  ) +
  labs(
    x = "Date",
    y = "Number of positive PCR tests",
    title = "Observed and fitted positive PCR tests"
  ) +
  theme_minimal()
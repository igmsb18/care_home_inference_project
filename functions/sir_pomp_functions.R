# SIR POMP model functions

prepare_epidemic <- function(outbreak_data) {
  
  cases <- outbreak_data %>%
    mutate(sample_date = as.Date(sample_date)) %>%
    filter(!is.na(sample_date))
  
  epi <- cases %>%
    count(sample_date, name = "cases") %>%
    complete(
      sample_date = seq(min(sample_date), max(sample_date), by = "day"),
      fill = list(cases = 0)
    ) %>%
    arrange(sample_date) %>%
    mutate(t = row_number())
  
  return(epi)
}

# Total care home population

get_population <- function(pii_data) {
  
  N_home <- pii_data %>%
    summarise(N = n_distinct(person_id)) %>%
    pull(N)
  
  return(N_home)
}

# Define the stochastic SIR model

define_sir_model <- function(epi, N) {
  
  # Stochastic process model
  
  sir_step <- Csnippet("
    double p_inf = 1.0 - exp(-(lambda + tau * I / N) * dt);
    double p_rec = 1.0 - exp(-gamma * dt);

    int new_inf = rbinom(S, p_inf);
    int new_rec = rbinom(I, p_rec);

    S -= new_inf;
    I += new_inf - new_rec;
    R += new_rec;

    day_inc += new_inf;
  ")
  
  # Measurement model
  
  sir_rmeasure <- Csnippet("
    double mu = p_reported * day_inc;

    if (mu > 0) {
      cases = rnbinom_mu(obs_dispersion, mu);
    } else {
      cases = 0;
    }
  ")
  
  # Measurement likelihood
  
  sir_dmeasure <- Csnippet("
    double mu = p_reported * day_inc;

    if (cases < 0 || floor(cases) != cases) {
      lik = give_log ? R_NegInf : 0;
    } else if (mu <= 0) {
      if (cases == 0) {
        lik = give_log ? 0 : 1;
      } else {
        lik = give_log ? R_NegInf : 0;
      }
    } else {
      lik = dnbinom_mu(cases, obs_dispersion, mu, give_log);
    }
  ")
  
  # Initial conditions
  
  sir_init <- Csnippet("
    S = N - I_0;
    I = I_0;
    R = 0;
    day_inc = 0;
  ")
  
  # Deterministic skeleton
  
  sir_skel <- Csnippet("
    double new_inf = (lambda + tau * I / N) * S;
    double new_rec = gamma * I;

    DS = -new_inf;
    DI = new_inf - new_rec;
    DR = new_rec;

    Dday_inc = new_inf;
  ")
  
  # Parameter transformations
  
  sir_trans <- parameter_trans(
    log = c(
      "lambda",
      "tau",
      "gamma",
      "obs_dispersion"
    ),
    logit = "p_reported"
  )
  
  # Starting parameter values
  
  start_params <- c(
    lambda = 0.002,
    tau = 1 / 3,
    gamma = 1 / 5,
    p_reported = 0.9,
    obs_dispersion = 5,
    I_0 = 1,
    N = N
  )
  
  # Construct POMP object
  
  sir_model <- pomp(
    data = epi %>% select(t, cases),
    times = "t",
    t0 = 0,
    rprocess = euler(
      sir_step,
      delta.t = 1
    ),
    rmeasure = sir_rmeasure,
    dmeasure = sir_dmeasure,
    skeleton = vectorfield(sir_skel),
    rinit = sir_init,
    accumvars = "day_inc",
    statenames = c("S", "I", "R", "day_inc"),
    paramnames = names(start_params),
    partrans = sir_trans
  )
  
  return(
    list(
      model = sir_model,
      start_params = start_params
    )
  )
}

# Fit the model using

fit_sir_model <- function(
    sir_model,
    start_params,
    Nmif = 100,
    Np = 2000,
    seed = 123
) {
  
  set.seed(seed)
  
  mif_fit <- mif2(
    sir_model,
    Nmif = Nmif,
    Np = Np,
    cooling.fraction.50 = 0.5,
    params = start_params,
    rw.sd = rw_sd(
      lambda = 0.1,
      tau = 0.1
    )
  )
  
  return(mif_fit)
}

# Evaluate the likelihood

evaluate_likelihood <- function(
    sir_model,
    fitted_params,
    Np = 10000,
    n_reps = 10,
    seed = 456
) {
  
  set.seed(seed)
  
  pf_likelihood <- replicate(
    n_reps,
    logLik(
      pfilter(
        sir_model,
        params = fitted_params,
        Np = Np
      )
    )
  )
  
  likelihood_results <- list(
    replicates = pf_likelihood,
    loglik = logmeanexp(pf_likelihood)
  )
  
  return(likelihood_results)
}

# Filter the epidemic

filter_epidemic <- function(
    sir_model,
    fitted_params,
    epi,
    Np = 10000,
    seed = 789
) {
  
  set.seed(seed)
  
  pf <- pfilter(
    sir_model,
    params = fitted_params,
    Np = Np,
    filter.mean = TRUE,
    filter.traj = TRUE,
    save.states = "filter"
  )
  
  fm <- filter_mean(pf)
  
  filtered_data <- as.data.frame(t(fm))
  
  filtered_data$t <- epi$t
  filtered_data$sample_date <- epi$sample_date
  
  return(
    list(
      particle_filter = pf,
      filtered_mean = fm,
      filtered_data = filtered_data
    )
  )
}

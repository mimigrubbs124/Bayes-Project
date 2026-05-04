nba_data = read.csv("nba_data_clean 22.17.10.csv")

# If you don't have these, run: install.packages(c("brms", "tidyverse", "tidybayes"))
library(brms)
library(tidyverse)
library(tidybayes)

# Assuming your cleaned dataframe is called 'nba_data'
# We scale variables like Age to help the MCMC sampler converge faster
nba_data <- nba_data %>%
  mutate(Age_scaled = scale(Age),
         FT_pct_scaled = scale(FT_pct))

# Convert per-game averages to total counts (integers)
nba_data <- nba_data %>%
  mutate(
    X3P_total = as.integer(round(X3P * G)),
    X3PA_total = as.integer(round(X3PA * G))
  )

# Verify there are no zeros in attempts if you are filtering
nba_data <- nba_data %>% filter(X3PA_total > 0)

# This model estimates the 3P probability based on Age and FT%
# 'trials(X3PA)' tells R how many attempts each player had
fit_3p <- brm(
  formula = X3P_total | trials(X3PA_total) ~ Age_scaled + FT_pct_scaled + (1 | Player),
  data = nba_data,
  family = binomial(link = "logit"),
  prior = c(
    prior(normal(0, 1), class = "b"),      # Weakly informative priors for coefficients
    prior(normal(0, 1), class = "Intercept")
  ),
  chains = 4,   # Running 4 parallel chains to check convergence
  iter = 2000,  # Number of iterations
  cores = 4     # Uses multiple CPU cores to speed it up
)

plot(fit_3p) # Generates trace plots and density plots
pp_check(fit_3p) # Compare observed data distribution to model simulations
# This pulls the 'true' estimated percentage for each player
player_estimates <- nba_data %>%
  add_epred_draws(fit_3p) %>%
  group_by(Player) %>%
  summarize(mean_skill = mean(.epred), 
            lower = quantile(.epred, 0.025), 
            upper = quantile(.epred, 0.975)) %>%
  arrange(desc(mean_skill))




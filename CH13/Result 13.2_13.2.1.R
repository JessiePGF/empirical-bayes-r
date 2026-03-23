library(Lahman)
library(dplyr)
library(tidyr)
library(purrr)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamePitched = sum(G)) %>%
  filter(gamePitched > 3)

career <- Batting %>%
  filter(AB > 0) %>%
  anti_join(pitchers, by = 'playerID') %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB))

library(ebbr)
prior <- career %>%
  ebb_fit_prior(H, AB)

alpha0 <- prior$parameters$alpha
beta0 <- prior$parameters$beta

# Result 13.2
set.seed(2017)

sim_replications <- career %>%
  crossing(replication = 1:50) %>%
  mutate(p = rbeta(n(), alpha0, beta0), 
         H = rbinom(n(), AB, p))

library(ebbr)

sim_replication_models <- sim_replications %>%
  nest(data = -replication) %>%
  mutate(prior = map(data, ~ ebb_fit_prior(., H, AB)))

sim_replication_models

# Result 13.2.1
sim_replication_priors <- sim_replication_models %>%
  mutate(
    prior_tidy = map(
      prior, 
      ~ tibble::tibble(
        alpha = .x$parameters$alpha, 
        beta = .x$parameters$beta
      )
    )
  ) %>%
  unnest(prior_tidy) %>%
  transmute(replication, alpha, beta, mean = alpha/(alpha + beta))

sim_replication_priors
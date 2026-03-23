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

set.seed(2017)

sim_replications <- career %>%
  crossing(replication = 1:50) %>%
  mutate(p = rbeta(n(), alpha0, beta0), 
         H = rbinom(n(), AB, p))

library(ebbr)

sim_replication_models <- sim_replications %>%
  nest(data = -replication) %>%
  mutate(prior = map(data, ~ ebb_fit_prior(., H, AB)))

sim_replication_au <- sim_replication_models %>%
  mutate(
    alpha = map_dbl(prior, ~ .x$parameters$alpha[[1]]), 
    beta = map_dbl(prior, ~ .x$parameters$beta[[1]])
    ) %>%
  select(replication, data, alpha, beta) %>%
  unnest(data) %>%
  mutate(.raw = H/AB, 
         .fitted = (alpha + H)/(alpha + beta + AB))

sim_replication_mse <- sim_replication_au %>%
  rename(Raw = .raw, Shrunken = .fitted) %>%
  gather(type, estimate, Raw, Shrunken) %>%
  group_by(type, replication) %>%
  summarize(mse = mean((estimate - p)^2))

# Figure 13.2
library(ggplot2)

ggplot(sim_replication_mse, aes(x = type, y = mse)) + 
  geom_boxplot(outliers = TRUE) + 
  labs(x = 'type', y = 'Mean squared error across 50 replications') + 
  theme_bw()
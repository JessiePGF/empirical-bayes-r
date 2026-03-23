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

# Figure 13.3
library(ggplot2)

credible_ci <- sim_replication_au %>%
  mutate(low = qbeta(0.025, alpha + H, beta + AB - H), 
         high = qbeta(0.975, alpha + H, beta + AB - H))

figure13_3 <- credible_ci %>%
  mutate(covered = (p >= low & p <= high)) %>%
  group_by(replication) %>%
  summarize(coverage = mean(covered), .groups = 'drop')

ggplot(figure13_3, aes(x = coverage)) + 
  geom_histogram(bins = 12) + 
  labs(x = '% of time true value was in a 95% credible interval', 
       y = 'count') + 
  theme_bw()
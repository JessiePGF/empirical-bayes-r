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

sim_replication_base <- sim_replication_models %>%
  mutate(
    alpha = map_dbl(prior, ~ .x$parameters$alpha[[1]]), 
    beta = map_dbl(prior, ~ .x$parameters$beta[[1]])
  ) %>%
  select(replication, data, alpha, beta)

sim_replication_intervals <- sim_replication_base %>%
  crossing(cred_level = c(seq(0.5, 0.9, 0.05), 0.95)) %>%
  unnest(data) %>%
  mutate(
    tail_prob = (1 - cred_level)/2, 
    .low = qbeta(tail_prob, alpha + H, beta + AB - H), 
    .high = qbeta(1 - tail_prob, alpha + H, beta + AB - H)
  ) %>%
  select(replication, cred_level, p, .low, .high)

# Figure 13.4
library(ggplot2)

figure13_4 <- sim_replication_intervals %>%
  group_by(replication, cred_level) %>%
  mutate(contain = .low <= p & .high >= p) %>%
  summarize(coverage = mean(contain), .groups = 'drop')

ggplot(figure13_4, aes(x = cred_level, y = coverage, group = replication)) +
  geom_line(alpha = 0.2) + 
  geom_abline(intercept = 0, slope = 1, color = 'red') + 
  labs(x = 'Credibility level', 
       y = '% of credible intervals containing true parameter') + 
  theme_bw()
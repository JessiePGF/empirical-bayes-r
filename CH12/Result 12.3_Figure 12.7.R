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

career_sim <- career %>%
  mutate(p = rbeta(n(), alpha0, beta0), 
         H = rbinom(n(), AB, p))

career_sim_eb <- career_sim %>%
  add_ebb_estimate(H, AB)

# Result 12.3
career_sim_eb %>%
  summarize(coverage = mean(.low <= p & p <= .high))

# Figure 12.7
library(ggplot2)
library(purrr)

sim_prior <- ebb_fit_prior(career_sim, H, AB)

estimate_by_cred_level <- tibble(level = seq(0.5, 0.98, 0.02)) %>%
  mutate(data = map(level, ~ augment(sim_prior, career_sim, cred_level = .))) %>%
  unnest(data)

estimate_by_cred_level %>%
  group_by(level) %>%
  mutate(cover = .low <= p & p <= .high) %>%
  summarize(coverage = mean(cover)) %>%
  ggplot(aes(level, coverage)) + 
  geom_line() + 
  geom_abline(intercept = 0, slope = 1, color = 'red', lty = 2) + 
  labs(x = 'Level of credible interval', 
       y = 'Probability credible interval contains the true value') + 
  theme_bw()
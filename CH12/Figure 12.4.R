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

career_sim_gathered <- career_sim_eb %>%
  rename(Shrunken = .fitted, Raw = .raw) %>%
  pivot_longer(c(Shrunken, Raw), 
               names_to = 'type', values_to = 'estimate')

# Figure 12.4
library(ggplot2)

figure12_4 <- career_sim_gathered %>%
  group_by(type, AB = 10^(round(log10(AB)))) %>%
  summarize(
    slope = coef(lm(estimate ~ p))[2], 
    .groups = 'drop'
    )

ggplot(figure12_4, aes(AB, slope, color = type)) + 
  geom_line() + 
  geom_hline(yintercept = 1, lty = 2) + 
  scale_x_log10() + 
  labs(x = 'Number of at-bats (AB)', 
       y = 'Slope of estimate/p within this bin', 
       color = 'type') + 
  theme_bw()
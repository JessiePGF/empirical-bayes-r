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

# Figure 12.6
library(ggplot2)
theme_set(theme_bw())
set.seed(2017)

career_sim_eb %>%
  sample_n(20) %>%
  mutate(playerID = reorder(playerID, .fitted)) %>%
  ggplot(aes(.fitted, playerID)) +
  geom_point() + 
  geom_point(aes(x = p), color = 'red') + 
  geom_errorbarh(aes(xmin = .low, xmax = .high)) + 
  theme(axis.text.y = element_blank()) + 
  labs(x = 'Estimated batting average (w/ 95% credible interval', 
       y = 'Player')
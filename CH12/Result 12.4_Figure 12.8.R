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

# Result 12.4
pt <- career_sim_eb %>%
  add_ebb_prop_test(.3, sort = TRUE)

hall_of_fame <- pt %>%
  filter(.qvalue <= 0.1)

nrow(hall_of_fame)

mean(hall_of_fame$p < 0.3)

# Figure 12.8
library(ggplot2)

pt %>%
  mutate(true_fdr = cummean(p < 0.3)) %>%
  ggplot(aes(.qvalue, true_fdr)) + 
  geom_line() + 
  geom_abline(intercept = 0, slope = 1, color = 'red') + 
  labs(x = 'q-value threshold', 
       y = 'True FDR at this q-value threshold') + 
  theme_bw()
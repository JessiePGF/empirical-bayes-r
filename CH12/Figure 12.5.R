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

# Figure 12.5
library(ggplot2)

figure12_5 <- career_sim_gathered %>%
  mutate(
    AB_bin = case_when(
      AB <= 10 ~ '1-10', 
      AB <= 100 ~ '11-100', 
      AB <= 1000 ~ '101-1000', 
      TRUE ~ '1000+'
    ), 
    AB_bin = factor(AB_bin, levels = c('1-10', '11-100', '101-1000', '1000+'))
  )

ggplot(figure12_5, aes(p, estimate, color = AB)) + 
  geom_point() + 
  geom_abline(intercept = 0, slope = 1, color = 'red') + 
  geom_smooth(method = 'lm', color = 'white', lty = 2, se = FALSE) + 
  scale_color_continuous(trans = 'log10', 
                         breaks = c(10, 100, 1000, 10000)) + 
  facet_grid(AB_bin ~ type, scales = 'free_y') + 
  labs(x = 'True batting average (p)', 
       y = 'Raw or shrunken estimate') + 
  theme_bw()
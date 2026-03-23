# setup
library(gamlss)
library(dplyr)
library(tidyr)
library(Lahman)
library(ggplot2)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamePitched = sum(G)) %>%
  filter(gamePitched > 3)

career <- Batting %>%
  filter(AB > 0) %>%
  anti_join(pitchers, by = 'playerID') %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB), year = mean(yearID)) %>%
  mutate(average = H / AB)

career <- People %>%
  tibble::as_tibble() %>%
  dplyr::select(playerID, nameFirst, nameLast, bats) %>%
  unite(name, nameFirst, nameLast, sep = ' ') %>%
  inner_join(career, by = 'playerID')

fit <- gamlss(cbind(H, AB - H) ~ log(AB), 
              data = dplyr::select(career, -bats), 
              family = BB(mu.link = 'identity'))

career_eb <- career %>%
  mutate(mu = fitted(fit, 'mu'), 
         sigma = fitted(fit, 'sigma'), 
         alpha0 = mu / sigma, 
         beta0 = (1 - mu) / sigma, 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H )

# Result 8.2
career2 <- career %>%
  filter(!is.na(bats)) %>%
  mutate(bats = relevel(bats, 'R'))

fit2 <- gamlss(cbind(H, AB - H) ~ log(AB) + bats, 
               data = career2, 
               family = BB(mu.link = 'identity'))

summary(fit2)
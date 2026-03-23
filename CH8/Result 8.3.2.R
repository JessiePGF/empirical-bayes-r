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
  summarize(H = sum(H), AB = sum(AB), year = round(mean(yearID), 0)) %>%
  mutate(average = H / AB)

career <- People %>%
  tibble::as_tibble() %>%
  dplyr::select(playerID, nameFirst, nameLast, bats) %>%
  unite(name, nameFirst, nameLast, sep = ' ') %>%
  inner_join(career, by = 'playerID') %>%
  select(-playerID)

career2 <- career %>%
  filter(!is.na(bats)) %>%
  mutate(bats = relevel(bats, 'R'))

fit4 <- gamlss(cbind(H, AB - H) ~0 + ns(year, 5)*bats + log(AB), 
               data = career2, 
               family = BB(mu.link = 'identity'))

# Result 8.3.2
players <- crossing(year = c(1915, 1965, 2015), 
                    bats = c('L', 'R'), 
                    H = 30, 
                    AB = 100)

players_posterior <- players %>%
  mutate(mu = predict(fit4, what = 'mu', newdata = players), 
         sigma = predict(fit4, what = 'sigma', newdata = players, 
                         type = 'response'), 
         alpha0 = mu/sigma, 
         beta0 = (1 - mu)/sigma, 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)
players_posterior
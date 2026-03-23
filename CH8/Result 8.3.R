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
  inner_join(career, by = 'playerID') %>%
  select(-playerID)

career2 <- career %>%
  filter(!is.na(bats)) %>%
  mutate(bats = relevel(bats, 'R'))

fit3 <- gamlss(cbind(H, AB - H) ~ 0 + ns(year, df = 5) + 
                 bats + log(AB), 
               data = career2, 
               family = BB(mu.link = 'identity'))
summary(fit3)
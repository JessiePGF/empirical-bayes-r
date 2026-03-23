# setup
library(Lahman)
library(dplyr)
library(tidyr)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamesPitched = sum(G)) %>%
  filter(gamesPitched > 3)

player_names <- People %>%
  transmute(playerID, name = paste(nameFirst, nameLast))

hit_types <- Batting %>%
  filter(AB > 0) %>%
  anti_join(pitchers, by = 'playerID') %>%
  rename(Double = X2B, Triple = X3B) %>%
  group_by(playerID) %>%
  summarize_each(funs(sum(., na.rm = TRUE)), AB, H, Double, Triple, HR) %>%
  inner_join(player_names, by = 'playerID') %>%
  transmute(playerID, name, AB, H, 
            Single = H - Double - Triple - HR, 
            Double, Triple, HR, NonHit = AB - H)

hit_types <- hit_types %>%
  mutate(slugging = (Single + 2*Double + 3*Tripple + 4*HR)/AB)

rmultinom(3, 100, c(.2, .2, .2, .2, .2))

rmultinom(3, 100, c(.05, .05, .2, .2, .5))

VGAM::rdiric(3, c(1, 1, 1, 1, 1))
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

# Figure 8.3
figure8_3 <- career %>%
  filter(AB > 500) %>%
  mutate(decade = floor(year/10)*10)

ggplot(figure8_3, aes(x = factor(decade), y = average)) + 
  geom_boxplot() + 
  labs(x = 'decade', y = 'Batting average') + 
  theme_bw()
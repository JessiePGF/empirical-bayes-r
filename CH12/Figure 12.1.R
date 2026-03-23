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

# Figure 12.1
library(ggplot2)

ggplot(career, aes(x = AB)) + 
  geom_histogram(bins = 30) + 
  scale_x_continuous(trans = 'log10', breaks = c(10, 1000)) + 
  labs(x = 'AB', y = 'count') + 
  theme_bw()
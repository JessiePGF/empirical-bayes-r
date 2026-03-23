# setup
library(Lahman)
library(dplyr)
library(tidyr)
library(ggplot2)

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

# Figure 10.1
figure10_1 <- hit_types %>%
  filter(AB >= 100) %>%
  transmute(Single = Single/AB, Double = Double/AB, Triple = Triple/AB, 
            HR = HR/AB) %>%
  pivot_longer(cols = c(Single, Double, Triple, HR), 
               names_to = 'type', values_to = 'value') %>%
  mutate(type = factor(type, levels = c('Single', 'Double', 'Triple', 
                                        'HR')))

ggplot(figure10_1, aes(x = value)) + 
  geom_histogram(bins = 30) + 
  facet_wrap(~ type, ncol = 2, scales = 'free_y') + 
  labs(x = 'value/AB', y = 'count') + 
  theme_bw()
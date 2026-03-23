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

career2 <- career %>%
  filter(!is.na(bats)) %>%
  mutate(bats = relevel(bats, 'R'))

fit2 <- gamlss(cbind(H, AB - H) ~ log(AB) + bats, 
               data = career2, 
               family = BB(mu.link = 'identity'))

# Figure 8.1
AB_hand <- tibble::tibble(
  AB = c(1, 10, 100, 1000, 10000)) %>% 
  tidyr::crossing(bats = c('L', 'R')) 

mu <- coef(fit2, 'mu')
sigma <- exp(-6.381)

AB_hand <- AB_hand %>%
  mutate(mu_i = mu[['(Intercept)']] + mu[['log(AB)']]*log(AB) + 
           ifelse(bats == 'B', mu[['batsB']], 0) + 
           ifelse(bats == 'L', mu[['batsL']], 0))

x_grid <- seq(0.1, 0.36, by = 0.00002)

figure8_1 <- AB_hand %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, mu_i/sigma, (1 - mu_i)/sigma), 
         AB = factor(AB))

ggplot(figure8_1, aes(x = x, y = density, color = AB, 
                      linetype = bats, 
                      group = interaction(AB, bats))) + 
  geom_line(linewidth = 0.6) + 
  scale_linetype_manual(values = c(L = 'solid', R = 'dashed'), 
                        name = 'Batting hand') + 
  labs(x = 'Batting average', 
       y = 'Prior density', 
       color = 'AB') + 
  theme_bw()
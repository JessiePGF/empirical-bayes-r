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

fit3 <- gamlss(cbind(H, AB - H) ~ 0 + ns(year, df = 5) + 
                 bats + log(AB), 
               data = career2, 
               family = BB(mu.link = 'identity'))

# Figure 8.4
AB_1000 <- tibble::tibble(
  year = seq(1870, 2013, by = 1), 
  AB = 1000) %>%
  tidyr::crossing(bats = c('R', 'L')) %>%
  mutate(bats = factor(bats, levels = c('R', 'L')))

x <- model.matrix(~0 + ns(year, df = 5) + bats + log(AB), data = AB_1000)
beta <- coef(fit3, what = 'mu')
beta2 <- beta[colnames(x)]
AB_1000$mu_i <- as.numeric(x %*% beta2)

sigma <- exp(coef(fit3, what = 'sigma'))[['(Intercept)']]

figure8_4 <- AB_1000 %>%
  mutate(alpha0 = mu_i/sigma, 
         beta0 = (1 - mu_i)/sigma, 
         low = qbeta(0.025, alpha0, beta0), 
         high = qbeta(0.975, alpha0, beta0))

ggplot(figure8_4, aes(x = year)) + 
  geom_ribbon(aes(ymin = low, ymax = high, group = bats), 
              fill = 'grey70', alpha = 0.35, show.legend = FALSE, 
              color = NA) + 
  geom_line(aes(y = mu_i, color = bats), linewidth = 0.7) + 
  geom_line(aes(y = high, color = bats), linewidth = 0.5, linetype = 'dashed') + 
  geom_line(aes(y = low, color = bats), linewidth = 0.5, linetype = 'dashed') + 
  scale_color_manual(values = c(R = '#F8766D',L = 'cyan3')) + 
  labs(x = 'Year', 
       y = 'Prior distribution (mean + 95% quantiles)', 
       color = 'Batting hand') + 
  theme_bw()
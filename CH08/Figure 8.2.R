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

AB_hand <- tibble::tibble(
  AB = c(1, 10, 100, 1000, 10000)) %>% 
  tidyr::crossing(bats = c('L', 'R')) 

mu <- coef(fit2, 'mu')
sigma <- exp(-6.381)

AB_hand <- AB_hand %>%
  mutate(mu_i = mu[['(Intercept)']] + mu[['log(AB)']]*log(AB) + 
           ifelse(bats == 'B', mu[['batsB']], 0) + 
           ifelse(bats == 'L', mu[['batsL']], 0))

# Figure 8.2
AB_hand <- AB_hand %>%
  filter(AB >= 10) %>%
  mutate(alpha0 = mu_i/sigma, 
         beta0 = (1 - mu_i)/sigma, 
         H = 0.3*AB, 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)

figure8_2 <- AB_hand %>%
  mutate(estimate = alpha1/(alpha1 + beta1), 
         low = qbeta(0.025, alpha1, beta1), 
         high = qbeta(0.975, alpha1, beta1))

batting_record <- tibble::tibble(
  H = c(3, 30, 300, 3000), 
  AB = c(10, 100, 1000, 10000)
)

ggplot(figure8_2, aes(x = estimate, y = AB, color = bats)) + 
  geom_point() + 
  scale_y_continuous(trans = 'log10', 
                     breaks = batting_record$AB, 
                     labels = paste0(batting_record$H, ' / ', batting_record$AB)) + 
  geom_errorbarh(aes(xmin = low, xmax = high)) + 
  labs(x = 'Estimate w/ 95% credible interval', 
       y = 'Batting record', 
       color = 'Batting hand') + 
  theme_bw()
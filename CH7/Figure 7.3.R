# setup
library(dplyr)
library(tidyr)
library(Lahman)
library(ggplot2)
library(stats4)

career <- Batting %>%
  filter(AB > 0) %>%
  anti_join(Pitching, by = 'playerID') %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB)) %>%
  mutate(average = H / AB)

career <- People %>%
  tbl_df() %>%
  dplyr::select(playerID, nameFirst, nameLast,) %>%
  unite(name, nameFirst, nameLast, sep = ' ') %>%
  inner_join(career, by = 'playerID') %>%
  dplyr::select(-playerID)

ab_500 <- career %>%
  filter(AB > 500)

ll <- function(alpha, beta){
  x <- ab_500$H
  total <- ab_500$AB
  -sum(VGAM::dbetabinom.ab(x, total, alpha, beta, log = TRUE))
}
m <- mle(ll, start = list(alpha = 1, beta = 10), method = 'L-BFGS-B', 
         lower = c(0.0001, 0.1))
ab <- coef(m)
alpha0 <- ab[1]
beta0 <- ab[2]

career_eb <- career %>%
  mutate(eb_estimate = (alpha0 + H) / (alpha0 + beta0 + AB), 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H) %>%
  arrange(desc(eb_estimate))

library(gamlss)

fit <- gamlss(cbind(H, AB - H) ~ log(AB), 
              data = career_eb, 
              family = BB(mu.link = 'identity'))

mu0 <- 0.141
muAB <- 0.015
sigma <- exp(-6.35)

# Figure 7.3
AB_numbers <- tibble::tibble(
  AB = c(1, 10, 100, 1000, 10000), 
  mu_i = mu0 + muAB*log(AB)
)

x_grid <- seq(0.08, 0.35, by = 0.00002)

AB_numbers <- AB_numbers %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, mu_i/sigma, (1 - mu_i)/sigma))

ggplot(AB_numbers, aes(x = x, y = density, color = factor(AB))) + 
  geom_line(linewidth = 0.7) + 
  labs(x = 'Batting average', y = 'Prior density', color = 'AB') + 
  theme_bw()
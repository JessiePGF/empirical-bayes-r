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

# Figure 7.4
mu <- fitted(fit, parameter = 'mu')
sigma <- fitted(fit, parameter = 'sigma')

career_eb_wAB <- career_eb %>%
  dplyr::select(name, H, AB, original_eb = eb_estimate) %>%
  mutate(mu = mu, 
         alpha0 = mu / sigma, 
         beta0 = (1 - mu) / sigma, 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H, 
         new_eb = alpha1 / (alpha1 + beta1))

ggplot(career_eb_wAB, aes(x = original_eb, y = new_eb, color= AB)) + 
  geom_point(size = 1.2, alpha = 0.9) + 
  scale_color_continuous(trans = 'log10', 
                         breaks = c(1, 10, 100, 1000, 10000), 
                         label = c('1', '10', '100', '1000', '10000')) + 
  geom_abline(slope = 1, color = 'red', linewidth = 0.6) + 
  labs(x = 'Original EB Estimate', 
       y = 'EB Estimate w/AB term', 
       color = 'AB') + 
  theme_bw()
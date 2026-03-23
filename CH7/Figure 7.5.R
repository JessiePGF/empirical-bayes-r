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

fit <- gamlss(cbind(H, AB - H) ~log(AB), 
              data = career_eb, 
              family = BB(mu.link = 'identity'))
mu <- fitted(fit, parameter = 'mu')
sigma <- fitted(fit, parameter = 'sigma')

career_eb <- career_eb %>%
  dplyr::select(name, H, AB, average, eb_estimate)

career_eb_wAB <- career_eb %>%
  mutate(mu = mu, 
         alpha0 = mu / sigma, 
         beta0 = (1 - mu) / sigma, 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H, 
         new_eb = alpha1 / (alpha1 + beta1)) %>%
  dplyr::select(name, H, AB, average, eb_estimate, new_eb)

figure7_5 <- career_eb_wAB %>%
  filter(AB >= 10) %>%
  transmute(AB, ' Raw H / AB' = average, 'EB Estimate' = eb_estimate, 
            'EB w/ Regression' = new_eb) %>%
  pivot_longer(cols = c(' Raw H / AB', 'EB Estimate', 'EB w/ Regression'), 
               names_to = 'type', values_to = 'estimate')

hline_df <- tibble::tibble(
  type = 'EB Estimate', 
  yint = alpha0 / (alpha0 + beta0)
)

ggplot(figure7_5, aes(x = AB, y = estimate)) + 
  geom_point(color = 'black', size = 1.2) + 
  scale_x_log10(breaks = c(10, 100, 1000, 10000)) + 
  geom_hline(data = hline_df, aes(yintercept = yint),  
             color = 'red', linewidth = 0.45) + 
  geom_smooth(data = subset(figure7_5, type == 'EB w/ Regression'), 
              color = 'red', linewidth = 0.45, se = FALSE, method = 'lm') + 
  facet_wrap(~type, nrow = 1) + 
  labs(x = 'At-Bats (AB)', y = 'Estimate') + 
  theme_bw()
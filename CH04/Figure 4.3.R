# setup
library(dplyr)
library(tidyr)
library(Lahman)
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
  mutate(eb_estimate = (alpha0 + H) / (alpha0 + beta0 + AB))

career_eb <- career_eb %>%
  mutate(alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)

yankee_1998_career <- career_eb %>%
  filter(name %in% c('Bernie Williams', 
                     'Chuck Knoblauch', 
                     'Darryl Strawberry', 
                     'Derek Jeter', 
                     'Jorge Posada', 
                     'Scott Brosius', 
                     'Tino Martinez')) %>%
  filter(H > 100) %>%
  mutate(low = qbeta(0.025, alpha1, beta1), 
         high = qbeta(0.975, alpha1, beta1))

# Figure 4.3
library(ggplot2)

yankee_1998_career %>%
  mutate(name = reorder(name, eb_estimate)) %>%
  ggplot(aes(eb_estimate, name)) + 
  geom_point() + 
  geom_errorbarh(aes(xmin = low, xmax = high)) + 
  geom_vline(xintercept = alpha0 / (alpha0 + beta0), 
             color = 'red', lty = 2) + 
  labs(x = 'Estimated batting average (w / 95% interval)', 
       y = 'Player') + 
  theme_bw()
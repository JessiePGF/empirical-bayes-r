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

# Figure 7.1
figure7_1 <- career_eb %>%
  filter(AB >= 10)

ggplot(figure7_1, aes(x = AB, y = average)) + 
  geom_point(color = 'black', size = 1.5) + 
  scale_x_log10(breaks = c(10, 100, 1000, 10000)) + 
  geom_smooth(method = 'lm',se = FALSE , color = 'dodgerblue3', linewidth = 0.8) + 
  labs(x = 'Number of at-bats (AB)', 
       y = 'Raw batting average (H / AB)') + 
  theme_bw()
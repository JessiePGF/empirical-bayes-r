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
  mutate(eb_estimate = (alpha0 + H) / (alpha0 + beta0 + AB), 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)

# Figure 5.1
x_grid <- seq(0.27, 0.33, by = 0.00005)

ha_df <- career_eb %>%
  filter(name == 'Hank Aaron') %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, alpha1, beta1))

highlight_df <- ha_df %>%
  filter(x <= 0.3)

library(ggplot2)

ggplot(ha_df, aes(x = x, y = density)) + 
  geom_line(color = 'black', linewidth = 0.7) + 
  geom_vline(xintercept = 0.3, color = 'red', linetype = 'dashed', 
             linewidth = 0.7) + 
  geom_ribbon(data = highlight_df, aes(x = x, xmax = 0.3, ymin = 0, ymax = density), 
              fill = 'red', alpha = 0.2, inherit.aes = FALSE) + 
  labs(x = 'Batting average', 
       y = 'density') + 
  theme_bw()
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

# Figure 4.1
career_eb <- career_eb %>%
  mutate(alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)

library(ggplot2)

yankee_1998_career <- career_eb %>%
  filter(name %in% c('Bernie Williams', 
                     'Chuck Knoblauch', 
                     'Darryl Strawberry', 
                     'Derek Jeter', 
                     'Jorge Posada', 
                     'Scott Brosius', 
                     'Tino Martinez')) %>%
  filter(H > 100)

x_grid <- seq(0.18, 0.33, by = 0.00005)

post_df <- yankee_1998_career %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, alpha1, beta1))

prior_df <- tibble::tibble(
  x = x_grid, 
  density = dbeta(x, alpha0, beta0)
)

ggplot(post_df, aes(x = x, y = density, color = name)) + 
  geom_line(linewidth = 0.7) + 
  geom_line(data = prior_df, aes(x = x, y = density), inherit.aes = FALSE, 
            color = 'black', linetype = 'dashed') + 
  labs(x = 'Batting average', 
       y = 'density', 
       color = 'Player') + 
  theme_bw()
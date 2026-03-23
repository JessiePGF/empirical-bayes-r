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
         beta1 = beta0 + AB - H) %>%
  arrange(desc(eb_estimate))

# Figure 6.1
aaron <- career_eb %>% filter(name == 'Hank Aaron')
piazza <- career_eb %>% filter(name == 'Mike Piazza')
two_players <- bind_rows(aaron, piazza)

x_grid <- seq(0.28, 0.33, by = 0.00005)

two_players <- two_players %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, alpha1, beta1))

library(ggplot2)

ggplot(two_players, aes(x = x, y = density, color = name)) + 
  geom_line(linewidth = 0.7) + 
  labs(x = 'Batting average', 
       y = 'density', 
       color = NULL) + 
  theme_bw()

# Figure 6.2
matsui <- career_eb %>% filter(name == 'Hideki Matsui')
three_players <- bind_rows(aaron, matsui, piazza)

x_grid2 <- seq(0.26, 0.33, by = 0.00005)

three_players <- three_players %>%
  tidyr::crossing(x = x_grid2) %>%
  mutate(density = dbeta(x, alpha1, beta1))

ggplot(three_players, aes(x = x, y = density, color = name)) + 
  geom_line(linewidth = 0.7) + 
  labs(x = 'Batting average', 
       y = 'density', 
       color = NULL) + 
  theme_bw()
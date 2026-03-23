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

# Figure 4.4
name4_4 <- career_eb %>%
  filter(name %in% c('Jalal Leach', 'Mike Griffin', 
                     'Don Blasingame', 'Dave Henderson', 
                     'Ed Bailey', 'Gerald Laird', 
                     'Gordon Slade', 'Kid Nance', 
                     'Lou Frazier', 'Stew Hofferth', 
                     'Loren Babe', 'Paul Ratliff', 
                     'Duke Carmel', 'Guy Sularz', 
                     'Jim Eppard', 'George Blackerby', 
                     'Don Hasenmayer', 'Randy Schwartz', 
                     'Art Benedict', 'Henry Peploski')) %>%
  arrange(desc(AB)) %>%
  mutate(player_label = paste0(name, ' ', '(', H, '/', AB, ')'), 
         player_label = factor(player_label, levels = player_label))

credible_ci <- name4_4 %>%
  select(-player_label) %>%
  mutate(alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H) %>%
  mutate(low = qbeta(0.025, alpha1, beta1), 
         high = qbeta(0.975, alpha1, beta1))

credible_plot <- credible_ci %>%
  inner_join(name4_4 %>% select(name, player_label), by = 'name') %>%
  transmute(player_label, estimate = eb_estimate, low, high, 
            interval = 'Credible')

confidence_ci <- name4_4 %>%
  select(-player_label) %>%
  select(-average) %>%
  mutate(low = qbeta(0.025, H, AB - H + 1), 
         high = qbeta(0.975, H + 1, AB - H))

confidence_plot <- confidence_ci %>%
  inner_join(name4_4 %>% select(name, player_label, average), by = 'name') %>%
  transmute(player_label, estimate = average, low, high, 
            interval = 'Confidence')

figure4_4 <- bind_rows(confidence_plot, credible_plot)

library(ggplot2)

ggplot(figure4_4, aes(x = estimate, y = player_label, color = interval)) + 
  geom_point() + 
  geom_errorbarh(aes(xmin = low, xmax = high)) + 
  geom_vline(xintercept = alpha0 / (alpha0 + beta0), linetype = 'dashed', 
             color = 'red', linewidth = 0.7) + 
  labs(x = 'Estimated batting average', 
       y = 'Player', 
       color = NULL) + 
  theme_bw()
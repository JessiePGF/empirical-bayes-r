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

# Figure 6.5
name6_5 <- career_eb %>%
  filter(name %in% c('Warren Cromartie', 'Frank Baumholtz', 
                     'Marty Cordova', 'Jake Stenzel', 
                     'Patrick Gillespie', 'Bob Lillis', 
                     'Chico Salmon', 'Jose Tabata', 
                     'Art Griggs', 'Brock Holt', 
                     'Culley Rikard', 'Reggie Abercrombie', 
                     'Tony Daniels', 'Carlos Sanchez', 
                     'Jimmy Shevlin', 'Zelous Wheeler', 
                     'Jim Williams', 'Jeff Doyle', 
                     'Harry Little', 'Bill Melton')) %>%
  arrange(desc(AB)) %>%
  mutate(player_label = paste0(name, ' ', '(', H, '/', AB, ')'), 
         player_label = factor(player_label, levels = player_label))

piazza <- career_eb %>% filter(name == 'Mike Piazza') %>%
  mutate(low = qbeta(0.025, alpha1, beta1), 
         high = qbeta(0.975, alpha1, beta1))
pH <- piazza$H
pAB <- piazza$AB
p_hat <- pH / pAB
peb <- piazza$eb_estimate
p_low <- piazza$low
p_high <- piazza$high

credible_ci <- name6_5 %>%
  rowwise() %>%
  mutate(low = quantile(rbeta(1e6, alpha1, beta1) - rbeta(1e6, piazza$alpha1, piazza$beta1), 0.025), 
         high = quantile(rbeta(1e6, alpha1, beta1) - rbeta(1e6, piazza$alpha1, piazza$beta1), 0.975)
         ) %>%
  ungroup()

credible_plot <- credible_ci %>%
  transmute(player_label, estimate = eb_estimate - peb, low, high, 
            interval = 'Credible')

library(purrr)

confidence_ci <- name6_5 %>%
  mutate(conf = map2(H, AB, ~prop.test(
    x = c(.x, pH), 
    n = c(.y, pAB)
    )$conf.int), 
    low = map_dbl(conf, 1), 
    high = map_dbl(conf, 2), 
    estimate = (H / AB) - p_hat)

confidence_plot <- confidence_ci %>%
  transmute(player_label, estimate, low, high, interval = 'Confidence')

figure6_5 <- bind_rows(credible_plot, confidence_plot)

library(ggplot2)

ggplot(figure6_5, aes(x = estimate, y = player_label, color = interval)) + 
  geom_point() + 
  geom_errorbarh(aes(xmin = low, xmax = high)) + 
  labs(x = 'player average - Piazza average', 
       y = 'Player', 
       color = 'type') + 
  theme_bw()
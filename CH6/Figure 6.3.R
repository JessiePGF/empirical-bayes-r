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

aaron <- career_eb %>% filter(name == 'Hank Aaron')
piazza <- career_eb %>% filter(name == 'Mike Piazza')

# Simulation
piazza_simulation <- rbeta(1e6, piazza$alpha1, piazza$beta1)
aaron_simulation <- rbeta(1e6, aaron$alpha1, aaron$beta1)

sim <- mean(piazza_simulation > aaron_simulation)
sim
# Integration
d <- 0.00002
limits <- seq(0.29, 0.33, d)

sum(outer(limits, limits, function(x, y){
  (x > y)*dbeta(x, piazza$alpha1, piazza$beta1)*dbeta(y, aaron$alpha1, aaron$beta1)*d^2
}))

# Figure 6.3
joint_df <- tidyr::crossing(
  x = seq(0.29, 0.32, by = 0.00002), 
  y = seq(0.29, 0.32, by = 0.00002)) %>%
  mutate(density = dbeta(x, piazza$alpha1, piazza$beta1)*
           dbeta(y, aaron$alpha1, aaron$beta1))

library(ggplot2)

ggplot(joint_df, aes(x = x, y = y, fill = density)) + 
  geom_raster(interpolate = TRUE) + 
  scale_fill_gradient(low = 'white', high = 'red') + 
  geom_abline(intercept = 0, slope = 1, color = 'black', 
              linewidth = 0.7) + 
  coord_equal() + 
  labs(x = 'Piazza batting average', 
       y = 'Aaron batting average') + 
  theme_bw() + 
  theme(legend.position = 'none')
library(dplyr)

num_trials <- 10e6

simulations <- data_frame(
  true_average = rbeta(num_trials, 81, 219), 
  hits = rbinom(num_trials, 300, true_average)
)

simulations


hit_100 <- simulations %>%
  filter(hits == 100)

hit_100

# Figure 2.4
library(ggplot2)

ggplot(hit_100, aes(x = true_average)) + 
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 24, 
                 fill = 'grey30', 
                 color = 'NA') + 
  geom_density(color = 'red', linewidth = 1) + 
  labs(x = 'Batting average of players who got 100 H / 300 AB', 
       y = 'density') + 
  theme_bw()

# Figure 2.5
simulations %>%
  filter(hits %in% c(60, 80, 100)) %>%
  ggplot(aes(true_average, color = factor(hits))) + 
  geom_density() + 
  labs(x = 'True average of players with H hits / 300 at-bats') + 
  theme_bw()
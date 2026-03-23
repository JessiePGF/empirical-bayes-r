library(dplyr)
library(tidyr)
library(ggplot2)
library(MCMCpack)

alpha_list <- list(
  '1, 1, 1, 1, 1' = c(1, 1, 1, 1, 1), 
  '5, 2, 2, 1, 1' = c(5, 2, 2, 1, 1), 
  '50, 20, 20, 10, 10' = c(50, 20, 20, 10, 10)
)

n_sims <- 100000

sim_df <- purrr::imap_dfr(alpha_list, function(a, label){
  draws <- MCMCpack::rdirichlet(n_sims, a)
  as_tibble(draws) %>%
    setNames(as.character(1:5)) %>%
    mutate(alpha_set = label, .before = 1)
})

figure10_2 <- sim_df %>%
  pivot_longer(cols = '1':'5', names_to = 'category', values_to = 'value') %>%
  mutate(
    category = factor(category, levels = as.character(1:5)), 
    alpha_set = factor(alpha_set, levels = names(alpha_list))
  )

ggplot(figure10_2, aes(x = value)) + 
  geom_histogram(bins = 30) + 
  facet_grid(alpha_set ~ category, scales = 'free_y') + 
  labs(x = 'Value from Dirichlet simulation', 
       y = 'count') + 
  theme_bw()
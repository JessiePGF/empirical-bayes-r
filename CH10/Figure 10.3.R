# setup
library(Lahman)
library(dplyr)
library(tidyr)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamesPitched = sum(G)) %>%
  filter(gamesPitched > 3)

player_names <- People %>%
  transmute(playerID, name = paste(nameFirst, nameLast))

hit_types <- Batting %>%
  filter(AB > 0) %>%
  anti_join(pitchers, by = 'playerID') %>%
  rename(Double = X2B, Triple = X3B) %>%
  group_by(playerID) %>%
  summarize_each(funs(sum(., na.rm = TRUE)), AB, H, Double, Triple, HR) %>%
  inner_join(player_names, by = 'playerID') %>%
  transmute(playerID, name, AB, H, 
            Single = H - Double - Triple - HR, 
            Double, Triple, HR, NonHit = AB - H)

hit_500 <- hit_types %>%
  filter(AB >= 500)

hit_matrix <- hit_500 %>%
  select(Single, Double, Triple, HR, NonHit) %>%
  as.matrix()

dm_fit <- DirichletMultinomial::dmn(hit_matrix, 1)

library(broom)

tidy.DMN <- function(x, ...){
  ret <- as.data.frame(x@fit)
  tbl_df(fix_data_frame(ret, c("conf.low", "estimate", "conf.high")))
}

dm_params <- tidy(dm_fit)

# Figure 10.3
hit_500 <- hit_500 %>%
  transmute(
    Single = Single/AB, 
    Double = Double/AB, 
    Triple = Triple/AB, 
    HR = HR/AB) %>%
  pivot_longer(everything(), names_to = 'type', values_to = 'value') %>%
  mutate(type = factor(type, levels = c('Single', 'Double', 'Triple', 'HR')))

alpha_hat <- dm_params %>%
  select(term, estimate)

alpha_total <- alpha_hat %>%
  summarize(alpha_total = sum(estimate)) %>% pull(alpha_total)

alpha_hat <- alpha_hat %>%
  filter(term %in% c('Single', 'Double', 'Triple', 'HR')) %>%
  transmute(type = term, alpha = estimate) %>%
  mutate(type = factor(type, levels = c('Single', 'Double', 'Triple', 'HR')))


x_grid <- seq(0, 0.3, by = 0.00002)

density_line <- alpha_hat %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, shape1 = alpha, shape2 = (alpha_total - alpha)))

library(ggplot2)

ggplot(hit_500, aes(x = value)) + 
  geom_histogram(aes(y = after_stat(density)), bins = 80) + 
  geom_line(data = density_line, aes(x = x, y = density), 
            color = 'red', inherit.aes = FALSE) + 
  facet_wrap(~ type, ncol = 2, scales = 'free_y') + 
  labs(x = '% of at-bats', y = 'Density') + 
  theme_bw()
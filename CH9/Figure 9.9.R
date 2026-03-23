# setup
library(dplyr)
library(tidyr)
library(Lahman)
library(ggplot2)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamePitched = sum(G)) %>%
  filter(gamePitched > 3)

career <- Batting %>%
  filter(AB > 0, lgID =='NL', yearID >= 1980) %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB), year = mean(yearID)) %>%
  mutate(average = H/AB, 
         isPitcher = playerID %in% pitchers$playerID)

career <- People %>%
  tibble::as_tibble() %>%
  dplyr::select(playerID, nameFirst, nameLast, bats) %>%
  unite(name, nameFirst, nameLast, sep = ' ') %>%
  inner_join(career, by = 'playerID')

set.seed(2016)

starting_data <- career %>%
  filter(AB >= 20) %>%
  dplyr::select(-year, -bats, -isPitcher) %>%
  mutate(cluster = factor(sample(c('A', 'B'), n(), replace = TRUE)))

fit_bb_mle <- function(x, n){
  ll <- function(alpha, beta){
    -sum(VGAM::dbetabinom.ab(x, n, alpha, beta, log = TRUE))
  }
  m <- stats4::mle(ll, start = list(alpha = 3, beta = 10), 
                   method = 'L-BFGS-B', lower = c(0.001, 0.001))
  ab <- stats4::coef(m)
  tibble::tibble(alpha = ab[1], beta = ab[2])
}

set.seed(1337)

iterate_em <- function(state, ...){
  # maximization
  fits <- state$assignments %>%
    group_by(cluster) %>%
    do(fit_bb_mle(.$H, .$AB)) %>%
    ungroup()
  
  #expectation
  assignments <- state$assignments %>%
    dplyr::select(playerID:average) %>%
    crossing(fits) %>%
    mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha,beta)) %>%
    group_by(playerID) %>%
    top_n(1, likelihood) %>%
    ungroup()
  
  list(assignments = assignments, fits = fits)
}

library(purrr)
init <- list(assignments = starting_data)
iterations <- accumulate(1:5, iterate_em, .init = init)
final_parameters <- last(iterations)$fits

career_likelihoods <- career %>%
  filter(AB > 20) %>%
  crossing(final_parameters) %>%
  mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha, beta)) %>%
  group_by(playerID) %>%
  mutate(posterior = likelihood/sum(likelihood))

# Figure 9.9
# players that batted exactly 100 vary depending on the time period,  
# to make this chart a 2x3 grid, I selected Kevin Gausman whose hits 
# matched Juan Nicasio (12/100) in the book
AB_100 <- career %>% 
  filter(AB == 100) %>%
  slice(1:6) %>%
  select(playerID, name, H, AB, average)

x_grid <- tibble::tibble(x = seq(0, 0.4, by = 0.00002))

posterior_density <- AB_100 %>%
  inner_join(
    career_likelihoods %>% select(playerID, cluster, alpha, beta, posterior), 
    by = 'playerID'
  ) %>%
  tidyr::crossing(x_grid) %>%
  mutate(component = dbeta(x, shape1 = alpha + H, shape2 = beta + AB - H), 
         weighted = posterior*component) %>%
  group_by(playerID, name, H, AB, average, x) %>%
  summarize(density = sum(weighted), .groups = 'drop')

posterior_density <- posterior_density %>%
  mutate(label = paste0(name, ' (', H, '/', AB, ')')) %>%
  group_by(label) %>%
  mutate(H_player = first(H)) %>%
  ungroup() %>%
  mutate(label = factor(label, levels = unique(label[order(H_player)])))

AB_100 <- AB_100 %>%
  mutate(label = paste0(name, ' (', H, '/', AB, ')'))

ggplot(posterior_density, aes(x = x, y = density, color = name)) + 
  geom_line() + 
  geom_vline(data = AB_100, aes(xintercept = average), 
             color = 'black', linetype = 'dashed') + 
  facet_wrap(~ label, ncol = 3) + 
  labs(x = 'Batting average (actual average shown as dashed line)', 
       y = 'Posterior density after updating') + 
  guides(color = 'none') + 
  theme_bw()
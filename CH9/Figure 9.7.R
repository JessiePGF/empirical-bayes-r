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

# Figure 9.7
h_grid <- tibble::tibble(H = 1:100)

likelihood_df <- final_parameters %>%
  tidyr::crossing(h_grid) %>%
  mutate(
    likelihood = VGAM::dbetabinom.ab(H, size = 100, alpha, beta)
  )

AB_100 <- career %>% # players that batted exactly 100 vary depending on the time period
  filter(AB == 100)

ggplot(likelihood_df, aes(x = H, y = likelihood, color = cluster)) + 
  geom_line(linewidth = 0.7) + 
  coord_cartesian(xlim = c(0, 45)) + 
  geom_vline(data = AB_100, aes(xintercept = H), linetype = 'dashed', 
             color = 'black') + 
  geom_text(data = AB_100, aes(x = H, y = -0.02, label = name), 
            angle = 270, inherit.aes = FALSE, size = 3.5, hjust = 1) + 
  labs(x = 'H (out of 100 at-bats)', 
       y = 'Likelihood of this H out of 100 hits', 
       color = 'cluster') + 
  theme_bw()
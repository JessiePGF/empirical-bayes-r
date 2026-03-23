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

career_assignments <- career_likelihoods %>%
  top_n(1, posterior) %>%
  ungroup()

# Result 9.3
counts <- career_assignments %>%
  mutate(true_category = if_else(isPitcher, 'Pitcher', 'Non-pitcher')) %>%
  count(true_category, cluster)

result9_3 <- tibble::tibble(
  'True category' = c('Non-pitcher', 'Pitcher'), 
  'A' = c(
    counts$n[counts$true_category == 'Non-pitcher' & counts$cluster == 'A'], 
    counts$n[counts$true_category == 'Pitcher' & counts$cluster == 'A']
  ), 
  'B' = c(
    counts$n[counts$true_category == 'Non-pitcher' & counts$cluster == 'B'], 
    counts$n[counts$true_category == 'Pitcher' & counts$cluster == 'B']
  )
)
result9_3
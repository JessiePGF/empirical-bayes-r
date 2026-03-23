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
  filter(AB >= 20) %>%
  crossing(final_parameters) %>%
  mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha, beta)) %>%
  group_by(playerID) %>%
  mutate(posterior = likelihood/sum(likelihood))

career_assignments <- career_likelihoods %>%
  top_n(1, posterior) %>%
  ungroup()

eb_shrinkage <- career_likelihoods %>%
  mutate(shrunken_average = (H + alpha)/(AB + alpha + beta)) %>%
  group_by(playerID) %>%
  summarize(shrunken_average = sum(posterior*shrunken_average))

# Figure 9.10
raw_df <- career %>%
  filter(AB >= 20) %>%
  select(playerID, average, AB)

overall_fit <- fit_bb_mle(
  x = career %>% filter(AB >= 20) %>% pull(H), 
  n = career %>% filter(AB >= 20) %>% pull(AB)
)
alpha0 <- overall_fit$alpha
beta0 <- overall_fit$beta

single_eb_df <- career %>%
  filter(AB >= 20) %>%
  transmute(playerID, AB, estimate = (alpha0 + H)/(beta0 + alpha0 + AB))

single_prior_mean <- alpha0/(alpha0 + beta0)

mixture <- left_join(career_assignments, eb_shrinkage, by = 'playerID') %>%
  transmute(playerID, AB, cluster, shrunken_average)

cluster_mean <- final_parameters %>%
  transmute(assignment = cluster, mean = alpha/(alpha + beta))

assignment_df <- career_assignments %>%
  select(playerID, cluster) %>%
  rename(assignment = cluster)

figure9_10 <- raw_df %>%
  left_join(assignment_df, by = 'playerID') %>%
  transmute(playerID, AB, assignment, panel = ' Raw batting average', y = average) %>%
  bind_rows(
    single_eb_df %>%
      left_join(assignment_df, by = 'playerID') %>%
      transmute(playerID, AB, assignment, panel = 'EB estimate', y = estimate), 
    mixture %>%
      left_join(assignment_df, by = 'playerID') %>%
      transmute(playerID, AB, assignment, panel = 'EB estimate; mixture model', 
                y = shrunken_average)
  ) %>%
  filter(AB > 50)

ggplot(figure9_10, aes(x = AB, y = y, color = assignment)) + 
  geom_point() + 
  scale_x_log10(breaks = c(100, 1000, 10000)) + 
  facet_wrap(~ panel, nrow = 1) + 
  geom_hline(data = tibble::tibble(panel = 'EB estimate', yint = single_prior_mean), 
             aes(yintercept = yint), linetype = 'dashed') + 
  geom_hline(data = cluster_mean %>% 
               mutate(panel = 'EB estimate; mixture model', yint = mean), 
             aes(yintercept = mean), linetype = 'dashed') + 
  labs(x = 'AB', y = 'Estimated beatting average', color = 'Assignment') + 
  theme_bw()
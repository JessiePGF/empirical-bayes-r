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

fits <- starting_data %>%
  group_by(cluster) %>%
  do(fit_bb_mle(.$H, .$AB)) %>%
  ungroup()

crosses <- starting_data %>%
  dplyr::select(-cluster) %>%
  crossing(fits) %>%
  mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha, beta))

assignments <- starting_data %>%
  dplyr::select(-cluster) %>%
  crossing(fits) %>%
  mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha, beta)) %>%
  group_by(playerID) %>%
  top_n(1, likelihood) %>%
  ungroup()

# Figure 9.5
assignments2 <- assignments %>%
  mutate(likelihood = VGAM::dbetabinom.ab(H, AB, alpha, beta)) %>%
  group_by(playerID) %>%
  top_n(1, likelihood) %>%
  ungroup()

fits2 <- assignments2 %>%
  group_by(cluster) %>%
  do(fit_bb_mle(.$H, .$AB)) %>%
  ungroup()

x_grid <- seq(0, 0.4, by = 0.00002)

curve9_5 <- fits2 %>%
  tidyr::crossing(x = x_grid) %>%
  mutate(density = dbeta(x, alpha, beta))

bins <- 30
bw <- diff(range(assignments2$average))/bins
n <- nrow(assignments2)
curve9_5$count <- curve9_5$density*bw*n

ggplot(assignments2, aes(x = average, fill = cluster)) + 
  geom_histogram(bins = bins, alpha = 0.3, position = 'identity', 
                 color = NA) + 
  geom_line(data= curve9_5, aes(x = x, y = count, color = cluster), 
            linewidth = 0.7, inherit.aes = FALSE) + 
  labs(x = 'average', y = 'count', fill = 'cluster') + 
  theme_bw()
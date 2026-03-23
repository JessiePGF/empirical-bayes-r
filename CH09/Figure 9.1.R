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

# Figure 9.1
figure9_1 <- career %>%
  mutate(type = ifelse(isPitcher, 'Pitcher', 'Non-Pitcher')) %>%
  filter(average > 0, average < 1) %>%
  filter(AB >= 20)

figure9_1$type <- factor(figure9_1$type, levels = c('Pitcher', 'Non-Pitcher'))

library(stats4)

ll <- function(alpha, beta){
  x <- figure9_1$H
  total <- figure9_1$AB
  -sum(VGAM::dbetabinom.ab(x, total, alpha, beta, log = TRUE))
}
m <- mle(ll, start = list(alpha = 1, beta = 10), method = 'L-BFGS-B', 
         lower = c(0.0001, 0.1))
ab <- coef(m)

alpha <- ab[1]
beta <- ab[2]
bins <- 30
bw <- diff(range(figure9_1$average))/bins
n <- nrow(figure9_1)

ggplot(figure9_1, aes(x = average, fill = type)) + 
  geom_histogram(bins = bins, position = 'identity', color = NA) + 
  stat_function(
    fun = function(x) n*bw*dbeta(x, alpha, beta), 
    color = 'black', linetype = 'dashed', linewidth = 0.7, 
    inherit.aes = FALSE) + 
  labs(x = 'Batting average (H / AB)', y = 'count', fill = NULL) + 
  theme_bw()
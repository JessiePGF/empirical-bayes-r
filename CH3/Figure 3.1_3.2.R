library(dplyr)
library(tidyr)
library(Lahman)

career <- Batting %>%
  filter(AB > 0) %>%
  anti_join(Pitching, by = 'playerID') %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB)) %>%
  mutate(average = H / AB)

career <- People %>%
  tbl_df() %>%
  dplyr::select(playerID, nameFirst, nameLast) %>%
  unite(name, nameFirst, nameLast, sep = ' ') %>%
  inner_join(career, by = 'playerID') %>%
  dplyr::select(-playerID)

# Figure 3.1
library(ggplot2)
ab_500 <- career %>%
  filter(AB > 500)

ggplot(ab_500, aes(x = average)) + 
  geom_histogram(aes(y = after_stat(count)), 
                 fill = 'grey40', 
                 bins = 40, 
                 color = 'NA') + 
  labs(x = 'average', 
       y = 'count') +
  theme_bw()

# Figure 3.2
library(stats4)

# log-likelihood function
ll <- function(alpha, beta){
  x <- ab_500$H
  total <- ab_500$AB
  -sum(VGAM::dbetabinom.ab(x, total, alpha, beta, log = TRUE))
}

# maximum likelihood estimation
m <- mle(ll, start = list(alpha = 1, beta = 10), method = 'L-BFGS-B', 
                          lower = c(0.0001, 0.1))
ab <- coef(m)

alpha0 <- ab[1]
beta0 <- ab[2]

ggplot(ab_500, aes(x = average)) + 
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 40, 
                 fill = 'grey40', 
                 color = 'NA') + 
  stat_function(fun = dbeta, 
                args = list(alpha0, beta0), 
                color = 'red', 
                linewidth = 1.5) + 
  labs(x = 'Batting average', 
       y = 'density') + 
  theme_bw()
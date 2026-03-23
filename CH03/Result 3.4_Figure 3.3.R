library(Lahman)
library(dplyr)
library(tidyr)
library(stats4)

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

ab_500 <- career %>%
  filter(AB > 500)
ll <- function(alpha, beta){
  x <- ab_500$H
  total <- ab_500$AB
  -sum(VGAM::dbetabinom.ab(x, total, alpha, beta, log = TRUE))
}
m <- mle(ll, start = list(alpha = 1, beta = 10), method = 'L-BFGS-B', 
         lower = c(0.0001, 0.1))
ab <- coef(m)
alpha0 <- ab[1]
beta0 <- ab[2]

# Results 3.4
career_eb <- career %>%
  mutate(eb_estimate = (H + alpha0) / (AB + alpha0 + beta0))

# best players
career_eb %>%
  arrange(desc(eb_estimate)) %>%
  head(5)

# worst players
career_eb %>%
  arrange(eb_estimate) %>%
  head(5)

# Figure 3.3
library(ggplot2)

ggplot(career_eb, aes(x = average, y = eb_estimate, color = AB)) + 
  geom_point(alpha = 0.9, size = 1.5) + 
  scale_color_continuous(trans = 'log10', 
                         breaks = c(10, 100, 1000, 10000), 
                         labels = c('10', '100', '1000', '10000')) + 
  geom_abline(intercept = 0, slope = 1, color = 'red', linewidth = 0.8) + 
  geom_hline(yintercept = alpha0 / (alpha0 + beta0), 
             color = 'red', 
             linetype = 'dashed', 
             linewidth = 0.5) + 
  labs(x = 'Batting average', 
       y = 'Empirical Bayes batting average', 
       color = 'AB') + 
  theme_bw()
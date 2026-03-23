# setup
library(dplyr)
library(tidyr)
library(Lahman)
library(stats4)

career <- Batting %>%
  filter(AB > 0) %>%
  anti_join(Pitching, by = 'playerID') %>%
  group_by(playerID) %>%
  summarize(H = sum(H), AB = sum(AB)) %>%
  mutate(average = H / AB)

career <- People %>%
  tbl_df() %>%
  dplyr::select(playerID, nameFirst, nameLast,) %>%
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

career_eb <- career %>%
  mutate(eb_estimate = (alpha0 + H) / (alpha0 + beta0 + AB), 
         alpha1 = alpha0 + H, 
         beta1 = beta0 + AB - H)

career_eb <- career_eb %>%
  mutate(PEP = pbeta(0.3, alpha1, beta1))

# Figure 5.3
library(ggplot2)

ggplot(career_eb, aes(x = eb_estimate, y = PEP, color = AB)) + 
  geom_point(alpha = 0.9, size = 1) + 
  scale_color_continuous(trans = 'log10', 
                         breaks = c(10, 100, 1000, 10000), 
                         labels = c('10', '100', '1000', '10000')) + 
  geom_vline(xintercept = 0.3, color = 'red', linetype = 'dashed', 
             linewidth  =0.8) + 
  labs(x = '(Shrunken) batting average estimate', 
       y = 'Posterior Error Probability (PEP)', 
       color = 'AB') + 
  theme_bw()
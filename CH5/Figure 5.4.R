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

career_eb <- career_eb %>%
  arrange(PEP) %>%
  mutate(qvalue = cummean(PEP))

strict_hall_of_fame <- career_eb %>%
  filter(qvalue < 0.01)

# Figure 5.4
figure5_4 <- career_eb %>%
  filter(eb_estimate > 0.3) %>%
  arrange(qvalue) %>%
  mutate(n_included = row_number())

library(ggplot2)

ggplot(figure5_4, aes(x = qvalue, y = n_included)) + 
  geom_line(color = 'black', linewidth = 0.5) + 
  labs(x = 'q-value thershold', 
       y = 'Number of players included at this thereshold') + 
  theme_bw()
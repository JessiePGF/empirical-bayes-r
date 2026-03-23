# setup
library(dplyr)
library(tidyr)
library(Lahman)
library(ggplot2)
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
         beta1 = beta0 + AB - H) %>%
  arrange(desc(eb_estimate))

# Figure 7.2
figure7_2 <- career_eb %>%
  filter(AB >= 10) %>%
  transmute(AB, Raw = average, 'With EB Shrinkage' = eb_estimate) %>%
  pivot_longer(cols = c(Raw, 'With EB Shrinkage'), 
               names_to = 'type', values_to = 'estimate')

ggplot(figure7_2, aes(x = AB, y = estimate)) + 
  geom_point(color = 'black', size = 1.5) + 
  scale_x_log10(breaks = c(10, 100, 1000, 10000)) + 
  geom_hline(yintercept = alpha0 / (alpha0 + beta0), color = 'red', 
             linetype = 'dashed', linewidth = 1.2) + 
  geom_smooth(method = 'lm', color = 'dodgerblue3', se = FALSE, 
              linewidth = 0.8) + 
  facet_wrap(~type, nrow = 1) + 
  labs(x = 'AB', y = 'average') + 
  theme_bw()
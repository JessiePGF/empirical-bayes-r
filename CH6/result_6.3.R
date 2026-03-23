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
         beta1 = beta0 + AB - H) %>%
  arrange(desc(eb_estimate))

aaron <- career_eb %>% filter(name == 'Hank Aaron')
piazza <- career_eb %>% filter(name == 'Mike Piazza')
two_players <- bind_rows(aaron, piazza)

# chi-squared test
prop.test(two_players$H, two_players$AB)

# difference credible interval
credible_interval_approx <- function(a, b, c, d){
  u1 <- a / (a + b)
  u2 <- c / (c + d)
  var1 <- a*b / (((a + b)^2)*(a + b + 1))
  var2 <- c*d / (((c + d)^2)*(c + d + 1))
  
  mu_diff <- u2 - u1
  sd_diff <- sqrt(var1 + var2)
  
  data_frame(posterior = pnorm(0, mu_diff, sd_diff), 
             estimate = mu_diff, 
             conf.low = qnorm(0.025, mu_diff, sd_diff), 
             conf.high = qnorm(0.975, mu_diff, sd_diff))
}
credible_interval_approx(piazza$alpha1, piazza$beta1, 
                         aaron$alpha1, aaron$beta1)
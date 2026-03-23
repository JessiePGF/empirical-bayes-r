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

# Closed-form solution
h <- function(alpha_a, beta_a, 
              alpha_b, beta_b){
  j <- seq.int(0, round(alpha_b) - 1)
  log_vals <- (lbeta(alpha_a + j, beta_a + beta_b) - log(beta_b + j) - 
                 lbeta(1 + j, beta_b) - lbeta(alpha_a, beta_a))
  1 - sum(exp(log_vals))
}

h(piazza$alpha1, piazza$beta1, 
  aaron$alpha1, aaron$beta1)

# Closed-form approximation
h_approx <- function(alpha_a, beta_a, alpha_b, beta_b){
  u1 <- alpha_a / (alpha_a + beta_a)
  u2 <- alpha_b / (alpha_b + beta_b)
  var1 <- (alpha_a*beta_a) / (((alpha_a + beta_a)^2)*(alpha_a + beta_a + 1))
  var2 <- (alpha_b*beta_b) / (((alpha_b + beta_b)^2)*(alpha_b + beta_b + 1))
  pnorm(0, u2 - u1, sqrt(var1 + var2))
}
h_approx(piazza$alpha1, piazza$beta1, aaron$alpha1, aaron$beta1)

# Figure 6.4
x_grid <- seq(0.28, 0.33, by = 0.00002)

alpha_a <- piazza$alpha1
beta_a <- piazza$beta1
alpha_b <- aaron$alpha1
beta_b <- aaron$beta1

u1 <- alpha_a / (alpha_a + beta_a)
u2 <- alpha_b / (alpha_b + beta_b)
var1 <- (alpha_a*beta_a) / (((alpha_a + beta_a)^2)*(alpha_a + beta_a + 1))
var2 <- (alpha_b*beta_b) / (((alpha_b + beta_b)^2)*(alpha_b + beta_b + 1))

piazza_norm <- tibble::tibble(
  x = x_grid, 
  density = dnorm(x, u1, sqrt(var1))
)

aaron_norm <- tibble::tibble(
  x = x_grid, 
  density = dnorm(x, u2, sqrt(var2))
)

piazza_df <- piazza %>%
  tidyr::crossing(x = x_grid) %>% 
  mutate(density = dbeta(x, alpha1, beta1))

aaron_df <- aaron %>%
  tidyr::crossing(x = x_grid) %>% 
  mutate(density = dbeta(x, alpha1, beta1))

figure6_4 <- bind_rows(aaron_df, piazza_df)

library(ggplot2)

ggplot(figure6_4, aes(x = x, y = density, color = name)) + 
  geom_line(alpha = 0.8, linewidth = 0.7) + 
  geom_line(data = piazza_norm, aes(x = x, y = density), 
            linetype = 'dashed', color = 'black', linewidth = 0.7) + 
  geom_line(data = aaron_norm, aes(x = x, y = density), 
            linetype = 'dashed', color = 'black', linewidth = 0.7) + 
  labs(x = 'x', y = 'denstity', color = 'name') + 
  theme_bw()
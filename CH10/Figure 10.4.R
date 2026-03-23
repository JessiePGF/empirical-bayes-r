# setup
library(Lahman)
library(dplyr)
library(tidyr)

pitchers <- Pitching %>%
  group_by(playerID) %>%
  summarize(gamesPitched = sum(G)) %>%
  filter(gamesPitched > 3)

player_names <- People %>%
  transmute(playerID, name = paste(nameFirst, nameLast))

hit_types <- Batting %>%
  filter(AB > 0) %>%
  anti_join(pitchers, by = 'playerID') %>%
  rename(Double = X2B, Triple = X3B) %>%
  group_by(playerID) %>%
  summarize_each(funs(sum(., na.rm = TRUE)), AB, H, Double, Triple, HR) %>%
  inner_join(player_names, by = 'playerID') %>%
  transmute(playerID, name, AB, H, 
            Single = H - Double - Triple - HR, 
            Double, Triple, HR, NonHit = AB - H)

hit_500 <- hit_types %>%
  filter(AB >= 500)

hit_matrix <- hit_500 %>%
  select(Single, Double, Triple, HR, NonHit) %>%
  as.matrix()

dm_fit <- DirichletMultinomial::dmn(hit_matrix, 1)

library(broom)

tidy.DMN <- function(x, ...){
  ret <- as.data.frame(x@fit)
  tbl_df(fix_data_frame(ret, c("conf.low", "estimate", "conf.high")))
}

dm_params <- tidy(dm_fit)

par_total <- sum(dm_params$estimate)
par <- dm_params %>%
  select(term, estimate) %>%
  spread(term, estimate)

w <- c(1:4, 0)
slugging_mean <- sum(w*dm_params$estimate)/sum(dm_params$estimate)

hit_types_eb <- hit_types %>%
  mutate(slugging_eb = ((Single + par$Single) + 
                          (Double + par$Double)*2 + 
                          (Triple + par$Triple)*3 + 
                          (HR + par$HR)*4)/
           (AB + par_total))

# Figure 10.4
library(ggplot2)

figure10_4 <- hit_types_eb %>%
  mutate(slugging = (Single + Double*2 + Triple*3 + HR*4)/AB) %>%
  filter(AB > 3)

ggplot(figure10_4, aes(x = slugging, y = slugging_eb, color = AB)) + 
  geom_point() + 
  geom_hline(yintercept = slugging_mean, color = 'red', linetype = 'dashed') + 
  geom_abline(intercept = 0, slope = 1, color = 'red') + 
  scale_color_continuous(trans = 'log10', 
                         breaks = c(10, 100, 1000, 10000), 
                         label = c('10', '100', '1000', '10000')) + 
  labs(x = 'Slugging percentage', 
       y = 'Slugging percentage w/ empirical Bayes', 
       color = 'AB') + 
  theme_bw()
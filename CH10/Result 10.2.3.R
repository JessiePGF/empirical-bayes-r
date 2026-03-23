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

#install.packages("BiocManager")
#BiocManager::install("DirichletMultinomial")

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
dm_params
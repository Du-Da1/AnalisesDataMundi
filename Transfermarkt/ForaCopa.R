library(tidyverse)
library(lubridate)

url <- "https://raw.githubusercontent.com/martj42/international_results/master/results.csv"

resultados <- read_csv(url)

# Análise para Copas do Mundo

copas <- resultados %>%
  filter(tournament == "FIFA World Cup") %>%
  mutate(data = as.Date(date)) %>%
  mutate(year = year(data))

gf <- copas %>%
  mutate(sg = home_score - away_score) %>%
  select(home_team, year, sg) %>%
  rename(country = home_team)

gc <- copas %>%
  mutate(sg = away_score - home_score) %>%
  select(away_team, year, sg) %>%
  rename(country = away_team) 

df <- rbind(gf, gc) %>%
  aggregate(sg ~ country + year, mean, data=.) %>%
  group_by(year) %>%
  slice_max(order_by = sg, n = 1)

gcc %>%
  filter(year > 1949) %>%
  ggplot(aes(year, sg )) +
  geom_line() + theme_bw() +
  labs(x = "Ano", y = "Saldo de Gols (média por partida)")




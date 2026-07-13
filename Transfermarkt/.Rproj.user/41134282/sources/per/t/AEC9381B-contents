install.packages("remotes")
library(remotes)
library(tidyverse)
library(lubridate)
library(theme.datamundi) 


url <- "https://raw.githubusercontent.com/martj42/international_results/master/results.csv"

resultados <- read_csv(url)

# Apenas Brasil nos últimos ciclos pré-Copa

gf <- resultados %>%
  filter(tournament != "FIFA World Cup") %>%
  filter(home_team == "Brazil") %>%
  mutate(sg = home_score - away_score) %>%
  select(home_team, date, sg) %>%
  rename(country = home_team)

gc <- resultados %>%
  filter(tournament != "FIFA World Cup") %>%
  filter(away_team == "Brazil") %>%
  mutate(sg = away_score - home_score) %>%
  select(away_team, date, sg) %>%
  rename(country = away_team)

gcc <- rbind(gf, gc) %>%
  mutate(data = as.Date(date)) %>%
  mutate(year = year(data)) %>%
  aggregate(sg ~ year, mean, data=.)

#seculo xxi
anos_seculo <- c(2002, 2006, 2010, 2014, 2018, 2022, 2026)

#seculo XXi 
dados <- gcc %>%
  filter(year > 1999) %>%
  mutate(pico = sg > lag(sg, default = first(sg)) & sg > lead(sg, default = last(sg)))

picos <- dados %>% filter(pico == TRUE)

pontos_copa <- dados %>% filter(year %in% anos_seculo)

dados %>%
  ggplot(aes(year, sg)) +
  geom_line() +
  geom_vline(xintercept = anos_seculo, linetype = "dashed", color = "gray60", alpha = 0.6) +
  geom_point(data = pontos_copa, aes(year, sg), color = "orange", size = 2) +
  scale_x_continuous(breaks = anos_seculo) +
  theme_bw() + scale_y_continuous(limits = c(-2, 4)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Média de Saldo de Gols do Brasil no Século XXI", x = "Ano", y = "Saldo de Gols (média por partida)") +theme_datamundi() + theme(axis.text.x = element_text(angle = 40, hjust = 1))

ggsave(filename = "seculoXXI.png", dpi = 300,
       height = 2.5, width = 5)

#seculo XX
anos_copa <- c(1950, 1954, 1958, 1962, 1966, 1970, 1974,
               1978, 1982, 1986, 1990, 1994, 1998)
#seculo XX
dados <- gcc %>%
  filter(year > 1950 & year < 1999) %>%
  mutate(pico = sg > lag(sg, default = first(sg)) & sg > lead(sg, default = last(sg)))

picos <- dados %>% filter(pico == TRUE)

pontos_copa <- dados %>% filter(year %in% anos_copa)

dados %>%
  ggplot(aes(year, sg)) +
  geom_line() +
  geom_vline(xintercept = anos_copa, linetype = "dashed", color = "gray60", alpha = 0.6) +
  geom_point(data = pontos_copa, aes(year, sg), color = "orange", size = 2) +
  scale_x_continuous(breaks = anos_copa) +
  theme_bw() + scale_y_continuous(limits = c(-2, 4)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Média de Saldo de Gols do Brasil no Século XX",
x = "Ano", y = "Saldo de Gols (média por partida)") +theme_datamundi() + theme(axis.text.x = element_text(angle = 40, hjust = 1))

ggsave(filename = "seculoXX.png", dpi = 300,
       height = 2.5, width = 5)
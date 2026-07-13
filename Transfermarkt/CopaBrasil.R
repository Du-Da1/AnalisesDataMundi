library(remotes)
library(tidyverse)
library(lubridate)
library(theme.datamundi) 
library(dplyr)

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

#seculo XX

  # continuação:
  funXX <- gcc %>%
    mutate(copa = cut(year,
                      breaks = seq(1950, 1999, by = 4),
                      labels = seq(1954, 1999, by = 4),
                      right  = TRUE)) %>%
    filter(!is.na(copa)) %>%
    group_by(copa) %>%
    summarise(media_sg = mean(sg), .groups = "drop")
  
  ggplot(funXX, aes(x = copa, y = media_sg)) +
    geom_col(fill = "yellow", width = 0.7) +
    labs(
      title = "Média de saldo de gols do Brasil - Século XX",
      x     = "Anos da Copa",
      y     = "Média de saldo de gols"
    ) +
    theme_minimal(base_size = 13) + theme_datamundi() + theme(axis.text.x = element_text(angle = 40, hjust = 1)) +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linetype = "dashed", color = "white"),
      panel.grid.minor   = element_blank()
    ) +
    
    theme(
      
      plot.title = element_text(size = 30, face = "bold"),
      
      plot.subtitle = element_text(size = 25, face = "bold"),
      
      axis.title.y = element_text(size = 25,face = "bold"),
      
      axis.text.x = element_text(size = 25, face = "bold"),
      
      axis.title.x = element_text(size = 25, face = "bold"),
      
      axis.text.y = element_text(size = 25, face = "bold"),
      
      legend.title = element_text(size = 25, face = "bold"),
      
      legend.text = element_text(size = 25, face = "bold"),
      
      plot.caption = element_text(size = 25, face = "bold"))
  
  ggsave(filename = "seculoXX.png", dpi = 300,
         height = 3.5, width = 5)
  
#seculo XXi 
  funXXI <- gcc %>%
    mutate(copaxxi = cut(year,
                      breaks = seq(1998, 2026, by = 4),
                      labels = seq(2002, 2026, by = 4),
                      right  = TRUE)) %>%
    filter(!is.na(copaxxi)) %>%
    group_by(copaxxi) %>%
    summarise(media_sg = mean(sg), .groups = "drop")
  
  ggplot(funXXI, aes(x = copaxxi, y = media_sg)) +
    geom_col(fill = "yellow", width = 0.7) +
    labs(
      title = "Média de saldo de gols do Brasil - Século XXI",
      x     = "Anos da Copa",
      y     = "Média de saldo de gols"
    ) +
    theme_minimal(base_size = 13) + theme_datamundi() + theme(axis.text.x = element_text(angle = 40, hjust = 1)) +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linetype = "dashed", color = "white"),
      panel.grid.minor   = element_blank()
    ) +
    
    theme(
      
      plot.title = element_text(size = 30, face = "bold"),
      
      plot.subtitle = element_text(size = 25, face = "bold"),
      
      axis.title.y = element_text(size = 25,face = "bold"),
      
      axis.text.x = element_text(size = 25, face = "bold"),
      
      axis.title.x = element_text(size = 25, face = "bold"),
      
      axis.text.y = element_text(size = 25, face = "bold"),
      
      legend.title = element_text(size = 25, face = "bold"),
      
      legend.text = element_text(size = 25, face = "bold"),
      
      plot.caption = element_text(size = 25, face = "bold"))
  
  ggsave(filename = "seculoXXI.png", dpi = 300,
         height = 3.5, width = 5)
  
  
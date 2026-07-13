library(gtrendsR)
library(tidyverse)

trends_raw <- gtrends(
  keyword = c("Irã", "Petroleo", "EUA", "Guerra", "Israel"),
  geo     = "BR",
  time    = "2026-01-01 2026-04-20",
  gprop   = "web"
)

df_tempo <- trends_raw$interest_over_time |>   # acessa a tabela de série temporal
  as_tibble() |>                               # converte para o formato tidyverse (mais legível)
  mutate(
    date = as.Date(date),      # garante que a coluna de data seja reconhecida como data
    hits = as.numeric(hits)    # garante que o índice seja numérico (às vezes vem como texto)
  )

glimpse(df_tempo)

df_tempo %>%
  ggplot(aes(x = date, y = hits, color = keyword))+ geom_line() + 
  labs(title = "Interesse dos brasileiros no conflito Irã x EUA", 
       x = "tempo", 
       y = "Índice de interesse(0 a 100)",
       color = "Palavras-chaves")+ theme_minimal() + theme(legend.position = "bottom") 


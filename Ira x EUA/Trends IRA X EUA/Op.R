install.packages("gtrendsR")
install.packages("tidyverse")  
library(gtrendsR)
library(tidyverse)
library(theme.datamundi) 

trends_raw <- gtrends(
  keyword = c("Irã", "Petroleo", "EUA", "Guerra", "Ormuz"),
  geo     = "BR",                               # país: "BR" = Brasil, "US" = EUA, "" = mundo todo
  time    = "2026-02-01 2026-04-20",            # período: "ano-mês-dia ano-mês-dia". Podem escolher o que quiserem.
  gprop   = "web"                               # tipo de busca: "web", "news", "youtube", etc.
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
    y = "índice de interesse(0 a 100)",
    color = "Palavras-chaves")+ theme_minimal() + theme(legend.position = "bottom") 
  
################################PALAVRAS RELACIONADAS##########################################################################################################

df_queries <- trends_raw$related_queries |>
  as_tibble(time    = "2026-02-01 2026-04-20")

df_queries |>
  filter(
    keyword       == "Irã", 
    related_topics == "top",  
  ) |>
  select(value, subject) |> mutate(subject = as.numeric(subject))




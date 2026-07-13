library(gtrendsR)
library(tidyverse)

df_queries <- trends_raw$related_queries |>
  as_tibble(time    = "2026-01-01 2026-04-20")

df_queries |>
  filter(
    keyword       == "Irã", 
    related_topics == "top",  
  ) |>
  select(value, subject) |> mutate(subject = as.numeric(subject))

rela <- df_queries %>%
  mutate(subject = as.numeric(subject))

rela %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = subject, y = reorder(value, +subject))) +
  geom_col(fill = "black") +
  labs(
    title = "Top palavras relacionadas a Irã",
    x = "Volume relativo",
    y = "Palavras-chave") + theme(axis.text.x = element_text(angle = 45, hjust = 1))


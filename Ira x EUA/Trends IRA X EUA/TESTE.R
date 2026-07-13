install.packages("remotes")
remotes::install_github("datamundi-lab/theme.datamundi")
library(gtrendsR)
library(tidyverse) 
library(theme.datamundi) 

rela <- read.csv("trends_queries_relacionadas.csv") %>%
mutate(subject = as.numeric(subject))

rela %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = subject, y = value)) +
  geom_col(fill = "black") +
  labs(
    title = "Top palavras relacionadas a Irã",
    x = "Volume relativo",
    y = "Palavras-chave") + theme(axis.text.x = element_text(angle = 45, hjust = 1))


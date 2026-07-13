library(tidyverse)

dados <- read.csv("2019-files/2019-public-opinion-data.csv", sep = ";")
vintetres <- read.csv("survey2023_v2.csv", sep = ",")
quatorze <- read.csv("cebrap_dados/cebrap-main/2014-files/2014-public-opinion-data.csv" 
, sep = ";")

vinT <- vintetres %>%
  count(Q1) %>%
  rename(total = n)

vinT %>%
  ggplot(aes(x = Q1, y = total)) + geom_bar(stat = "identity", fill = "black") +
  labs(
    title = "Quando assiste as notícias, quão interessado você está quanto às
relações do Brasil com outros países?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  scale_x_discrete(labels = c(
    "1 | Muito interessado" = "Muito interessado",
    "2 | Interessado" = "Interessado",
    "3 | Pouco interessado" = "Pouco interessado",
    "4 | Nada interessado" = "Nada interessado",
    "5 | Não sigo as notícias (espontânea)" = "Não sigo as notícias (espontânea)",
    "6 | Indiferente (espontânea)" = "Indiferente (espontânea)",
    "90 | NS" = "NS",
    "99 | NR" = "NR")) + theme(legend.position = "bottom") 

dezeN <- dados %>%
  count(Q1) %>%
  rename(total = n) %>%
  mutate(Q1 = recode(as.character(Q1),
                         "1" = "Muito interessado",
                         "2" = "Interessado",
                         "3" = "Pouco interessado",
                         "4" = "Nada interessado",
                         "5" = "Não sigo as notícias (espontânea)",
                         "6" = "Indiferente (espontânea)",
                         "7" = "NS",
                         "8" = "NR"))

ggplot(dezeN, aes(x = Q1, y = total)) + geom_bar(stat = "identity", fill = "black") +
  labs(
    title = "Quando assiste às notícias, quão interessado você está quanto às relações do Brasil com outros países?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1))


quat <- quatorze %>%
  count(Q_37) %>%
  rename(total = n) %>%
  mutate(Q_37 = recode(as.character(Q_37),
                     "1" = "Muito",
                     "2" = "Médio",
                     "3" = "Pouco",
                     "4" = "Nada",
                     "5" = "NS",
                     "6" = "NR",
                     "7" = "Não sigo as notícias (espontânea)"))

ggplot(quat, aes(x = Q_37, y = total)) + geom_bar(stat = "identity", fill = "black") +
  labs(
    title = "Quando assiste às notícias, quão interessado você está quanto às relações do Brasil com outros
    países: muito interessado, razoavelmente interessado, pouco interessado ou nada interessado?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1))



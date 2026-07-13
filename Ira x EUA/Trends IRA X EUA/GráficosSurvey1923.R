library(tidyverse)
library(readr)

url_zip <- "https://github.com/las-americas/cebrap/archive/refs/heads/main.zip"

tmp <- tempfile(fileext = ".zip")
download.file(url_zip, destfile = tmp, mode = "wb")

# Descompacta em uma pasta local
unzip(tmp, exdir = "cebrap_dados")

# Veja os arquivos disponíveis
 list.files("cebrap_dados", recursive = TRUE)
dados <- read.csv("cebrap-main/2019-files/2019-public-opinion-data.csv")
getwd()

list.files(path = ".", pattern = "2019-public-opinion-data.csv", 
           recursive = TRUE, full.names = TRUE)
list.files("cebrap_dados", recursive = TRUE, full.names = TRUE)

dados <- read.csv("2019-files/2019-public-opinion-data.csv", sep = ";")
view(dados)

vintetres <- read.csv("survey2023_v2.csv", sep = ",")
View(vintetres)

catorze <- read.csv("cebrap_dados/cebrap-main/2014-files/2014-labeled-data.csv" 
                     , sep = ";")

vin <- vintetres %>%
  count(Q2) %>%
  rename(total = n)

vin2 <- vin %>%
  filter(!is.na(Q2)) %>%
  mutate(
    pct = total / sum(total),
    Q2  = factor(Q2)
  )

  vin2 %>%
  ggplot(aes(x = Q2, y = total)) + geom_bar(stat = "identity", fill = "grey30") + geom_text(aes(label = paste0(round(pct * 100, 2), "%")),
                                                                                            vjust = 1.5, size = 4, color = "white") +
  labs(
    title = "Em geral, quanto o interessam os assuntos internacionais?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  scale_x_discrete(labels = c(
    "1 | Muito interessado" = "Muito interessado",
    "2 | Interessado" = "Interessado",
    "3 | Pouco interessado" = "Pouco interessado",
    "4 | Nada interessado" = "Nada interessado",
    "5 | Não sigo as notícias (espontânea)" = "Não sigo as notícias (espontânea)",
    "6 | Indiferente (espontânea)" = "Indiferente (espontânea)",
    "90 | NS" = "NS")) + theme(legend.position = "bottom") 
  
  
  deze <- dados %>%
  count(T_Q2_2) %>%
  rename(total = n) %>%
  mutate(T_Q2_2 = recode(as.character(T_Q2_2),
                       "1" = "Muito interessado",
                       "2" = "Interessado",
                       "3" = "Pouco interessado",
                       "4" = "Nada interessado",
                       "5" = "NS",
                       "6" = "NR",
                       "7" = "Indiferente (espontânea)"   ))
                       
ggplot(deze, aes(x = T_Q2_2, y = total)) + geom_bar(stat = "identity", fill = "black") +
  labs(
    title = "Em geral, quanto o interessam os assuntos internacionais?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1))


quaR <- catorze %>%
  count(Q_150) %>%
  rename(total = n) %>%
  mutate(Q_150 = recode(as.character(Q_150),
                         "1" = "Muito",
                         "2" = "Médio",
                         "3" = "Pouco",
                         "4" = "Nada",
                         "5" = "NS",
                         "6" = "NR"))

ggplot(quaR, aes(x = Q_150, y = total)) + geom_bar(stat = "identity", fill = "black") +
  labs(
    title = "Em geral, quanto o interessam os assuntos internacionais?",
    x = "Nível de interesse",
    y = "Número de respostas") + theme_bw() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
x''


# ============================================================
# COLETANDO DADOS DO GOOGLE TRENDS NO R
# ============================================================
# O Google Trends mostra o interesse de busca por um termo
# ao longo do tempo. Com o pacote gtrendsR, conseguimos
# acessar esses dados direto no R, sem precisar do site.
# ============================================================


# ------------------------------------------------------------
# PASSO 1: INSTALAR E CARREGAR OS PACOTES
# ------------------------------------------------------------

# Pacotes são conjuntos de funções que outras pessoas criaram
# e disponibilizaram para a comunidade do R.
# Você só precisa instalar uma vez por computador.
# Depois disso, basta carregar com library() toda vez que abrir o R.

# Para instalar, remova o "#" das linhas abaixo e rode uma vez:
# install.packages("gtrendsR")   # coleta dados do Google Trends
# install.packages("tidyverse")  # conjunto de pacotes para manipular e visualizar dados
# Lembrem-se: o pacote só deve ser instalado caso ele ainda não exista no sistema.

library(gtrendsR)   # ativa as funções do Google Trends
library(tidyverse)  # ativa o ggplot2, dplyr, e outros pacotes úteis

# ------------------------------------------------------------
# PASSO 2: FAZER A CONSULTA AO GOOGLE TRENDS
# ------------------------------------------------------------

# A função gtrends() é a principal do pacote.
# Ela funciona como se você fosse ao site do Google Trends
# e pesquisasse os termos manualmente — mas aqui fazemos tudo no R.

# Você pode pesquisar até 5 termos (Keywords) ao mesmo tempo. 
# Além disso, cada Keyword pode ser composta por mais de uma palavra.
# O importante é que tudo esteja entre aspas.
# Troque os termos abaixo pelo que quiser pesquisar!

trends_raw <- gtrends(
  keyword = c("Keyword1", "Keyword2"),  # termos de busca (até 5, podem escolher os que preferirem - lembrem-se de substituir "Keyword1" e 2)
  geo     = "BR",                               # país: "BR" = Brasil, "US" = EUA, "" = mundo todo
  time    = "2025-01-01 2026-04-17",            # período: "ano-mês-dia ano-mês-dia". Podem escolher o que quiserem.
  gprop   = "web"                               # tipo de busca: "web", "news", "youtube", etc.
)

# O resultado é salvo no objeto "trends_raw".
# Esse objeto é uma lista — ou seja, ele guarda vários
# data frames (tabelas) de uma vez. Cada um contém
# um tipo diferente de informação.

# Para ver o nome de cada tabela dentro da lista:
names(trends_raw)


# ------------------------------------------------------------
# PASSO 3: EXTRAIR E ORGANIZAR A SÉRIE TEMPORAL
# ------------------------------------------------------------

# A tabela "interest_over_time" contém o índice de interesse
# ao longo do tempo — essa é a mais usada.

# O índice vai de 0 a 100. O valor 100 representa o momento
# de maior interesse no período. Os outros valores são
# proporcionais a esse pico. Atenção: não é um volume absoluto!

df_tempo <- trends_raw$interest_over_time |>   # acessa a tabela de série temporal
  as_tibble() |>                               # converte para o formato tidyverse (mais legível)
  mutate(
    date = as.Date(date),      # garante que a coluna de data seja reconhecida como data
    hits = as.numeric(hits)    # garante que o índice seja numérico (às vezes vem como texto)
  )

# Vamos dar uma olhada nas primeiras linhas para entender a estrutura:
glimpse(df_tempo)

# ------------------------------------------------------------
# PASSO 4: CRIAR O GRÁFICO DE LINHA (SÉRIE TEMPORAL)
# ------------------------------------------------------------

# Usamos o ggplot2 para criar o gráfico.
# A lógica do ggplot2 é em camadas:
#   1. ggplot()     → define os dados e os eixos
#   2. geom_*()     → define o tipo de gráfico (linha, barra, ponto...)
#   3. labs()       → adiciona títulos e rótulos
#   4. theme_*()    → controla a aparência geral

# ------------------------------------------------------------
# PASSO 5: INTERESSE POR ESTADO (dentro do Brasil)
# ------------------------------------------------------------

# A tabela "interest_by_region" mostra o índice por estado.
# Útil para ver diferenças regionais no interesse pelos termos.

df_regiao <- trends_raw$interest_by_region |>
  as_tibble() |>
  mutate(hits = as.numeric(hits)) |>  # converte para número
  filter(!is.na(hits))                # remove linhas sem dado (NA = "não disponível")
# ------------------------------------------------------------
# PASSO 6: BUSCAS RELACIONADAS
# ------------------------------------------------------------

# A tabela "related_queries" mostra o que as pessoas também
# buscam quando pesquisam o seu termo. Ótimo para entender contexto.

# Há dois tipos:
#   "top"    → termos mais buscados junto com o seu
#   "rising" → termos que cresceram mais recentemente

df_queries <- trends_raw$related_queries |>
  as_tibble()

# Ver as buscas "top" relacionadas a um dos termos:
df_queries |>
  filter(
    keyword         == "Keyword1", # escolha o termo que quiser analisar
    related_topics == "top"     # troque por "rising" para ver os em alta
  ) |>
  select(value, subject) |>  # mantém só as colunas de interesse
  print(n = 20)              # mostra até 20 linhas


# ------------------------------------------------------------
# PASSO 7: REFERÊNCIA — OPÇÕES DE PERÍODO (argumento `time`)
# ------------------------------------------------------------

# Você pode usar intervalos pré-definidos ou datas customizadas:
#
#   "now 1-H"               → última hora
#   "now 4-H"               → últimas 4 horas
#   "now 1-d"               → último dia
#   "now 7-d"               → últimos 7 dias
#   "today 1-m"             → último mês
#   "today 3-m"             → últimos 3 meses
#   "today 12-m"            → último ano
#   "today+5-y"             → últimos 5 anos
#   "all"                   → desde 2004 (início do Google Trends)
#   "2015-01-01 2020-12-31" → qualquer intervalo customizado

# ------------------------------------------------------------
# PASSO 9: SALVAR OS DADOS EM ARQUIVOS CSV
# ------------------------------------------------------------

# CSV é um formato de tabela simples que abre no Excel,
# Google Sheets ou qualquer outro programa.
# Os arquivos serão salvos na pasta de trabalho atual do R.
# Para saber qual é essa pasta, rode: getwd()



# Pronto! Agora você pode abrir esses arquivos ou continuar
# trabalhando com os objetos diretamente no R.

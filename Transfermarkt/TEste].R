
# =============================================================================
# VALOR DE MERCADO DAS SELEÇÕES - COPA DO MUNDO 2022
# Fonte: Transfermarkt via worldfootballR
# CORREÇÃO: seleções nacionais usam /nationalmannschaft/ não /verein/
# =============================================================================

library(worldfootballR)
library(dplyr)

# --- ESTRATÉGIA CORRIGIDA ----------------------------------------------------
# tm_squad_stats() só funciona com CLUBES (/verein/).
# Para SELEÇÕES NACIONAIS usamos:
#   1. tm_team_player_urls()  → obtém URLs dos jogadores da seleção
#   2. tm_player_market_values() → valor de mercado por jogador
#
# URLs corretas de seleções no Transfermarkt:
#   https://www.transfermarkt.com/{nome}/startseite/nationalmannschaft/{id}
#
# Para Copa 2022 especificamente, usamos a URL do torneio WM22 para
# pegar os elencos via tm_league_team_urls() com o league_url da competição.
# =============================================================================

# --- OPÇÃO A: Via URL do torneio Copa 2022 no Transfermarkt ------------------
# Esta é a abordagem mais direta e confiável

# worldfootballR tem dados pré-carregados do FBref — sem scraping, sem bloqueio
valores_2022 <- load_fb_big5_advanced_season_stats(
  season_end_year = 2022,
  stat_type = "standard",
  team_or_player = "player"
)
cat("Linhas 2022:", nrow(valores_2022), "\n")
names(valores_2022)

# --- Baixar valor de mercado de cada seleção com pausa -----------------------

lista_valores <- list()

for (i in seq_along(selecoes_urls)) {
  url_selecao <- selecoes_urls[i]
  nome <- basename(url_selecao)  # nome aproximado da URL
  
  cat(sprintf("[%d/%d] Baixando: %s\n", i, length(selecoes_urls), nome))
  
  tryCatch({
    jogadores <- tm_team_player_urls(team_url = url_selecao)
    Sys.sleep(3)
    
    if (length(jogadores) > 0) {
      valores <- tm_player_market_values(
        start_year = 2022,
        league_url = url_selecao
      )
      valores$team_url <- url_selecao
      lista_valores[[url_selecao]] <- valores
    }
  }, error = function(e) {
    cat("  ERRO:", e$message, "\n")
  })
  
  Sys.sleep(5)
}

cat("Seleções coletadas:", length(lista_jogadores), "\n")
print(names(lista_jogadores))

# 2. Checar as colunas disponíveis
todos_jogadores <- bind_rows(lista_jogadores)
cat("\nDimensões:", dim(todos_jogadores), "\n")
print(names(todos_jogadores))

print(selecoes_urls)



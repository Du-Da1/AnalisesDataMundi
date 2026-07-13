# =============================================================================
# Copa do Mundo: Valor de Mercado vs Desempenho (2014–2026)
# =============================================================================
# ATENÇÃO antes de rodar:
#   1. 2026 ainda não tem campeão — o script trata isso automaticamente
#   2. O slug da Copa 2026 usa a mesma página da 2022 com saison_id=2025
# =============================================================================

library(httr)
library(rvest)
library(dplyr)
library(stringr)
library(tibble)
library(ggplot2)
library(ggrepel)
library(scales)

# =============================================================================
# CONFIGURAÇÕES GLOBAIS
# =============================================================================

# Headers para simular browser — usando .de para evitar bloqueio
tm_headers <- c(
  "User-Agent"      = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36",
  "Accept-Language" = "pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7",
  "Accept"          = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
  "Referer"         = "https://www.transfermarkt.de/"
)

# URLs das páginas de participantes — domínio .de, código FIWC com saison_id
copa_urls <- c(
  `2014` = "https://www.transfermarkt.de/weltmeisterschaft-2014/teilnehmer/pokalwettbewerb/FIWC/saison_id/2013",
  `2018` = "https://www.transfermarkt.de/weltmeisterschaft-2018/teilnehmer/pokalwettbewerb/FIWC/saison_id/2017",
  `2022` = "https://www.transfermarkt.de/weltmeisterschaft-2022/teilnehmer/pokalwettbewerb/FIWC/saison_id/2021",
  `2026` = "https://www.transfermarkt.de/weltmeisterschaft-2022/teilnehmer/pokalwettbewerb/FIWC/saison_id/2025"
)

# Saison ID = temporada de referência do elenco (ano anterior à Copa)
saison_mapping <- c(
  `2014` = "2013",
  `2018` = "2017",
  `2022` = "2021",
  `2026` = "2025"
)

# Campeões de cada edição
# ⚠️ Os nomes devem bater exatamente com o campo `nome` retornado pelo Transfermarkt
campeoes <- c(
  `2014` = "Germany",
  `2018` = "France",
  `2022` = "Argentina",
  `2026` = NA_character_   # ainda não aconteceu
)

# =============================================================================
# FUNÇÕES AUXILIARES
# =============================================================================

# Requisição HTTP com retry automático e respeito a rate limiting
safe_get <- function(url, max_retries = 3, pause = 2.5) {
  for (attempt in seq_len(max_retries)) {
    tryCatch({
      resp <- GET(url, add_headers(.headers = tm_headers), timeout(30))
      
      if (status_code(resp) == 429) {
        message("  [Rate limit] Aguardando antes de tentar novamente...")
        Sys.sleep(pause * 2)
        next
      }
      if (status_code(resp) != 200) {
        if (attempt < max_retries) {
          Sys.sleep(pause)
          next
        }
        return(NULL)
      }
      return(resp)
      
    }, error = function(e) {
      if (attempt < max_retries) Sys.sleep(pause)
      return(NULL)
    })
  }
  return(NULL)
}

# Converte strings de valor no formato alemão para numérico em EUR
# Exemplos: "35,00 Mio. €" → 35000000 | "1,20 Mrd. €" → 1200000000
parse_valor_tm <- function(txt) {
  if (is.na(txt) || !nchar(trimws(txt))) return(NA_real_)
  txt <- trimws(txt)
  
  # Formato alemão: ponto = milhar, vírgula = decimal
  txt <- str_replace_all(txt, "\\.(\\d{3})", "\\1")  # remove ponto de milhar
  txt <- str_replace_all(txt, ",", ".")               # vírgula → ponto decimal
  
  if (str_detect(txt, regex("Mrd\\.", ignore_case = TRUE))) {
    val <- str_extract(txt, "[\\d.]+") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e9)
  }
  if (str_detect(txt, regex("Mio\\.", ignore_case = TRUE))) {
    val <- str_extract(txt, "[\\d.]+") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e6)
  }
  if (str_detect(txt, regex("bn|b€", ignore_case = TRUE))) {
    val <- str_extract(txt, "[\\d.]+") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e9)
  }
  
  # Fallback: só aceita se contiver € ou for puramente numérico
  if (!str_detect(txt, "€|\\d")) return(NA_real_)
  val <- str_remove_all(txt, "[^\\d.]") %>% as.numeric()
  if (is.na(val)) NA_real_ else val
}

# =============================================================================
# SCRAPING: LISTA DE SELEÇÕES
# =============================================================================

scrape_selecoes_copa <- function(ano) {
  url <- copa_urls[as.character(ano)]
  if (is.na(url)) stop("Ano ", ano, " não configurado em copa_urls")
  
  message(">>> Buscando seleções da Copa ", ano)
  
  resp <- safe_get(url, max_retries = 3)
  if (is.null(resp)) stop("Falha ao acessar a página de participantes da Copa ", ano)
  
  pagina <- read_html(content(resp, as = "text", encoding = "UTF-8"))
  linhas <- pagina %>% html_elements("table.items tbody tr")
  
  if (length(linhas) == 0) {
    warning("Nenhuma linha encontrada na tabela para Copa ", ano)
    return(NULL)
  }
  
  resultado <- tibble()
  
  for (linha in linhas) {
    link <- linha %>%
      html_elements("td.hauptlink a") %>%
      html_attr("href") %>%
      first()
    
    if (is.na(link)) next
    
    slug  <- str_extract(link, "^/[^/]+") %>% str_remove("^/")
    tm_id <- str_extract(link, "(?<=/verein/)\\d+") %>% as.integer()
    
    # Fallback para tm_id
    if (is.na(tm_id)) {
      tm_id <- linha %>%
        html_elements("a[href*='/verein/']") %>%
        html_attr("href") %>%
        first() %>%
        str_extract("(?<=/verein/)\\d+") %>%
        as.integer()
    }
    
    if (is.na(tm_id)) next
    
    nome <- linha %>%
      html_elements("td.hauptlink a") %>%
      html_text(trim = TRUE) %>%
      first()
    
    if (is.na(nome) || nome == "") {
      nome <- str_replace_all(slug, "-", " ") %>% str_to_title()
    }
    
    resultado <- resultado %>%
      bind_rows(tibble(slug = slug, tm_id = tm_id, nome = nome, ano = ano))
  }
  
  if (nrow(resultado) == 0) {
    warning("Nenhum time extraído para Copa ", ano)
    return(NULL)
  }
  
  resultado <- resultado %>% distinct(tm_id, .keep_all = TRUE)
  message("  ✓ Encontrados ", nrow(resultado), " times")
  resultado
}

# =============================================================================
# SCRAPING: VALOR DE MERCADO DO ELENCO
# =============================================================================

scrape_valor_selecao <- function(slug, tm_id, ano) {
  saison <- saison_mapping[as.character(ano)]
  
  # Domínio .de — mesmo padrão confirmado via teste manual
  url <- sprintf(
    "https://www.transfermarkt.de/%s/kader/verein/%d/saison_id/%s/plus/1",
    slug, tm_id, saison
  )
  
  resp <- safe_get(url, max_retries = 2, pause = 2.5)
  if (is.null(resp)) return(NA_real_)
  
  pagina <- read_html(content(resp, as = "text", encoding = "UTF-8"))
  tabela <- pagina %>% html_element("table.items")
  if (is.na(tabela)) return(NA_real_)
  
  # Estratégia 1: valor total no tfoot (Marktwertsumme)
  valores <- tryCatch({
    tfoot_text <- tabela %>%
      html_elements("tfoot tr") %>%
      html_text(collapse = " ")
    
    valor_match <- str_extract(tfoot_text, "[\\d.,]+\\s*(?:Mio\\.|Mrd\\.|€|m€|M|bn)")
    
    if (!is.na(valor_match) && valor_match != "") {
      parse_valor_tm(valor_match)
    } else {
      NA_real_
    }
  }, error = function(e) NA_real_)
  
  # Estratégia 2: soma individual filtrando só células com valor monetário
  # Filtra por "Mio." / "Mrd." / "€" para ignorar nomes e posições
  if (is.na(valores) || valores == 0) {
    valores <- tryCatch({
      todas_valores <- tabela %>%
        html_elements("tbody tr") %>%
        lapply(function(tr) {
          colunas <- tr %>% html_elements("td")
          if (length(colunas) > 0) {
            texto <- colunas[length(colunas)] %>% html_text(trim = TRUE)
            if (str_detect(texto, "Mio\\.|Mrd\\.|€")) {
              parse_valor_tm(texto)
            } else {
              NA_real_
            }
          } else {
            NA_real_
          }
        }) %>%
        unlist()
      
      soma <- sum(todas_valores, na.rm = TRUE)
      if (soma == 0) NA_real_ else soma
    }, error = function(e) NA_real_)
  }
  
  if (is.na(valores) || valores == 0) return(NA_real_)
  
  message("    ✓ €", format(round(valores / 1e6, 1), big.mark = ".", decimal.mark = ","), "M")
  valores
}

# =============================================================================
# ORQUESTRADOR PRINCIPAL COM CACHE
# =============================================================================

coletar_tudo <- function(anos = c(2014, 2018, 2022, 2026),
                         pausa = 2.5,
                         cache = "tm_worldcup_cache.csv") {
  
  # Carrega cache se existir
  if (!is.null(cache) && file.exists(cache)) {
    message("\n✓ Carregando cache: ", cache)
    dados <- read.csv(cache, stringsAsFactors = FALSE, encoding = "UTF-8")
    message("  ", nrow(dados), " registros carregados")
    return(dados)
  }
  
  resultado <- lapply(anos, function(ano) {
    message("\n", paste(rep("=", 60), collapse = ""))
    message("              COPA DO MUNDO ", ano,
            if (is.na(campeoes[as.character(ano)])) " (pré-torneio)" else "")
    message(paste(rep("=", 60), collapse = ""))
    
    selecoes <- tryCatch(
      scrape_selecoes_copa(ano),
      error = function(e) { message("✗ Erro ao buscar seleções: ", e$message); NULL }
    )
    
    if (is.null(selecoes) || nrow(selecoes) == 0) return(NULL)
    Sys.sleep(pausa)
    
    message("\nColetando valores dos elencos...")
    selecoes$valor_eur <- NA_real_
    
    for (i in seq_len(nrow(selecoes))) {
      cat(sprintf("[%2d/%2d] %-25s", i, nrow(selecoes), selecoes$nome[i]))
      selecoes$valor_eur[i] <- tryCatch(
        scrape_valor_selecao(selecoes$slug[i], selecoes$tm_id[i], ano),
        error = function(e) NA_real_
      )
      Sys.sleep(pausa)
    }
    
    selecoes
  })
  
  dados <- bind_rows(resultado) %>%
    filter(!is.na(valor_eur) & valor_eur > 0)
  
  if (nrow(dados) == 0) stop("\n✗ Nenhum dado coletado!")
  
  dados <- dados %>%
    mutate(
      valor_mi_eur = round(valor_eur / 1e6, 1),
      campeao      = campeoes[as.character(ano)],
      eh_campeao   = !is.na(campeao) & nome == campeao
    ) %>%
    select(ano, slug, tm_id, nome, valor_eur, valor_mi_eur, campeao, eh_campeao)
  
  if (!is.null(cache)) {
    write.csv(dados, cache, row.names = FALSE, fileEncoding = "UTF-8")
    message("\n✓ Cache salvo: ", cache)
  }
  
  message("\n✓ COLETA CONCLUÍDA!")
  dados
}

# =============================================================================
# EXECUÇÃO
# =============================================================================

message("\n🏁 Iniciando coleta de dados...\n")
dados <- coletar_tudo(anos = c(2014, 2018, 2022, 2026), pausa = 2.5)

# Ranking por valor dentro de cada Copa
dados <- dados %>%
  group_by(ano) %>%
  mutate(rank_valor = rank(-valor_mi_eur, ties.method = "min")) %>%
  ungroup()

# =============================================================================
# ANÁLISE: RANK DO CAMPEÃO
# =============================================================================

cat("\n", paste(rep("=", 70), collapse = ""), "\n")
cat("📊 RANK DO CAMPEÃO\n")
cat(paste(rep("=", 70), collapse = ""), "\n\n")

stats_campeoes <- dados %>%
  filter(eh_campeao) %>%
  select(ano, nome, valor_mi_eur, rank_valor)

print(stats_campeoes)

# =============================================================================
# VISUALIZAÇÃO
# =============================================================================

tem_2026 <- "2026" %in% unique(as.character(dados$ano))
titulo <- ifelse(
  tem_2026,
  "Valor de Mercado vs Desempenho na Copa do Mundo (2026: pré-torneio)",
  "Valor de Mercado vs Desempenho na Copa do Mundo"
)

grafico <- dados %>%
  mutate(
    destaque = case_when(
      eh_campeao      ~ "Campeão",
      rank_valor == 1 ~ "Mais valioso",
      TRUE            ~ "Demais"
    ),
    label = if_else(
      destaque != "Demais",
      paste0(nome, "\n€", valor_mi_eur, "M"),
      NA_character_
    )
  ) %>%
  ggplot(aes(x = rank_valor, y = valor_mi_eur)) +
  geom_point(aes(color = destaque, size = destaque), alpha = 0.75) +
  geom_text_repel(
    aes(label = label),
    size         = 3,
    box.padding  = 0.5,
    max.overlaps = 20,
    seed         = 42,
    fontface     = "bold",
    na.rm        = TRUE
  ) +
  scale_color_manual(
    values = c(
      "Campeão"      = "#e74c3c",
      "Mais valioso" = "#2980b9",
      "Demais"       = "grey60"
    )
  ) +
  scale_size_manual(
    values = c(
      "Campeão"      = 6,
      "Mais valioso" = 5,
      "Demais"       = 2.5
    )
  ) +
  scale_y_continuous(labels = label_dollar(prefix = "€", suffix = "M")) +
  facet_wrap(~ano, ncol = 1, scales = "free_x") +
  theme_bw() +
  theme(
    legend.position = "top",
    strip.text      = element_text(face = "bold")
  ) +
  labs(
    title = titulo,
    x     = "Ranking por valor de mercado",
    y     = "Valor total do elenco (€M)",
    color = NULL,
    size  = NULL
  )

print(grafico)
ggsave("worldcup_valor_desempenho.png", grafico, width = 12, height = 14, dpi = 300)
message("\n✓ Gráfico salvo: worldcup_valor_desempenho.png")
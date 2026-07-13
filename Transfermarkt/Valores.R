# =============================================================================
# Copa do Mundo: Valor de Mercado vs Desempenho (2014–2022)
# VERSÃO CORRIGIDA: Parser de valores melhorado
# =============================================================================
install.packages("ggrepel")
install.packages("scales")
install.packages("tibble")

# URLs CORRIGIDAS
copa_urls <- c(
  `2014` = "https://www.transfermarkt.com/weltmeisterschaft-2014/teilnehmer/pokalwettbewerb/WM14",
  `2018` = "https://www.transfermarkt.com/weltmeisterschaft-2018/teilnehmer/pokalwettbewerb/WM18",
  `2022` = "https://www.transfermarkt.com/weltmeisterschaft-2022/teilnehmer/pokalwettbewerb/WM22"
)

# Saison ID CORRETO (ano anterior à Copa)
saison_mapping <- c(`2014` = "2013", `2018` = "2017", `2022` = "2021")

safe_get <- function(url, max_retries = 3, pause = 2.5) {
  for (attempt in seq_len(max_retries)) {
    tryCatch({
      resp <- GET(url, add_headers(.headers = tm_headers), timeout(30))
      if (status_code(resp) == 429) {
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

parse_valor_tm <- function(txt) {
  if (is.na(txt) || !nchar(trimws(txt))) return(NA_real_)
  txt <- trimws(txt)
  
  if (str_detect(txt, regex("bn|b€", ignore_case = TRUE))) {
    val <- str_extract(txt, "[\\d.,]+") %>% str_replace_all(",", ".") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e9)
  }
  if (str_detect(txt, "Mrd\\.")) {
    val <- str_extract(txt, "[\\d.,]+") %>% str_replace_all(",", ".") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e9)
  }
  if (str_detect(txt, regex("m€|m$|Mio\\.", ignore_case = TRUE))) {
    val <- str_extract(txt, "[\\d.,]+") %>% str_replace_all(",", ".") %>% as.numeric()
    return(if (is.na(val)) NA_real_ else val * 1e6)
  }
  
  val <- str_remove_all(txt, "[^\\d.,]") %>% str_replace_all(",", ".") %>% as.numeric()
  if (is.na(val)) NA_real_ else val
}

scrape_selecoes_copa <- function(ano) {
  url <- copa_urls[as.character(ano)]
  if (is.na(url)) stop("Ano ", ano, " não configurado")
  
  message(">>> Buscando seleções da Copa ", ano)
  
  resp <- safe_get(url, max_retries = 3)
  if (is.null(resp)) stop("Falha ao acessar página")
  
  pagina <- read_html(content(resp, as = "text", encoding = "UTF-8"))
  
  linhas <- pagina %>% html_elements("table.items tbody tr")
  
  if (length(linhas) == 0) {
    warning("Nenhuma linha encontrada")
    return(NULL)
  }
  
  resultado <- tibble()
  
  for (linha in linhas) {
    link <- linha %>%
      html_elements("td.hauptlink a") %>%
      html_attr("href") %>%
      first()
    
    if (is.na(link)) next
    
    slug <- str_extract(link, "^/[^/]+") %>% str_remove("^/")
    tm_id <- str_extract(link, "(?<=/verein/)\\d+") %>% as.integer()
    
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
    warning("Nenhum time extraído")
    return(NULL)
  }
  
  resultado <- resultado %>% distinct(tm_id, .keep_all = TRUE)
  message("  ✓ Encontrados ", nrow(resultado), " times")
  resultado
}

# =====================================================================
# FUNÇÃO CORRIGIDA PARA EXTRAIR VALORES
# =====================================================================
scrape_valor_selecao <- function(slug, tm_id, ano) {
  saison <- saison_mapping[as.character(ano)]
  
  url <- sprintf(
    "https://www.transfermarkt.com/%s/kader/verein/%d/saison_id/%s/plus/1",
    slug, tm_id, saison
  )
  
  resp <- safe_get(url, max_retries = 2, pause = 2.5)
  if (is.null(resp)) return(NA_real_)
  
  pagina <- read_html(content(resp, as = "text", encoding = "UTF-8"))
  tabela <- pagina %>% html_element("table.items")
  
  if (is.na(tabela)) return(NA_real_)
  
  # ESTRATÉGIA 1: Procura o texto "Marktwertsumme" (soma do valor de mercado) em tfoot
  # Este é o valor total oficial do elenco
  valores <- tryCatch({
    tfoot_text <- tabela %>%
      html_elements("tfoot tr") %>%
      html_text(collapse = " ")
    
    # Procura por padrão numérico seguido de unidade
    valor_match <- str_extract(tfoot_text, "[\\d.,]+\\s*(?:Mio\\.|€|m€|M)")
    
    if (!is.na(valor_match) && valor_match != "") {
      parse_valor_tm(valor_match)
    } else {
      NA_real_
    }
  }, error = function(e) NA_real_)
  
  # ESTRATÉGIA 2: Se não funcionou, soma todos os valores individuais dos jogadores
  if (is.na(valores) || valores == 0) {
    valores <- tryCatch({
      # Pega TODAS as células com valores (não só a coluna principal)
      todas_valores <- tabela %>%
        html_elements("tbody tr") %>%
        lapply(function(tr) {
          # Pega a última coluna de cada linha (geralmente é a coluna de valor)
          colunas <- tr %>% html_elements("td")
          if (length(colunas) > 0) {
            ultima_col <- colunas[length(colunas)] %>%
              html_text(trim = TRUE)
            parse_valor_tm(ultima_col)
          } else {
            NA_real_
          }
        }) %>%
        unlist()
      
      sum(todas_valores, na.rm = TRUE)
    }, error = function(e) NA_real_)
  }
  
  if (is.na(valores) || valores == 0) return(NA_real_)
  
  message("    ✓ €", format(round(valores / 1e6, 1), big.mark = ".", decimal.mark = ","), "M")
  valores
}

coletar_tudo <- function(anos = c(2014, 2018, 2022), pausa = 2.5, cache = "tm_worldcup_cache.csv") {
  
  if (!is.null(cache) && file.exists(cache)) {
    message("\n✓ Carregando cache: ", cache)
    dados <- read.csv(cache, stringsAsFactors = FALSE, encoding = "UTF-8")
    message("  ", nrow(dados), " registros carregados")
    return(dados)
  }
  
  resultado <- lapply(anos, function(ano) {
    message("\n", paste(rep("=", 60), collapse = ""))
    message("              COPA DO MUNDO ", ano)
    message(paste(rep("=", 60), collapse = ""))
    
    selecoes <- tryCatch(
      scrape_selecoes_copa(ano),
      error = function(e) { message("✗ Erro: ", e$message); NULL }
    )
    
    if (is.null(selecoes) || nrow(selecoes) == 0) return(NULL)
    Sys.sleep(pausa)
    
    message("\nColetando valores dos elencos...")
    selecoes$valor_eur <- NA_real_
    
    for (i in seq_len(nrow(selecoes))) {
      cat(sprintf("[%2d/%2d] %-20s ", i, nrow(selecoes), selecoes$nome[i]))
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
      eh_campeao   = nome == campeao
    ) %>%
    select(ano, slug, tm_id, nome, valor_eur, valor_mi_eur, campeao, eh_campeao)
  
  if (!is.null(cache)) {
    write.csv(dados, cache, row.names = FALSE, fileEncoding = "UTF-8")
    message("\n✓ Cache salvo: ", cache)
  }
  
  message("\n✓ COLETA CONCLUÍDA!")
  dados
}

# Executar
message("\n🏁 Iniciando coleta de dados...\n")
dados <- coletar_tudo(anos = c(2014, 2018, 2022), pausa = 2.5)

# Análise
dados <- dados %>%
  group_by(ano) %>%
  mutate(rank_valor = rank(-valor_mi_eur, ties.method = "min")) %>%
  ungroup()

cat("\n", paste(rep("=", 70), collapse = ""), "\n")
cat("📊 RANK DO CAMPEÃO\n")
cat(paste(rep("=", 70), collapse = ""), "\n\n")

stats_campeoes <- dados %>%
  filter(eh_campeao) %>%
  select(ano, nome, valor_mi_eur, rank_valor)

print(stats_campeoes)

# Gráfico
grafico <- dados %>%
  mutate(
    destaque = case_when(
      eh_campeao ~ "Campeão",
      rank_valor == 1 ~ "Mais valioso",
      TRUE ~ "Demais"
    )
  ) %>%
  ggplot(aes(x = rank_valor, y = valor_mi_eur)) +
  geom_point(aes(color = destaque, size = destaque), alpha = 0.75) +
  geom_text_repel(
    data = . %>% filter(destaque != "Demais"),
    aes(label = paste0(nome, "\n€", valor_mi_eur, "M")),
    size = 3, box.padding = 0.5, max.overlaps = 20, seed = 42, fontface = "bold"
  ) +
  scale_color_manual(values = c("Campeão" = "#e74c3c", "Mais valioso" = "#2980b9", "Demais" = "grey60")) +
  scale_size_manual(values = c("Campeão" = 6, "Mais valioso" = 5, "Demais" = 2.5)) +
  scale_y_continuous(labels = label_dollar(prefix = "€", suffix = "M")) +
  facet_wrap(~ano, ncol = 1, scales = "free_x") +
  theme_bw() +
  theme(legend.position = "top", strip.text = element_text(face = "bold")) +
  labs(
    x = "Ranking por valor",
    y = "Valor total (€M)",
    title = "Valor de Mercado vs Desempenho na Copa do Mundo"
  )

print(grafico)
ggsave("worldcup_valor_desempenho.png", grafico, width = 12, height = 10, dpi = 300)
message("\n✓ Gráfico salvo!")
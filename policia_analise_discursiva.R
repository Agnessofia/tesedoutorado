############################################################
# OPERAÇÃO LOTUS — SCRIPT FINAL PARA TESE
# Objetivo: analisar falas de Speaker 1 e Speaker 2
# Metodologia: estatísticas do corpus, frequência, colocações, KWIC e trechos ampliados
############################################################

# ==========================================================
# 0) PACOTES
# ==========================================================

library(readtext)
library(stringr)
library(dplyr)
library(tibble)
library(readr)
library(purrr)
library(quanteda)
library(quanteda.textstats)
library(tidytext)
library(ggplot2)
library(tm)

set.seed(123)

dir.create("resultados", showWarnings = FALSE)
dir.create("objetos_r", showWarnings = FALSE)

# ==========================================================
# 1) STOPWORDS E FILTROS
# ==========================================================

sw_tm_pt <- tm::stopwords("pt")

oralidade_pt <- c(
  "aí", "ai", "daí", "dai", "tipo", "né", "ne", "tá", "ta", "tô", "to",
  "assim", "então", "entao", "sabe", "olha", "bom", "enfim",
  "cara", "gente", "pra", "pro", "lá", "la", "aqui", "ali", "agora",
  "vez", "vezes", "coisa", "coisas", "cê", "você", "vocês",
  "senhores", "senhoras", "amigos", "família"
)

verbos_gerais <- c(
  "ser", "estar", "ter", "haver", "ir", "vir", "dar", "fazer",
  "poder", "dizer", "ver", "ficar", "vai", "vou"
)

stop_remove <- unique(c(sw_tm_pt, oralidade_pt, verbos_gerais))

stop_visual <- c("não", "é", "vai", "está", "você", "vocês")

filtro_extra <- c(
  "não", "vai", "está", "ser", "ter", "porque",
  "coisa", "coisas", "cada", "vez", "vezes", "já", "ali",
  "vamos", "pessoa", "pessoas", "acho", "gente", "questão",
  "então", "agora", "aí", "boa", "noite", "senhores", "senhoras",
  "stephanie", "cavalcante"
)

expressoes_fixas <- c(
  "operação lotus",
  "operação escudo",
  "segurança pública",
  "são paulo",
  "polícia civil",
  "polícia militar",
  "crime organizado",
  "tribunal do crime",
  "primeiro comando",
  "facção criminosa",
  "direitos humanos",
  "ministério público",
  "baixada santista"
)

coll_excluir <- c(
  "segurança_pública", "segurança pública",
  "polícia_civil", "polícia civil",
  "polícia_militar", "polícia militar",
  "são_paulo", "são paulo",
  "sao_paulo", "sao paulo",
  "operação_lotus", "operação lotus",
  "operação_escudo", "operação escudo",
  "baixada_santista", "baixada santista"
)

# ==========================================================
# 2) FUNÇÕES GERAIS
# ==========================================================

compactar_expressoes <- function(texto, expressoes) {
  for (expr in expressoes) {
    texto <- str_replace_all(
      texto,
      regex(expr, ignore_case = TRUE),
      str_replace_all(str_to_lower(expr), " ", "_")
    )
  }
  texto
}

normalizar_entidades <- function(x) {
  x %>%
    str_replace_all(regex("\\bSão\\s+Paulo\\b", ignore_case = TRUE), "sao_paulo") %>%
    str_replace_all(regex("\\bSegurança\\s+Pública\\b", ignore_case = TRUE), "seguranca_publica") %>%
    str_replace_all(regex("\\bPolícia\\s+Civil\\b", ignore_case = TRUE), "policia_civil") %>%
    str_replace_all(regex("\\bPolícia\\s+Militar\\b", ignore_case = TRUE), "policia_militar") %>%
    str_replace_all(regex("\\bCrime\\s+Organizado\\b", ignore_case = TRUE), "crime_organizado") %>%
    str_replace_all(regex("\\bOperação\\s+Escudo\\b", ignore_case = TRUE), "operacao_escudo") %>%
    str_replace_all(regex("\\bOperação\\s+Lotus\\b", ignore_case = TRUE), "operacao_lotus")
}

fazer_dfm <- function(textos, remove_stopwords = FALSE) {
  textos <- normalizar_entidades(textos)
  corp <- corpus(textos)
  toks <- tokens(
    corp,
    remove_punct = TRUE,
    remove_numbers = TRUE
  ) %>%
    tokens_tolower()
  if (remove_stopwords) {
    toks <- tokens_remove(toks, pattern = stop_remove, valuetype = "fixed")
  }
  dfm(toks)
}

# ==========================================================
# 3) LEITURA DO DOCX E SEPARAÇÃO DOS SPEAKERS
# ==========================================================
ler_operacao_lotus <- function(
    path_docx,
    speakers_alvo = c("SPK_1", "SPK_2")
) {
  
  tx <- readtext::readtext(path_docx)$text
  
  # Separa os blocos quando aparece um novo SPK
  blocos <- stringr::str_split(
    tx,
    "(?=SPK_[1-5])"
  )[[1]]
  
  tibble::tibble(bloco = blocos) %>%
    dplyr::mutate(
      speaker = stringr::str_extract(
        bloco, "^SPK_[1-5]"
      ),
      tempo = NA_character_,
      texto = stringr::str_remove(
        bloco, "^SPK_[1-5]"
      ),
      texto = stringr::str_squish(texto)
    ) %>%
    dplyr::filter(
      !is.na(speaker),
      speaker %in% speakers_alvo,
      texto != "",
      stringr::str_count(texto, "\\w+") >= 5
    ) %>%
    dplyr::mutate(
      video = "operacao_lotus",
      corpus = "lotus_speakers_1_2"
    ) %>%
    dplyr::select(
      corpus, video, tempo, speaker, texto
    )
}

# ==========================================================
# 4) ESTATÍSTICAS DO CORPUS
# ==========================================================

montar_estatisticas_lotus <- function(base_textos) {
  dfm_base <- fazer_dfm(base_textos$texto, remove_stopwords = FALSE)
  docvars(dfm_base, "speaker") <- base_textos$speaker
  
  dfm_speaker <- dfm_group(dfm_base, groups = docvars(dfm_base, "speaker"))
  
  por_speaker <- tibble(
    speaker = docnames(dfm_speaker),
    tokens = ntoken(dfm_speaker),
    types = rowSums(dfm_speaker > 0),
    TTR = round(types / tokens, 3)
  )
  
  dfm_total <- fazer_dfm(
    paste(base_textos$texto, collapse = " "),
    remove_stopwords = FALSE
  )
  
  total <- tibble(
    corpus = "operacao_lotus_speakers_1_2",
    tokens = sum(ntoken(dfm_total)),
    types = nfeat(dfm_total),
    TTR = round(nfeat(dfm_total) / sum(ntoken(dfm_total)), 3)
  )
  
  list(
    por_speaker = por_speaker,
    total = total
  )
}

# ==========================================================
# 5) FREQUÊNCIA POR SPEAKER
# ==========================================================

gerar_frequencia_lotus <- function(base_textos) {
  dfm_freq <- fazer_dfm(base_textos$texto, remove_stopwords = FALSE)
  docvars(dfm_freq, "speaker") <- base_textos$speaker
  
  dfm_speaker <- dfm_group(dfm_freq, groups = docvars(dfm_freq, "speaker"))
  
  dfm_limpo <- dfm_remove(
    dfm_speaker,
    pattern = unique(c(stop_remove, stop_visual)),
    valuetype = "fixed"
  )
  
  freq <- textstat_frequency(
    dfm_limpo,
    groups = docnames(dfm_limpo)
  ) %>%
    rename(speaker = group)
  
  freq_top <- freq %>%
    group_by(speaker) %>%
    slice_max(order_by = frequency, n = 15, with_ties = FALSE) %>%
    ungroup()
  
  graf <- ggplot(
    freq_top,
    aes(x = reorder_within(feature, frequency, speaker), y = frequency)
  ) +
    geom_col(fill = "#4C6672") +
    coord_flip() +
    facet_wrap(~ speaker, scales = "free") +
    scale_x_reordered() +
    theme_minimal(base_size = 12) +
    labs(
      title = "Palavras mais frequentes em Operação Lotus",
      subtitle = "Top 15 termos por speaker analisado",
      x = "termos",
      y = "frequência"
    ) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      panel.grid.major.y = element_blank()
    )
  
  ggsave(
    "resultados/operacao_lotus_freq_speakers.png",
    graf,
    width = 12,
    height = 8
  )
  
  list(tabela = freq_top, grafico = graf)
}

# ==========================================================
# 6) COLOCAÇÕES
# ==========================================================

gerar_colocacoes_lotus <- function(base_textos, min_count = 3) {
  base_col <- base_textos %>%
    mutate(
      docname = paste0("text", row_number()),
      texto = str_squish(texto),
      texto = compactar_expressoes(texto, expressoes_fixas)
    )
  
  corp_col <- corpus(base_col, text_field = "texto")
  docnames(corp_col) <- base_col$docname
  docvars(corp_col, "speaker") <- base_col$speaker
  docvars(corp_col, "tempo") <- base_col$tempo
  docvars(corp_col, "video") <- base_col$video
  
  toks <- tokens(
    corp_col,
    remove_punct = TRUE,
    remove_numbers = TRUE
  ) %>%
    tokens_tolower()
  
  toks_limpo <- toks %>%
    tokens_remove(pattern = stop_remove, valuetype = "fixed") %>%
    tokens_remove(pattern = filtro_extra, valuetype = "fixed")
  
  coll <- textstat_collocations(
    toks_limpo,
    size = 2,
    min_count = min_count
  )
  
  coll_refinado <- coll %>%
    as_tibble() %>%
    mutate(collocation_limpa = str_replace_all(collocation, "_", " ")) %>%
    filter(
      !collocation %in% coll_excluir,
      !collocation_limpa %in% coll_excluir
    ) %>%
    filter(!str_detect(collocation_limpa, "^(\\S+)\\s+\\1$")) %>%
    arrange(desc(lambda))
  
  top_coll <- coll_refinado %>%
    slice_max(order_by = lambda, n = 20, with_ties = FALSE)
  
  
  # Gráfico de força de associação
  
  graf <- top_coll %>%
    mutate(
      collocation = stringr::str_replace_all(
        collocation, "_", " "
      )
    ) %>%
    ggplot(aes(
      x = forcats::fct_reorder(collocation, lambda),
      y = lambda
    )) +
    geom_col(
      fill = "#607D8B",
      width = 0.72
    ) +
    geom_text(
      aes(label = sprintf("%.2f", lambda)),
      hjust = -0.2,
      size = 4
    ) +
    coord_flip(clip = "off") +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(
      title = "Bigramas com maior força de associação",
      subtitle = "Operação Lotus",
      x = NULL,
      y = "Força de associação (lambda)"
    ) +
    theme_minimal(base_size = 15) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 18
      ),
      axis.text.y = element_text(size = 13),
      axis.text.x = element_text(size = 12),
      panel.grid.major.y = element_blank(),
      plot.margin = margin(15, 40, 15, 15)
    )
  
  # Exibir no RStudio
  print(graf)
  
  # Salvar figura
  ggsave(
    filename = "resultados/operacao_lotus_colocacoes.png",
    plot = graf,
    width = 12,
    height = 9,
    dpi = 300,
    bg = "white"
  )
  
  ggsave(
    "resultados/operacao_lotus_colocacoes.png",
    graf,
    width = 10,
    height = 7
  )
  
  list(
    base = base_col,
    corpus = corp_col,
    tokens = toks_limpo,
    colocacoes = coll_refinado,
    top = top_coll,
    grafico = graf
  )
}

# ==========================================================
# 7) KWIC E TRECHOS AMPLIADOS
# ==========================================================

consultar_kwic_colocacao <- function(colocacao, toks, window = 10) {
  if (str_detect(colocacao, "_")) {
    kwic(
      toks,
      pattern = colocacao,
      valuetype = "fixed",
      window = window
    )
  } else {
    kwic(
      toks,
      pattern = phrase(colocacao),
      valuetype = "fixed",
      window = window
    )
  }
}

kwic_top_colocacoes <- function(top_coll, toks, n = 10, window = 10) {
  colocacoes <- top_coll %>%
    slice_head(n = n) %>%
    pull(collocation)
  
  map(
    colocacoes,
    ~ consultar_kwic_colocacao(.x, toks, window = window)
  ) %>%
    set_names(colocacoes)
}

salvar_kwic_lista <- function(lista_kwic, prefixo) {
  walk2(
    lista_kwic,
    names(lista_kwic),
    function(k, nome) {
      nome_arquivo <- nome %>%
        str_replace_all("[^[:alnum:]_]+", "_") %>%
        str_replace_all("_+", "_")
      
      df <- as.data.frame(k) %>%
        mutate(
          colocacao = nome,
          frase = str_squish(paste(pre, keyword, post))
        ) %>%
        select(colocacao, docname, from, to, pre, keyword, post, frase)
      
      write_csv(
        df,
        paste0("resultados/", prefixo, "_kwic_", nome_arquivo, ".csv")
      )
    }
  )
}

extrair_trechos_longos <- function(colocacao, corpus_obj, janela = 800) {
  textos_vec <- as.character(corpus_obj)
  names(textos_vec) <- docnames(corpus_obj)
  
  meta <- tibble(
    docname = docnames(corpus_obj),
    speaker = docvars(corpus_obj, "speaker"),
    tempo = docvars(corpus_obj, "tempo")
  )
  
  padrao <- colocacao %>%
    str_to_lower() %>%
    str_replace_all("_", " ")
  
  termos <- unlist(str_split(padrao, "\\s+"))
  
  if (length(termos) == 2) {
    padrao_regex <- regex(
      paste0(termos[1], "(\\s+\\w+)?\\s+", termos[2]),
      ignore_case = TRUE
    )
  } else {
    padrao_regex <- regex(
      str_replace_all(padrao, " ", "\\\\s+"),
      ignore_case = TRUE
    )
  }
  
  map_df(names(textos_vec), function(doc) {
    txt <- textos_vec[[doc]]
    pos <- str_locate_all(txt, padrao_regex)[[1]]
    
    if (nrow(pos) == 0) return(NULL)
    
    tibble(
      docname = doc,
      ocorrencia = seq_len(nrow(pos)),
      trecho = map_chr(seq_len(nrow(pos)), function(i) {
        ini <- max(1, pos[i, 1] - janela)
        fim <- min(nchar(txt), pos[i, 2] + janela)
        str_squish(str_sub(txt, ini, fim))
      })
    )
  }) %>%
    left_join(meta, by = "docname") %>%
    select(speaker, tempo, docname, ocorrencia, trecho)
}

# ==========================================================
# 8) EXECUÇÃO DO PIPELINE
# ==========================================================

lotus_corpus <- ler_operacao_lotus(
  path_docx = "operacao_lotus.docx",
  speakers_alvo = c("SPK_1", "SPK_2")
) %>%
  mutate(
    id = row_number(),
    docname = paste0("text", id)
  )

write_csv(lotus_corpus, "resultados/operacao_lotus_corpus_speakers_1_2.csv")

# conferir se os speakers foram lidos corretamente
lotus_corpus %>% count(speaker)

# estatísticas
estatisticas_lotus <- montar_estatisticas_lotus(lotus_corpus)
write_csv(estatisticas_lotus$por_speaker, "resultados/operacao_lotus_estatisticas_por_speaker.csv")
write_csv(estatisticas_lotus$total, "resultados/operacao_lotus_estatisticas_total.csv")

estatisticas_lotus$por_speaker
estatisticas_lotus$total

# frequência
freq_lotus <- gerar_frequencia_lotus(lotus_corpus)
write_csv(freq_lotus$tabela, "resultados/operacao_lotus_freq_speakers.csv")
freq_lotus$grafico

# colocações
coll_lotus <- gerar_colocacoes_lotus(
  base_textos = lotus_corpus,
  min_count = 3
)
write_csv(coll_lotus$top, "resultados/operacao_lotus_top_colocacoes.csv")
coll_lotus$grafico

# KWIC das top colocações
kwic_lotus <- kwic_top_colocacoes(
  top_coll = coll_lotus$top,
  toks = coll_lotus$tokens,
  n = 10,
  window = 10
)

salvar_kwic_lista(kwic_lotus, "operacao_lotus")
kwic_lotus[[1]]

# trechos ampliados das top colocações
trechos_lotus <- map_df(
  coll_lotus$top$collocation[1:10],
  function(col) {
    extrair_trechos_longos(
      colocacao = col,
      corpus_obj = coll_lotus$corpus,
      janela = 800
    ) %>%
      mutate(colocacao = col)
  }
)

write_csv(trechos_lotus, "resultados/operacao_lotus_trechos_ampliados.csv")
View(trechos_lotus)

# salvar objetos
saveRDS(lotus_corpus, "objetos_r/operacao_lotus_corpus.rds")
saveRDS(estatisticas_lotus, "objetos_r/operacao_lotus_estatisticas.rds")
saveRDS(freq_lotus, "objetos_r/operacao_lotus_freq.rds")
saveRDS(coll_lotus, "objetos_r/operacao_lotus_colocacoes.rds")
saveRDS(kwic_lotus, "objetos_r/operacao_lotus_kwic.rds")
saveRDS(trechos_lotus, "objetos_r/operacao_lotus_trechos.rds")








ler_operacao_lotus <- function(path_docx, speakers_alvo = c("SPK_1", "SPK_2")) {
  
  tx <- readtext::readtext(path_docx)$text
  
  # quebra antes de cada novo bloco com timestamp + speaker
  blocos <- stringr::str_split(
    tx,
    "(?=\\d{2}:\\d{2}:\\d{2})"
  )[[1]]
  
  tibble::tibble(bloco = blocos) %>%
    dplyr::mutate(
      tempo = stringr::str_extract(bloco, "\\d{2}:\\d{2}:\\d{2}"),
      speaker = stringr::str_extract(bloco, "SPK\\s*\\d+"),
      texto = bloco,
      texto = stringr::str_remove(texto, "\\d{2}:\\d{2}:\\d{2}"),
      texto = stringr::str_remove(texto, "^\\s*\\d+\\s*"),
      texto = stringr::str_remove(texto, "SPK\\s*\\d+"),
      texto = stringr::str_squish(texto)
    ) %>%
    dplyr::filter(
      !is.na(speaker),
      speaker %in% speakers_alvo,
      texto != "",
      stringr::str_count(texto, "\\w+") >= 5
    ) %>%
    dplyr::mutate(
      video = "operacao_lotus",
      periodo = "lotus"
    ) %>%
    dplyr::select(video, periodo, tempo, speaker, texto)
}

lotus_corpus <- ler_operacao_lotus(
  path_docx = "operacao_lotus.docx",
  speakers_alvo = c("SPK_1", "SPK_2")
)

lotus_corpus %>% count(speaker)

lotus_corpus %>%
  select(tempo, speaker, texto) %>%
  slice(1:10)


tx <- readtext::readtext("operacao_lotus.docx")$text

stringr::str_extract_all(tx, "SPK\\s*\\d+")[[1]] %>%
  unique()

stringr::str_sub(tx, 1, 2000) %>%
  cat()



# ==========================================================
# LEITURA DO DOCX OPERAÇÃO LOTUS COM READTEXT
# Mantém apenas Speaker 1 e Speaker 2
# ==========================================================

library(readtext)
library(dplyr)
library(stringr)
library(tibble)
library(purrr)

ler_operacao_lotus <- function(path_docx, speakers_alvo = c("SPK_1", "SPK_2")) {
  
  tx <- readtext(path_docx)$text
  
  # normaliza quebras de linha
  linhas <- tx %>%
    str_replace_all("\r\n", "\n") %>%
    str_replace_all("\r", "\n") %>%
    str_split("\n") %>%
    unlist() %>%
    str_squish()
  
  linhas <- linhas[linhas != ""]
  
  resultados <- list()
  
  tempo_atual <- NA_character_
  speaker_atual <- NA_character_
  buffer <- character()
  
  salvar_buffer <- function() {
    if (!is.na(speaker_atual) && length(buffer) > 0) {
      texto_final <- str_squish(paste(buffer, collapse = " "))
      
      if (str_count(texto_final, "\\w+") >= 5) {
        resultados[[length(resultados) + 1]] <<- tibble(
          tempo = tempo_atual,
          speaker = speaker_atual,
          texto = texto_final
        )
      }
    }
  }
  
  for (linha in linhas) {
    
    # caso a linha seja timestamp
    if (str_detect(linha, "^\\d{2}:\\d{2}:\\d{2}$")) {
      salvar_buffer()
      tempo_atual <- linha
      speaker_atual <- NA_character_
      buffer <- character()
      next
    }
    
    # caso a linha seja só número do bloco
    if (str_detect(linha, "^\\d+$")) {
      next
    }
    
    # caso a linha seja Speaker 1, Speaker 2 etc.
    if (str_detect(linha, "^Speaker\\s*\\d+$")) {
      salvar_buffer()
      speaker_atual <- str_replace_all(linha, "\\s+", " ")
      buffer <- character()
      next
    }
    
    # caso venha tudo junto na mesma linha: timestamp + número + speaker + texto
    if (str_detect(linha, "\\d{2}:\\d{2}:\\d{2}.*SPK\\s*\\d+")) {
      salvar_buffer()
      
      tempo_atual <- str_extract(linha, "\\d{2}:\\d{2}:\\d{2}")
      speaker_atual <- str_extract(linha, "SPK\\s*\\d+") %>%
        str_replace_all("\\s+", " ")
      
      texto_linha <- linha %>%
        str_remove("\\d{2}:\\d{2}:\\d{2}") %>%
        str_remove("^\\s*\\d+\\s*") %>%
        str_remove("SPK\\s*\\d+") %>%
        str_squish()
      
      buffer <- if (texto_linha != "") texto_linha else character()
      next
    }
    
    # adiciona texto ao speaker atual
    if (!is.na(speaker_atual)) {
      buffer <- c(buffer, linha)
    }
  }
  
  salvar_buffer()
  
  bind_rows(resultados) %>%
    filter(speaker %in% speakers_alvo) %>%
    mutate(
      video = "operacao_lotus",
      periodo = "lotus"
    ) %>%
    select(video, periodo, tempo, speaker, texto)
}



tx <- readtext("operacao_lotus.docx")$text

tx %>%
  str_replace_all("\r\n", "\n") %>%
  str_split("\n") %>%
  unlist() %>%
  str_squish() %>%
  .[. != ""] %>%
  head(80)







ler_operacao_lotus <- function(path_docx, speakers_alvo = c("SPK_1", "SPK_2")) {
  
  library(readtext)
  library(dplyr)
  library(stringr)
  library(tibble)
  
  tx <- readtext(path_docx)$text
  
  linhas <- tx %>%
    str_replace_all("\r\n", "\n") %>%
    str_replace_all("\r", "\n") %>%
    str_split("\n") %>%
    unlist() %>%
    str_squish()
  
  linhas <- linhas[linhas != ""]
  
  resultados <- list()
  speaker_atual <- NA_character_
  buffer <- character()
  
  salvar_buffer <- function() {
    if (!is.na(speaker_atual) && length(buffer) > 0) {
      texto_final <- str_squish(paste(buffer, collapse = " "))
      
      if (str_count(texto_final, "\\w+") >= 5) {
        resultados[[length(resultados) + 1]] <<- tibble(
          speaker = speaker_atual,
          texto = texto_final
        )
      }
    }
  }
  
  for (linha in linhas) {
    
    # DETECTA SPK_1, SPK_2 etc
    if (str_detect(linha, "^SPK_\\d+$")) {
      salvar_buffer()
      speaker_atual <- linha
      buffer <- character()
      next
    }
    
    # acumula texto
    if (!is.na(speaker_atual)) {
      buffer <- c(buffer, linha)
    }
  }
  
  salvar_buffer()
  
  bind_rows(resultados) %>%
    filter(speaker %in% speakers_alvo) %>%
    mutate(
      video = "operacao_lotus",
      periodo = "lotus"
    ) %>%
    select(video, periodo, speaker, texto)
}


lotus_corpus <- ler_operacao_lotus("operacao_lotus.docx") %>%
  mutate(
    id = row_number(),
    docname = paste0("text", id)
  )

lotus_corpus %>% count(speaker)

lotus_corpus %>%
  slice(1:5)





#######


ler_operacao_lotus <- function(path_docx, speakers_alvo = c("SPK_1", "SPK_2")) {
  
  library(readtext)
  library(dplyr)
  library(stringr)
  library(tibble)
  
  tx <- readtext(path_docx)$text
  
  # separa blocos a partir de SPK_1, SPK_2 etc
  blocos <- str_split(
    tx,
    "(?=SPK_\\d+)"
  )[[1]]
  
  tibble(bloco = blocos) %>%
    mutate(
      speaker = str_extract(bloco, "SPK_\\d+"),
      texto = bloco %>%
        str_remove("SPK_\\d+") %>%
        str_squish()
    ) %>%
    filter(
      !is.na(speaker),
      speaker %in% speakers_alvo,
      texto != "",
      str_count(texto, "\\w+") >= 5
    ) %>%
    mutate(
      video = "operacao_lotus",
      periodo = "lotus"
    ) %>%
    select(video, periodo, speaker, texto)
}




lotus_corpus <- ler_operacao_lotus("operacao_lotus.docx") %>%
  mutate(
    id = row_number(),
    docname = paste0("text", id)
  )

lotus_corpus %>% count(speaker)







dfm_lotus <- corpus(lotus_corpus, text_field = "texto") %>%
  tokens(remove_punct = TRUE, remove_numbers = TRUE) %>%
  tokens_tolower() %>%
  tokens_remove(pattern = stop_remove, valuetype = "fixed") %>%
  dfm()

docvars(dfm_lotus, "speaker") <- lotus_corpus$speaker

dfm_lotus_speaker <- dfm_group(
  dfm_lotus,
  groups = docvars(dfm_lotus, "speaker")
)

freq_lotus <- textstat_frequency(
  dfm_lotus_speaker,
  groups = docnames(dfm_lotus_speaker)
) %>%
  rename(speaker = group)

freq_top_lotus <- freq_lotus %>%
  group_by(speaker) %>%
  slice_max(order_by = frequency, n = 15, with_ties = FALSE) %>%
  ungroup()

graf_freq_lotus <- ggplot(
  freq_top_lotus,
  aes(x = reorder_within(feature, frequency, speaker), y = frequency)
) +
  geom_col(fill = "#4C6672") +
  coord_flip() +
  facet_wrap(~ speaker, scales = "free") +
  scale_x_reordered() +
  theme_minimal(base_size = 12) +
  labs(
    title = "Palavras mais frequentes em Operação Lotus",
    subtitle = "Top 15 termos por participante",
    x = "",
    y = "Frequência"
  )

graf_freq_lotus


corp_lotus_coll <- corpus(lotus_corpus, text_field = "texto")
docnames(corp_lotus_coll) <- lotus_corpus$docname
docvars(corp_lotus_coll, "speaker") <- lotus_corpus$speaker

toks_lotus_coll <- tokens(
  corp_lotus_coll,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>%
  tokens_tolower() %>%
  tokens_remove(pattern = stop_remove, valuetype = "fixed")

coll_lotus <- textstat_collocations(
  toks_lotus_coll,
  size = 2,
  min_count = 3
)

top_coll_lotus <- coll_lotus %>%
  as_tibble() %>%
  filter(!str_detect(collocation, "^(\\S+)\\s+\\1$")) %>%
  arrange(desc(lambda)) %>%
  slice_head(n = 20)

graf_coll_lotus <- top_coll_lotus %>%
  ggplot(aes(x = reorder(collocation, lambda), y = lambda)) +
  geom_col(fill = "#4C6672") +
  coord_flip() +
  theme_minimal(base_size = 12) +
  labs(
    title = "Colocações mais fortes em Operação Lotus",
    subtitle = "Associações lexicais nas falas de SPK_1 e SPK_2",
    x = "",
    y = "Força de associação (lambda)"
  )

graf_coll_lotus




nomes_proprios_lotus <- c(
  "ze", "zé", "michael", "vicente", "carvalho",
  "rubens", "rubinho", "bruno", "fernandes",
  "aguiar", "cavalcante", "stephanie"
)

ruidos_especificos_lotus <- c(
  "redes sociais",
  "conselheiro carrão",
  "última canção",
  "salao nobre",
  "salão nobre",
  "rede social",
  "ponto vista",
  "n enharia",
  "papel farol",
  "gostariam morar",
  "piores lugares",
  "braco pena",
  "braço pena",
  "procurando emprego",
  "efetuou disparos",
  "porra nenhuma",
  "base aguiar"
)

coll_lotus_refinado <- coll_lotus %>%
  as_tibble() %>%
  mutate(
    collocation_limpa = str_replace_all(collocation, "_", " ")
  ) %>%
  filter(
    count >= 5,
    !str_detect(collocation_limpa, str_c(nomes_proprios_lotus, collapse = "|")),
    !collocation_limpa %in% ruidos_especificos_lotus,
    !str_detect(collocation_limpa, "^(\\S+)\\s+\\1$")
  ) %>%
  arrange(desc(lambda))

top_coll_lotus <- coll_lotus_refinado %>%
  slice_max(order_by = lambda, n = 20, with_ties = FALSE)


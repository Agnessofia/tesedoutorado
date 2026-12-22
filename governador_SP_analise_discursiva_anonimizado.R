############################################################
# ANÁLISE DE DISCURSO POLÍTICO — CORPUS DO GOVERNADOR
# Versão compartilhável sem identificação de autoria pessoal.
#
# OBJETO DE ESTUDO:
# Entrevistas e pronunciamentos públicos organizados por período.
# Nomes de agentes políticos e veículos públicos são preservados
# por serem necessários à identificação e à reprodutibilidade do corpus.
#

############################################################

# Diretórios de saída
dir.create("resultados", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/tabelas", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/dados", showWarnings = FALSE, recursive = TRUE)
dir.create("objetos_r", showWarnings = FALSE, recursive = TRUE)

# ==========================================================
# 0) PACOTES
# ==========================================================
library(readtext)
library(stringr)
library(stringi)
library(dplyr)
library(tibble)
library(readr)
library(tidyr)
library(quanteda)
library(quanteda.textplots)
library(quanteda.textstats)

library(tm)
library(tidytext)
library(ggplot2)
library(RColorBrewer)

set.seed(123)


# ==========================================================
# 1) STOPWORDS, ORALIDADE E TERMOS GERAIS
# ==========================================================
# Importante:
# Nesta versão, mantemos acentos em tudo.
# Isso evita desencontro entre a stoplist e os tokens do corpus.

# stopwords tradicionais em português
sw_tm_pt <- tm::stopwords("pt")

# marcas de oralidade frequentes em entrevistas e podcasts
# incluímos algumas variantes com e sem acento
oralidade_pt <- c(
  "aí","ai","daí","dai","tipo","né","ne","tá","ta","tô","to","tamos","tamo",
  "assim","então","entao","sabe","quer dizer","tipo assim","olha","bom","enfim",
  "cara","gente","poxa","uai","aham","ahã","hã","hein","ih","ué","ue",
  "pra","pro","lá","la","aqui","ali","agora", "cada", "porque", "sao_paulo", "coisa", "paulo", 
  "vezes"
)

# verbos muito gerais; podem ser removidos da versão sem stopwords
verbos_gerais <- c(
  "ser","estar","ter","haver","ir","vir","dar","fazer","poder","dizer","ver","ficar", "vai",
  "vou"
)

# stoplist final para o dfm sem stopwords
stop_remove <- unique(c(sw_tm_pt, oralidade_pt, verbos_gerais))

# stoplist extra apenas para gráficos de frequência
# estes itens podem ser mantidos no corpus analítico, mas retirados das figuras
stop_visual <- c("não","é","vai","está","você")


# ==========================================================
# 2) FUNÇÕES AUXILIARES
# ==========================================================

# ----------------------------------------------------------
# 2.1) LER TRANSCRIÇÃO E SEPARAR POR SPEAKER
# ----------------------------------------------------------
ler_transcricao_spk <- function(path_docx, speaker_alvo){
  
  tx <- readtext(path_docx)$text
  
  # divide o texto a cada nova marca de speaker
  blocos <- unlist(str_split(tx, "(?=SPK_)"))
  
  df <- tibble(bloco = blocos) %>%
    mutate(
      speaker = str_extract(bloco, "SPK_\\d+"),
      texto   = str_remove(bloco, "^SPK_\\d+\\s*"),
      texto   = str_squish(texto)
    ) %>%
    filter(!is.na(speaker))
  
  # mantém somente o speaker desejado
  df %>% filter(speaker == speaker_alvo)
}


# ----------------------------------------------------------
# 2.2) LIMPAR FALAS
# ----------------------------------------------------------
# Atenção:
# Evite colocar expressões coloquiais muito amplas no regex
# (por exemplo: "e aí"), pois elas podem aparecer em falas legítimas.

limpar_falas <- function(
    df_falas,
    min_palavras = 3,
    regex_comercial = regex(
      "Oferecimento|Apoio cultural|Patrocínio|Bradesco|Legendas",
      ignore_case = TRUE
    )
){
  
  df_falas %>%
    filter(
      str_count(texto, "\\w+") >= min_palavras,
      !str_detect(texto, regex_comercial)
    )
}

# ----------------------------------------------------------
# 2.3) NORMALIZAR ENTIDADES COMPOSTAS
# ----------------------------------------------------------
# Preserva como um único token expressões importantes.
normalizar_entidades <- function(x){
  x %>%
    str_replace_all(regex("\\bSão\\s+Paulo\\b", ignore_case = TRUE), "sao_paulo") %>%
    str_replace_all(regex("\\bSegurança\\s+Pública\\b", ignore_case = TRUE), "seguranca_publica")
}


# ----------------------------------------------------------
# 2.4) CRIAR DFM
# ----------------------------------------------------------
# remove_stopwords = FALSE -> versão diagnóstica / pronominal
# remove_stopwords = TRUE  -> versão mais semântica
fazer_dfm <- function(textos, remove_stopwords = FALSE){
  
  # primeiro normalizamos entidades
  textos <- normalizar_entidades(textos)
  
  # criamos o corpus quanteda
  corp <- corpus(textos)
  
  # tokenização básica
  toks <- tokens(
    corp,
    remove_punct = TRUE,
    remove_numbers = TRUE
  )
  
  # tudo em minúsculas
  toks <- tokens_tolower(toks)
  
  # opcionalmente removemos stopwords
  if (remove_stopwords){
    toks <- tokens_remove(toks, pattern = stop_remove, valuetype = "fixed")
  }
  
  # matriz documento-termo
  dfm(toks)
}


# ----------------------------------------------------------
# 2.5) WORDCLOUDS
# ----------------------------------------------------------
rodar_wordclouds <- function(dfm_com, dfm_sem, prefixo_out){
  
  dir.create("resultados", showWarnings = FALSE)
  
  # wordcloud com stopwords
  if (sum(dfm_com) > 0) {
    dfm_com_wc <- dfm_trim(dfm_com, min_termfreq = 2)
    if (nfeat(dfm_com_wc) > 0){
      png(
        paste0("resultados/", prefixo_out, "_wordcloud_COM.png"),
        width = 2400, height = 1500, res = 220
      )
      textplot_wordcloud(
        dfm_com_wc,
        max_words = 160,
        min_size = 0.6,
        max_size = 6,
        rotation = 0,
        random_order = FALSE,
        color = brewer.pal(8, "Dark2")
      )
      title("Wordcloud — COM stopwords (diagnóstico)", cex.main = 1.6)
      dev.off()
    }
  }
  
  # wordcloud sem stopwords
  if (sum(dfm_sem) > 0) {
    dfm_sem_wc <- dfm_trim(dfm_sem, min_termfreq = 2)
    if (nfeat(dfm_sem_wc) > 0){
      png(
        paste0("resultados/", prefixo_out, "_wordcloud_SEM.png"),
        width = 2400, height = 1500, res = 220
      )
      textplot_wordcloud(
        dfm_sem_wc,
        max_words = 160,
        min_size = 0.6,
        max_size = 6,
        rotation = 0,
        random_order = FALSE,
        color = brewer.pal(9, "Set1")
      )
      title("Wordcloud — SEM stopwords (tm + oralidade)", cex.main = 1.6)
      dev.off()
    }
  }
  
  message("[OK] Wordclouds salvas com prefixo: resultados/", prefixo_out)
}


# ----------------------------------------------------------
# 2.6) N-GRAMS COM TIDYTEXT
# ----------------------------------------------------------
rodar_ngrams_tidy <- function(df_textos, stoplist, prefixo_out){
  
  dir.create("resultados", showWarnings = FALSE)
  
  if (nrow(df_textos) == 0) {
    message("[AVISO] Nenhuma fala disponível para n-grams.")
    return(invisible(NULL))
  }
  
  # ---------- BIGRAMAS ----------
  bigrams <- df_textos %>%
    unnest_tokens(bigram, texto, token = "ngrams", n = 2)
  
  big_sep <- bigrams %>%
    separate(bigram, into = c("w1","w2"), sep = " ")
  
  big_f <- big_sep %>%
    filter(!w1 %in% stoplist, !w2 %in% stoplist)
  
  big_counts <- big_f %>%
    count(w1, w2, sort = TRUE)
  
  big_final <- big_f %>%
    unite(bigram, w1, w2, sep = " ")
  
  write_csv(big_counts, paste0("resultados/", prefixo_out, "_bigrams_edges.csv"))
  write_csv(big_final,  paste0("resultados/", prefixo_out, "_bigrams_tokens.csv"))
  
  # ---------- TRIGRAMAS ----------
  trigrams <- df_textos %>%
    unnest_tokens(trigram, texto, token = "ngrams", n = 3)
  
  tri_sep <- trigrams %>%
    separate(trigram, into = c("w1","w2","w3"), sep = " ")
  
  tri_f <- tri_sep %>%
    filter(!w1 %in% stoplist, !w2 %in% stoplist, !w3 %in% stoplist)
  
  tri_counts <- tri_f %>%
    unite(trigram, w1, w2, w3, sep = " ") %>%
    count(trigram, sort = TRUE)
  
  write_csv(tri_counts, paste0("resultados/", prefixo_out, "_trigrams_counts.csv"))
  
  message("[OK] N-grams salvos com prefixo: resultados/", prefixo_out)
}


# ----------------------------------------------------------
# 2.7) PIPELINE PRINCIPAL DE ANÁLISE DE VÍDEO
# ----------------------------------------------------------
analisar_video <- function(path_docx, speaker_alvo, prefixo_out){
  
  # 1. Ler falas do speaker
  falas <- ler_transcricao_spk(
    path_docx,
    speaker_alvo = speaker_alvo
  )
  
  cat("\n=========================\n")
  cat("[DIAGNÓSTICO] Arquivo:", path_docx, "\n")
  cat("[DIAGNÓSTICO] Blocos brutos:", nrow(falas), "\n")
  
  # 2. Limpar falas
  falas_limpo <- limpar_falas(falas)
  
  cat("[DIAGNÓSTICO] Blocos após limpeza:", nrow(falas_limpo), "\n")
  
  # Caso extremo: nada sobrou
  if (nrow(falas_limpo) == 0) {
    
    dir.create("resultados", showWarnings = FALSE)
    
    write_csv(
      falas,
      paste0("resultados/", prefixo_out, "_preview_falas_brutas.csv")
    )
    
    message("[AVISO] Nenhuma fala após limpeza. Preview salvo para inspeção.")
    
    return(invisible(list(
      falas_limpo = falas_limpo,
      dfm_com = dfm(tokens(character())),
      dfm_sem = dfm(tokens(character()))
    )))
  }
  
  # 3. Criar DFMs
  dfm_com <- fazer_dfm(
    falas_limpo$texto,
    remove_stopwords = FALSE
  )
  
  dfm_sem <- fazer_dfm(
    falas_limpo$texto,
    remove_stopwords = TRUE
  )
  
  # 4. Frequência (com stopwords)
  cat("\nTOPFEATURES (COM stopwords)\n")
  print(topfeatures(dfm_com, 20))
  
  # 5. Frequência (sem stopwords)
  cat("\n=========================\n")
  cat("TOPFEATURES (SEM stopwords: tm + oralidade)\n")
  print(topfeatures(dfm_sem, 20))
  
  # 6. Exportar frequências (se houver conteúdo)
  if (sum(dfm_sem) > 0) {
    
    freq_sem <- textstat_frequency(dfm_sem) %>%
      arrange(desc(frequency)) %>%
      slice_head(n = 200)
    
    write_csv(
      freq_sem,
      paste0("resultados/", prefixo_out, "_freq_SEM.csv")
    )
    
  } else {
    
    message("[AVISO] dfm_sem vazio — frequência sem stopwords não gerada.")
  }
  
  # 7. Outputs adicionais
  rodar_wordclouds(dfm_com, dfm_sem, prefixo_out = prefixo_out)
  
  rodar_ngrams_tidy(
    falas_limpo,
    stoplist = stop_remove,
    prefixo_out = prefixo_out
  )
  
  write_csv(
    falas_limpo,
    paste0("resultados/", prefixo_out, "_falas_limpas.csv")
  )
  
  # 8. Retorno
  invisible(list(
    falas_limpo = falas_limpo,
    dfm_com = dfm_com,
    dfm_sem = dfm_sem
  ))
}


# ==========================================================
# 3) VÍDEOS DO PERÍODO "ANTES"
# ==========================================================
res_tarcisio_rodaviva <- analisar_video(
  path_docx    = "tarcisio_rodaviva_cameras.docx",
  speaker_alvo = "SPK_3",
  prefixo_out  = "tarcisio_antes_rodaviva"
)

res_tarcisio_jovempan <- analisar_video(
  path_docx    = "tarcisio_corpus_jovempan.docx",
  speaker_alvo = "SPK_2",
  prefixo_out  = "tarcisio_antes_jovempan"
)

res_tarcisio_brasilparalelo1 <- analisar_video(
  path_docx    = "tarcisio_brasil_paralelo.docx",
  speaker_alvo = "SPK_2",
  prefixo_out  = "tarcisio_antes_brasil_paralelo1"
)

res_tarcisio_brasilparalelo2 <- analisar_video(
  path_docx    = "tarcisio_brasilparalelo_2.docx",
  speaker_alvo = "SPK_2",
  prefixo_out  = "tarcisio_antes_brasil_paralelo2"
)


# ==========================================================
# 4) VÍDEO DO PERÍODO "DEPOIS" — COLETIVA
# ==========================================================

# A transcrição da coletiva já foi previamente estruturada
# em CSV. As falas de Tarcísio estão identificadas como SPK_1.

falas_coletiva <- readr::read_csv(
  "falas_tarcisio_coletiva - falas_tarcisio_coletiva.csv",
  show_col_types = FALSE
) %>%
  filter(speaker == "SPK_1") %>%
  select(speaker, texto) %>%
  filter(!is.na(texto), texto != "")

# aplicar a mesma limpeza utilizada nos demais vídeos
falas_coletiva_limpo <- limpar_falas(falas_coletiva)

# construir as duas versões do DFM
dfm_coletiva_com <- fazer_dfm(
  falas_coletiva_limpo$texto,
  remove_stopwords = FALSE
)

dfm_coletiva_sem <- fazer_dfm(
  falas_coletiva_limpo$texto,
  remove_stopwords = TRUE
)

# manter a mesma estrutura de objeto retornada por analisar_video()
res_tarcisio_coletiva <- list(
  falas_limpo = falas_coletiva_limpo,
  dfm_com = dfm_coletiva_com,
  dfm_sem = dfm_coletiva_sem
)

# salvar a versão limpa usada nas análises
readr::write_csv(
  falas_coletiva_limpo,
  "resultados/tarcisio_depois_coletiva_falas_limpas.csv"
)


# ==========================================================
# 5) FLOW — RECORTE TEMÁTICO POR TIMESTAMPS
# ==========================================================
tx_flow <- readtext("tarcisio_flow.docx")$text

blocos_flow <- unlist(
  str_split(tx_flow, "(?=\\d{2}:\\d{2}:\\d{2}\\s+SPK_\\d+)")
)

df_flow <- tibble(bloco = blocos_flow) %>%
  mutate(
    tempo   = str_extract(bloco, "^\\d{2}:\\d{2}:\\d{2}"),
    speaker = str_extract(bloco, "SPK_\\d+"),
    texto   = str_remove(bloco, "^\\d{2}:\\d{2}:\\d{2}\\s+SPK_\\d+"),
    texto   = str_squish(texto)
  ) %>%
  filter(!is.na(tempo), !is.na(speaker), texto != "")

falas_tarcisio_flow <- df_flow %>%
  filter(speaker == "SPK_2")

tempo_para_seg <- function(x){
  h <- as.numeric(substr(x, 1, 2))
  m <- as.numeric(substr(x, 4, 5))
  s <- as.numeric(substr(x, 7, 8))
  h * 3600 + m * 60 + s
}

falas_tarcisio_flow <- falas_tarcisio_flow %>%
  mutate(segundos = tempo_para_seg(tempo))

segmentos_seguranca <- tribble(
  ~subtema,                ~inicio,     ~fim,
  "cracolandia_drogas",    "00:10:32",  "00:29:18",
  "operacao_escudo",       "00:30:02",  "00:48:45",
  "maconha_segpublica",    "01:59:51",  "02:03:19"
) %>%
  mutate(
    inicio_seg = tempo_para_seg(inicio),
    fim_seg    = tempo_para_seg(fim)
  )

extrair_segmento <- function(df, inicio_seg, fim_seg, nome_subtema){
  df %>%
    filter(segundos >= inicio_seg, segundos <= fim_seg) %>%
    mutate(subtema = nome_subtema)
}

seg_cracolandia <- extrair_segmento(
  falas_tarcisio_flow,
  segmentos_seguranca$inicio_seg[segmentos_seguranca$subtema == "cracolandia_drogas"],
  segmentos_seguranca$fim_seg[segmentos_seguranca$subtema == "cracolandia_drogas"],
  "cracolandia_drogas"
)

seg_escudo <- extrair_segmento(
  falas_tarcisio_flow,
  segmentos_seguranca$inicio_seg[segmentos_seguranca$subtema == "operacao_escudo"],
  segmentos_seguranca$fim_seg[segmentos_seguranca$subtema == "operacao_escudo"],
  "operacao_escudo"
)

seg_maconha <- extrair_segmento(
  falas_tarcisio_flow,
  segmentos_seguranca$inicio_seg[segmentos_seguranca$subtema == "maconha_segpublica"],
  segmentos_seguranca$fim_seg[segmentos_seguranca$subtema == "maconha_segpublica"],
  "maconha_segpublica"
)

flow_segpublica <- bind_rows(
  seg_cracolandia,
  seg_escudo,
  seg_maconha
) %>%
  arrange(segundos)

write_csv(flow_segpublica, "tarcisio_flow_segpublica.csv")

flow_segpublica_blocos <- flow_segpublica %>%
  group_by(subtema) %>%
  summarise(
    tempo_inicial = first(tempo),
    tempo_final   = last(tempo),
    texto         = paste(texto, collapse = " "),
    .groups = "drop"
  )

write_csv(flow_segpublica_blocos, "tarcisio_flow_segpublica_blocos.csv")


# ==========================================================
# 6) FLOW — ANÁLISE LEXICAL DO SUBCORPUS
# ==========================================================
flow_texto <- flow_segpublica %>%
  summarise(texto = paste(texto, collapse = " ")) %>%
  pull(texto)

dfm_flow_com <- fazer_dfm(flow_texto, remove_stopwords = FALSE)
cat("\nTOPFEATURES — FLOW (COM stopwords)\n")
print(topfeatures(dfm_flow_com, 30))

dfm_flow_sem <- fazer_dfm(flow_texto, remove_stopwords = TRUE)
cat("\n=========================\nTOPFEATURES — FLOW (SEM stopwords)\n")
print(topfeatures(dfm_flow_sem, 30))

if (sum(dfm_flow_sem) > 0) {
  freq_flow <- textstat_frequency(dfm_flow_sem) %>%
    arrange(desc(frequency)) %>%
    slice_head(n = 200)
  
  write_csv(freq_flow, "resultados/tarcisio_flow_segpublica_freq.csv")
}

rodar_wordclouds(
  dfm_flow_com,
  dfm_flow_sem,
  prefixo_out = "tarcisio_flow_segpublica"
)

rodar_ngrams_tidy(
  flow_segpublica,
  stoplist = stop_remove,
  prefixo_out = "tarcisio_flow_segpublica"
)

flow_subtemas <- flow_segpublica %>%
  group_by(subtema) %>%
  summarise(
    texto = paste(texto, collapse = " "),
    .groups = "drop"
  )

dfm_flow_sub <- fazer_dfm(flow_subtemas$texto, remove_stopwords = TRUE)

textstat_frequency(dfm_flow_sub, groups = flow_subtemas$subtema) %>%
  arrange(desc(frequency)) %>%
  slice_head(n = 20)


# ==========================================================
# 7) COMPARAÇÃO "ANTES" VS "DEPOIS"
# ==========================================================
lista_antes <- list(
  brasilparalelo1 = res_tarcisio_brasilparalelo1$dfm_sem,
  brasilparalelo2 = res_tarcisio_brasilparalelo2$dfm_sem,
  jovempan        = res_tarcisio_jovempan$dfm_sem,
  rodaviva        = res_tarcisio_rodaviva$dfm_sem
)

lista_depois <- list(
  flow     = dfm_flow_sem,
  coletiva = res_tarcisio_coletiva$dfm_sem
)

features_todas <- unique(unlist(c(
  lapply(lista_antes, featnames),
  lapply(lista_depois, featnames)
)))

lista_antes_alinhada <- lapply(
  lista_antes,
  function(x) dfm_match(x, features = features_todas)
)

lista_depois_alinhada <- lapply(
  lista_depois,
  function(x) dfm_match(x, features = features_todas)
)

dfm_antes <- do.call(rbind, lista_antes_alinhada)
dfm_depois <- do.call(rbind, lista_depois_alinhada)

docvars(dfm_antes, "grupo")  <- "antes"
docvars(dfm_depois, "grupo") <- "depois"

dfm_tarcisio <- rbind(dfm_antes, dfm_depois)
grupo <- docvars(dfm_tarcisio, "grupo")

key_tarcisio <- textstat_keyness(
  dfm_tarcisio,
  target = grupo == "depois"
)


# ==========================================================
# 8) COMPARAÇÃO PRONOMINAL "ANTES" VS "DEPOIS"
# ==========================================================
textos_antes <- c(
  as.character(res_tarcisio_brasilparalelo1$falas_limpo$texto),
  as.character(res_tarcisio_brasilparalelo2$falas_limpo$texto),
  as.character(res_tarcisio_jovempan$falas_limpo$texto),
  as.character(res_tarcisio_rodaviva$falas_limpo$texto)
)

textos_antes <- textos_antes[str_count(textos_antes, "\\w+") >= 5]

dfm_antes_tarcisio_m <- fazer_dfm(
  textos_antes,
  remove_stopwords = FALSE
)

textos_depois <- c(
  as.character(flow_segpublica$texto),
  as.character(res_tarcisio_coletiva$falas_limpo$texto)
)

textos_depois <- textos_depois[str_count(textos_depois, "\\w+") >= 5]

dfm_depois_tarcisio_m <- fazer_dfm(
  textos_depois,
  remove_stopwords = FALSE
)

taxa_por_mil <- function(dfm, termo){
  if (!(termo %in% featnames(dfm))) return(0)
  total_termo  <- sum(dfm[, termo])
  total_tokens <- sum(ntoken(dfm))
  (total_termo / total_tokens) * 1000
}

termos_pronomes <- c("eu", "nós", "você")

resultado_pronomes_tarcisio <- data.frame(
  termo = termos_pronomes,
  antes_por_mil  = sapply(termos_pronomes, function(t) taxa_por_mil(dfm_antes_tarcisio_m, t)),
  depois_por_mil = sapply(termos_pronomes, function(t) taxa_por_mil(dfm_depois_tarcisio_m, t))
)

resultado_pronomes_tarcisio$dif_absoluta <-
  resultado_pronomes_tarcisio$depois_por_mil -
  resultado_pronomes_tarcisio$antes_por_mil

resultado_pronomes_tarcisio


# ==========================================================
# 9) COMPARAÇÃO INTERNA POR VÍDEO
# ==========================================================
textos_antes_video <- data.frame(
  texto = c(
    as.character(res_tarcisio_brasilparalelo1$falas_limpo$texto),
    as.character(res_tarcisio_brasilparalelo2$falas_limpo$texto),
    as.character(res_tarcisio_jovempan$falas_limpo$texto),
    as.character(res_tarcisio_rodaviva$falas_limpo$texto)
  ),
  video = c(
    rep("brasil_paralelo1", length(res_tarcisio_brasilparalelo1$falas_limpo$texto)),
    rep("brasil_paralelo2", length(res_tarcisio_brasilparalelo2$falas_limpo$texto)),
    rep("jovempan",         length(res_tarcisio_jovempan$falas_limpo$texto)),
    rep("rodaviva",         length(res_tarcisio_rodaviva$falas_limpo$texto))
  )
)

textos_depois_video <- data.frame(
  texto = c(
    as.character(flow_segpublica$texto),
    as.character(res_tarcisio_coletiva$falas_limpo$texto)
  ),
  video = c(
    rep("flow",     length(flow_segpublica$texto)),
    rep("coletiva", length(res_tarcisio_coletiva$falas_limpo$texto))
  )
)

# Corpus posterior para KWIC, com metadados da origem preservados.
corp_depois <- quanteda::corpus(textos_depois_video, text_field = "texto")

textos_tarcisio <- rbind(textos_antes_video, textos_depois_video)
textos_tarcisio <- textos_tarcisio[
  str_count(textos_tarcisio$texto, "\\w+") >= 5,
]

dfm_tarcisio_m <- fazer_dfm(textos_tarcisio$texto, remove_stopwords = FALSE)
docvars(dfm_tarcisio_m, "video") <- textos_tarcisio$video

taxa_por_mil_video <- function(dfm, termo){
  
  if(!(termo %in% featnames(dfm))) return(NULL)
  
  dados <- data.frame(
    video  = docvars(dfm, "video"),
    freq   = as.numeric(dfm[, termo]),
    tokens = ntoken(dfm)
  )
  
  dados %>%
    group_by(video) %>%
    summarise(
      por_mil = sum(freq) / sum(tokens) * 1000
    )
}

eu_video   <- taxa_por_mil_video(dfm_tarcisio_m, "eu")
nos_video  <- taxa_por_mil_video(dfm_tarcisio_m, "nós")
voce_video <- taxa_por_mil_video(dfm_tarcisio_m, "você")

eu_video
nos_video
voce_video

docvars(dfm_tarcisio_m, "periodo") <- ifelse(
  docvars(dfm_tarcisio_m, "video") %in% c("flow", "coletiva"),
  "depois",
  "antes"
)

dados_docs <- data.frame(
  video  = docvars(dfm_tarcisio_m, "video"),
  tokens = ntoken(dfm_tarcisio_m)
)

dados_docs %>%
  group_by(video) %>%
  summarise(
    n_docs         = n(),
    media_tokens   = mean(tokens),
    mediana_tokens = median(tokens),
    min_tokens     = min(tokens),
    max_tokens     = max(tokens),
    total_tokens   = sum(tokens)
  )

dfm_tarcisio_video <- dfm_group(
  dfm_tarcisio_m,
  groups = docvars(dfm_tarcisio_m, "video")
)

docvars(dfm_tarcisio_video, "periodo") <- ifelse(
  docnames(dfm_tarcisio_video) %in% c("flow", "coletiva"),
  "depois",
  "antes"
)

key_tarcisio_video <- textstat_keyness(
  dfm_tarcisio_video,
  target = docvars(dfm_tarcisio_video, "periodo") == "depois"
)

head(key_tarcisio_video, 30)


# ==========================================================
# 10) SALVAR OBJETOS R PARA REABRIR DEPOIS
# ==========================================================
dir.create("objetos_r", showWarnings = FALSE)

saveRDS(dfm_tarcisio_m,     "objetos_r/dfm_tarcisio_m.rds")
saveRDS(dfm_tarcisio_video, "objetos_r/dfm_tarcisio_video.rds")
saveRDS(dfm_flow_sem,       "objetos_r/dfm_flow_sem.rds")
saveRDS(key_tarcisio,       "objetos_r/key_tarcisio.rds")
saveRDS(key_tarcisio_video, "objetos_r/key_tarcisio_video.rds")


# ==========================================================
# 11) ESTATÍSTICAS GERAIS DO CORPUS TOTAL DE TARCÍSIO
# ==========================================================
# Para descrever o corpus no capítulo, use a versão COM stopwords.

textos_tarcisio_total <- c(
  as.character(res_tarcisio_brasilparalelo1$falas_limpo$texto),
  as.character(res_tarcisio_brasilparalelo2$falas_limpo$texto),
  as.character(res_tarcisio_jovempan$falas_limpo$texto),
  as.character(res_tarcisio_rodaviva$falas_limpo$texto),
  as.character(flow_segpublica$texto),
  as.character(res_tarcisio_coletiva$falas_limpo$texto)
)

textos_tarcisio_total <- textos_tarcisio_total[
  str_count(textos_tarcisio_total, "\\w+") >= 5
]

dfm_tarcisio_total <- fazer_dfm(
  textos_tarcisio_total,
  remove_stopwords = FALSE
)

tokens_total <- sum(ntoken(dfm_tarcisio_total))
types_total  <- nfeat(dfm_tarcisio_total)
ttr_total    <- types_total / tokens_total

cat("Total de tokens:", tokens_total, "\n")
cat("Total de types:", types_total, "\n")
cat("Type-token ratio:", round(ttr_total, 2), "\n")

# calcular tokens e types por vídeo

dfm_tarcisio_video <- dfm_group(
  dfm_tarcisio_m,
  groups = docvars(dfm_tarcisio_m, "video")
  )

docnames(dfm_tarcisio_video)


# types por documento = número de features com frequência > 0 em cada linha 

types_por_video <- rowSums(dfm_tarcisio_video > 0)

# tarcisio correta
tabela_video <- data.frame(
  video = docnames(dfm_tarcisio_video),
  tokens = ntoken(dfm_tarcisio_video),
  types = rowSums(dfm_tarcisio_video > 0)
) %>% 
  mutate(
    TTR = round(types / tokens, 3)
        )

tabela_video

tabela_video <- tabela_video %>% 
  mutate(
    TTR = round(types / tokens, 3)
  )
    
tabela_video
    
###----------------------------------------------------------------------

docvars(dfm_tarcisio_m)


grupo_video_periodo <- paste(
  docvars(dfm_tarcisio_m, "video"),
  docvars(dfm_tarcisio_m, "periodo"),
  sep = "_"
)


dfm_tarcisio_antes_docs <- dfm_subset(
  dfm_tarcisio_m,
  periodo == "antes"
)

# agrupa por vídeo
dfm_tarcisio_antes_video <- dfm_group(
  dfm_tarcisio_antes_docs,
  groups = docvars(dfm_tarcisio_antes_docs, "video")
)


# ==========================================================
# PALAVRAS MAIS FREQUENTES — PERÍODO ANTERIOR
# Frequência total dos quatro vídeos
# ==========================================================

library(quanteda)
library(quanteda.textstats)
library(dplyr)
library(ggplot2)
library(forcats)
library(stringr)

# ==========================================================
# LIMPEZA DE TIMESTAMPS — PERÍODO ANTERIOR
# ==========================================================

textos_antes_video_sem_tempo <- textos_antes_video %>%
  mutate(
    texto = stringr::str_replace_all(
      texto,
      stringr::regex(
        "\\b\\d{1,2}\\s*:\\s*\\d{2}(?:\\s*:\\s*\\d{2})?\\b"
      ),
      " "
    ),
    texto = stringr::str_squish(texto)
  )

# 1. Remover stopwords da matriz já construída

dfm_tarcisio_antes_video_limpo <- quanteda::dfm_remove(
  dfm_tarcisio_antes_video,
  pattern = stop_remove
)

# 2. Calcular a frequência no CONJUNTO dos quatro vídeos
# Não usar groups = docnames(...) aqui

freq_antes_video <- quanteda.textstats::textstat_frequency(
  dfm_tarcisio_antes_video_limpo
) %>%
  tibble::as_tibble() %>%
  dplyr::arrange(dplyr::desc(frequency))

# 3. Selecionar apenas as 15 palavras mais frequentes

freq_top_antes_video <- freq_antes_video %>%
  dplyr::slice_head(n = 15)

print(freq_top_antes_video)

# 4. Criar gráfico sem sobreposição

graf_freq_antes <- freq_top_antes_video %>%
  ggplot(
    aes(
      x = forcats::fct_reorder(feature, frequency),
      y = frequency
    )
  ) +
  geom_col(
    width = 0.72,
    fill = "#546E7A"
  ) +
  geom_text(
    aes(label = frequency),
    hjust = -0.25,
    size = 4.5
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = stringr::str_wrap(
      "Palavras mais frequentes nas falas de Tarcísio de Freitas durante a campanha",
      width = 65
    ),
    x = NULL,
    y = "Frequência"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      hjust = 0.5
    ),
    axis.text.y = element_text(size = 13),
    axis.text.x = element_text(size = 12),
    axis.title.x = element_text(size = 13),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(15, 35, 15, 15)
  )

print(graf_freq_antes)

# 5. Salvar na pasta de figuras

ggsave(
  filename = "resultados/figuras/tarcisio_frequencias_campanha_final.png",
  plot = graf_freq_antes,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "resultados/figuras/tarcisio_frequencias_campanha_final.png",
  plot = graf_freq_antes,
  width = 12,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)
#-------------------------------------------------
# BIGRAMAS — PERÍODO ANTERIOR

# ============================================================

# palavras isoladas a remover
filtro_extra <- c(
  "não", "vai", "está", "ser", "ter", "porque",
  "coisa", "coisas", "cada", "vez", "vezes", "já", "ali",
  "vamos", "pessoa", "pessoas", "acho", "gente", "questão",
  "então", "agora", "aí"
)


stop_freq <- setdiff(unique(c(stop_remove, filtro_extra)), "é")


# ==========================================================
# BIGRAMAS MAIS FREQUENTES — PRÉ-CAMPANHA
# Remoção de marcas temporais e tokens numéricos
# ==========================================================

# Manter o mesmo filtro lexical da análise de associação
stop_grafico <- setdiff(
  unique(c(stop_remove, filtro_extra)),
  "é"
)

# Retirar timestamps antes da tokenização
textos_antes_video_sem_tempo <- textos_antes_video %>%
  dplyr::mutate(
    texto = stringr::str_remove_all(
      texto,
      "\\b[0-9]{1,2}\\s*:\\s*[0-9]{2}(\\s*:\\s*[0-9]{2})?\\b"
    ),
    texto = stringr::str_squish(texto)
  )

# Extrair bigramas e excluir sequências com números
bigramas_antes <- textos_antes_video_sem_tempo %>%
  tidytext::unnest_tokens(
    bigrama,
    texto,
    token = "ngrams",
    n = 2
  ) %>%
  tidyr::separate(
    bigrama,
    into = c("palavra1", "palavra2"),
    sep = " ",
    remove = FALSE
  ) %>%
  dplyr::filter(
    !is.na(palavra1),
    !is.na(palavra2),
    !stringr::str_detect(palavra1, "[[:digit:]]"),
    !stringr::str_detect(palavra2, "[[:digit:]]"),
    stringr::str_detect(palavra1, "[[:alpha:]]"),
    stringr::str_detect(palavra2, "[[:alpha:]]"),
    !palavra1 %in% stop_grafico,
    !palavra2 %in% stop_grafico,
    palavra1 != palavra2
  ) %>%
  dplyr::count(bigrama, sort = TRUE) %>%
  dplyr::filter(n >= 3)

# Selecionar os 15 mais frequentes
top_bigramas_antes <- bigramas_antes %>%
  dplyr::slice_head(n = 15)

print(top_bigramas_antes)


# top 15 (mesma quantidade do grafico posterior)
top_bigramas_antes <- bigramas_antes %>%
  slice_head(n = 15)

top_bigramas_antes

######
graf_bigramas_antes <- top_bigramas_antes %>%
  ggplot(aes(x = reorder(bigrama, n), y = n)) +
  geom_col(fill = "#4C6672") +
  coord_flip() +
  theme_minimal(base_size = 12) +
  labs(
    title = "Bigramas mais frequentes na campanha de Tarcísio de Freitas",
    x = "",
    y = "Frequência"
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

graf_bigramas_antes

# Para conferir como surgem os bigramas selecionados no ranking


textos_antes_video %>%
  transmute(
    video,
    n_garantia_e = str_count(texto, regex("garantia\\s+é", ignore_case = TRUE))
  )


ocorrencias_garantia_e <- textos_antes_video %>%
  mutate(
    trecho = str_extract_all(
      texto,
      regex(".{0,80}garantia\\s+é.{0,80}", ignore_case = TRUE)
    )
  ) %>%
  unnest(trecho) %>%
  mutate(id_ocorrencia = row_number()) %>%
  select(id_ocorrencia, video, trecho)

ocorrencias_garantia_e

#-----------------------------------------------------------

# ASSOCIAÇÕES LEXICAIS — PERÍODO ANTERIOR À OPERAÇÃO ESCUDO
# ============================================================
# Regra metodológica:
# 1. Calcular lambda sobre bigramas originalmente adjacentes.
# 2. NÃO remover stopwords antes de textstat_collocations().
# 3. Excluir combinações com stopwords apenas do ranking exibido.
# 4. Preservar explicitamente "garantia é" e "é fundamental",
#    relevantes à análise discursiva.
# 5. Concordâncias de expressões maiores são analisadas à parte.

# Corpus sem compactação, para o cálculo estatístico principal
corp_assoc_original <- quanteda::corpus(
  textos_antes_video, text_field = "texto"
)
toks_assoc_original <- quanteda::tokens(
  corp_assoc_original,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>% quanteda::tokens_tolower()

# Todos os bigramas adjacentes; sem retirada prévia de tokens
assoc_bigramas <- quanteda.textstats::textstat_collocations(
  toks_assoc_original, size = 2, min_count = 3
) %>% tibble::as_tibble() %>% dplyr::arrange(dplyr::desc(lambda))

# Trigramas para verificação qualitativa, NÃO misturados ao ranking
assoc_trigramas <- quanteda.textstats::textstat_collocations(
  toks_assoc_original, size = 3, min_count = 3
) %>% tibble::as_tibble() %>% dplyr::arrange(dplyr::desc(lambda))

# Stoplist de visualização, derivada das listas de filtragem do estudo.
# 'é' é mantido intencionalmente, dada sua função nas repetições
# 'garantia é' e 'é fundamental'.
stop_grafico <- setdiff(
  unique(c(stop_remove, filtro_extra)),
  "é"
)

# A mesma regra de filtragem aplicada ao corpus posterior:
# exclusoes somente APOS o calculo, incluindo repeticoes adjacentes.
assoc_bigramas_filtrados <- assoc_bigramas %>%
  tidyr::separate(
    collocation, into = c("palavra1", "palavra2"),
    sep = " ", remove = FALSE
  ) %>%
  dplyr::filter(
    !is.na(palavra1), !is.na(palavra2),
    !palavra1 %in% stop_grafico,
    !palavra2 %in% stop_grafico,
    palavra1 != palavra2,
    is.finite(lambda), lambda > 0
  ) %>%
  dplyr::arrange(dplyr::desc(lambda))

# Dez resultados para o grafico principal do estudo.
top_assoc_filtrados <- assoc_bigramas_filtrados %>%
  dplyr::slice_head(n = 10)

print(tibble::as_tibble(top_assoc_filtrados %>%
  dplyr::select(collocation, count, lambda)), n = Inf)

# Conferencia dos termos usados na interpretacao.
termos_interesse <- c(
  "governo federal", "polícia civil", "crime organizado",
  "crimes contra", "contra patrimônio", "segurança pública",
  "polícia militar", "garantia é", "é fundamental",
  "letalidade policial", "nós temos"
)
print(tibble::as_tibble(assoc_bigramas %>%
  dplyr::filter(collocation %in% termos_interesse) %>%
  dplyr::select(collocation, count, lambda)), n = Inf)
print(tibble::as_tibble(assoc_trigramas %>%
  dplyr::filter(collocation %in% c(
    "percepção de segurança", "crimes contra patrimônio"
  )) %>%
  dplyr::select(collocation, count, lambda)), n = Inf)

# Exportação de resultados completos e filtrados
readr::write_csv(assoc_bigramas,
  "resultados/dados/tarcisio_bigramas_associacao_completos.csv")
readr::write_csv(assoc_bigramas_filtrados,
  "resultados/dados/tarcisio_bigramas_associacao_filtrados.csv")
readr::write_csv(assoc_trigramas,
  "resultados/dados/tarcisio_trigramas_associacao.csv")

# Gráfico final — lambda calculado antes da filtragem lexical
graf_assoc_filtrados <- top_assoc_filtrados %>%
  ggplot2::ggplot(ggplot2::aes(
    x = reorder(collocation, lambda), y = lambda
  )) +
  ggplot2::geom_col(fill = "#607D8B", width = 0.72) +
  ggplot2::geom_text(
    ggplot2::aes(label = sprintf("%.2f", lambda)),
    hjust = -0.2, size = 4.5
  ) +
  ggplot2::coord_flip(clip = "off") +
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(mult = c(0, 0.15))
  ) +
  ggplot2::labs(
    title = "Bigramas mais fortemente associados",
    x = NULL, y = "Força de associação (lambda)"
  ) +
  ggplot2::theme_minimal(base_size = 15) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold"),
    panel.grid.major.y = ggplot2::element_blank()
  )

print(graf_assoc_filtrados)
ggplot2::ggsave(
  "resultados/figuras/tarcisio_associacoes_filtradas.png",
  plot = graf_assoc_filtrados,
  width = 12, height = 8, units = "in", dpi = 300, bg = "white"
)

# Compatibilidade com o bloco de exportação no final do script.
# O objeto legado passa a referenciar a figura metodologicamente corrigida.
coll_antes <- assoc_bigramas
top_coll_antes <- top_assoc_filtrados
graf_coll_antes <- graf_assoc_filtrados

# Corpus compactado SOMENTE para compatibilidade com KWICs antigos.
# Não é utilizado no cálculo de lambda acima.
expressoes_fixas_kwic <- c(
  "todo mundo", "segurança pública", "polícia civil",
  "são paulo", "afinal de contas", "final contas", "crimes contra"
)
compactar_expressoes_kwic <- function(texto, expressoes) {
  for (expr in expressoes) {
    texto <- stringr::str_replace_all(
      texto, stringr::fixed(expr),
      stringr::str_replace_all(expr, " ", "_")
    )
  }
  texto
}
textos_coll_antes <- textos_antes_video %>%
  dplyr::mutate(texto = compactar_expressoes_kwic(
    texto, expressoes_fixas_kwic
  ))
corp_antes <- quanteda::corpus(textos_coll_antes, text_field = "texto")

# Verificação textual da expressão "percepção de segurança".
# Ela não deve ser apresentada como um bigrama do gráfico.
contextos_percepcao <- textos_antes_video %>%
  dplyr::mutate(texto = stringr::str_to_lower(texto)) %>%
  dplyr::filter(stringr::str_detect(
    texto, stringr::fixed("percepção de segurança")
  )) %>%
  dplyr::mutate(contexto = stringr::str_extract(
    texto, ".{0,100}percepção de segurança.{0,120}"
  )) %>%
  dplyr::select(video, contexto) %>% tibble::as_tibble()
for (i in seq_len(nrow(contextos_percepcao))) {
  cat("\n---", contextos_percepcao$video[i], "---\n")
  cat(contextos_percepcao$contexto[i], "\n")
}


# ============================================================
# CONCORDÂNCIAS (BLOCOS EXISTENTES A SEGUIR)
# ============================================================
# KWIC para cada colocação 

# crimes contra patrimônio 

# ==========================================================
# KWIC — "CRIMES CONTRA PATRIMÔNIO"
# ==========================================================
# Buscar na transcricao original, sem compactacao, incluindo
# a variante com artigo: "crimes contra o patrimônio".
toks_antes_kwic <- quanteda::tokens(
  corp_assoc_original,
  remove_punct = FALSE,
  remove_numbers = FALSE
)
kwic_patrimonio_raw <- quanteda::kwic(
  toks_antes_kwic,
  pattern = quanteda::phrase(c(
    "crimes contra patrimônio",
    "crimes contra o patrimônio"
  )),
  window = 10
)

print(kwic_patrimonio_raw)


# ----------------------------------------------------------
# Preparar concordâncias para apresentação
# ----------------------------------------------------------

kwic_patrimonio_df <- as.data.frame(kwic_patrimonio_raw) %>%
  mutate(
    pre = str_squish(pre),
    
    # desfazer a compactação somente para apresentação
    keyword = str_replace_all(keyword, "_", " "),
    keyword = str_squish(keyword),
    
    # retirar timestamps residuais
    post = str_remove_all(
      post,
      "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"
    ),
    post = str_squish(post)
  ) %>%
  filter(
    !is.na(keyword),
    keyword != ""
  )


# ----------------------------------------------------------
# Construir tabela
# ----------------------------------------------------------

tab_patrimonio <- kwic_patrimonio_df %>%
  mutate(
    linha = row_number(),
    
    fonte = as.character(quanteda::docvars(corp_assoc_original, "video")[
      match(docname, quanteda::docnames(corp_assoc_original))
    ]),
    
    concordancia = paste0(
      pre,
      " **", keyword, "** ",
      post
    )
  ) %>%
  select(
    linha,
    fonte,
    concordancia
  )


# ----------------------------------------------------------
# Formatar quadro
# ----------------------------------------------------------
library(gt)
tab_patrimonio_gt <- tab_patrimonio %>%
  gt() %>%
  fmt_markdown(
    columns = concordancia
  ) %>%
  tab_header(
    title = md("**Ocorrências de 'crimes contra (o) patrimônio'**"),
    subtitle = "Trechos extraídos automaticamente"
  ) %>%
  cols_label(
    linha = "Linha",
    fonte = "Vídeo",
    concordancia = "Concordância"
  ) %>%
  cols_width(
    linha ~ px(70),
    fonte ~ px(170),
    concordancia ~ px(950)
  ) %>%
  tab_options(
    table.width = px(1190),
    table.font.size = px(18),
    heading.title.font.size = px(24),
    heading.subtitle.font.size = px(18),
    column_labels.font.size = px(18),
    data_row.padding = px(10)
  )

tab_patrimonio_gt


# ----------------------------------------------------------
# Exportar quadro
# ----------------------------------------------------------

caminhos_edge <- c(
  "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
  "C:/Program Files/Microsoft/Edge/Application/msedge.exe"
)

file.exists(caminhos_edge)

caminhos_validos <- caminhos_edge[file.exists(caminhos_edge)]
if (length(caminhos_validos) > 0L) {
  Sys.setenv(CHROMOTE_CHROME = caminhos_validos[1])
} else {
  message("[AVISO] Edge nao localizado nos caminhos padrao. Configure CHROMOTE_CHROME para exportar PNGs do gt.")
}

Sys.getenv("CHROMOTE_CHROME")


dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

gt::gtsave(
  tab_patrimonio_gt,
  filename = "resultados/tabelas/tarcisio_kwic_crimes_patrimonio.png",
  vwidth = 1400,
  vheight = 600,
  zoom = 2
)

# governo federal 

kwic_federal <- kwic(
  tokens(corp_antes),
  pattern = phrase("governo federal"),
  window = 10
)

kwic_federal <- as.data.frame(kwic_federal) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_federal <- kwic_federal %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'governo federal'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_federal

gtsave(
  data = tabela_img_federal,
  filename = "resultados/tabelas/kwic_federal.png"
)  
  
# percepção segurança 

kwic_seguranca <- kwic(
  tokens(corp_antes),
  pattern = phrase("percepção de segurança"),
  window = 10
)

kwic_seguranca

kwic_seguranca <- as.data.frame(kwic_seguranca) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

kwic_seguranca

library(gt)
library(webshot2)

tabela_img_seguranca <- kwic_seguranca %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'percepção de segurança'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_seguranca

gtsave(
  data = tabela_img_seguranca,
  filename = "resultados/tabelas/kwic_segurança.png"
)  
  
# é fundamental   
  
kwic_fundamental <- kwic(
  tokens(corp_antes),
  pattern = phrase("é fundamental"),
  window = 10
)

kwic_fundamental

kwic_fundamental <- as.data.frame(kwic_fundamental) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_fundamental <- kwic_fundamental %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'é fundamental'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_fundamental

gtsave(
  data = tabela_img_fundamental,
  filename = "resultados/tabelas/kwic_fundamental.png"
)    

#---------------------------------------------------

# letalidade policial 

kwic_letalidade <- kwic(
  tokens(corp_antes),
  pattern = phrase("letalidade policial"),
  window = 10
)

kwic_letalidade

kwic_letalidade <- as.data.frame(kwic_letalidade) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_letalidade <- kwic_letalidade %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'letalidade policial'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_letalidade

gtsave(
  data = tabela_img_letalidade,
  filename = "resultados/tabelas/kwic_letalidade.png"
)    

#-------------------------------------------------

# crime organizado

kwic_crime <- kwic(
  tokens(corp_antes),
  pattern = phrase("crime organizado"),
  window = 10
)

kwic_crime

kwic_crime <- as.data.frame(kwic_crime) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_crime <- kwic_crime %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'crime organizado'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_crime

gtsave(
  data = tabela_img_crime,
  filename = "resultados/tabelas/kwic_crime.png"
)    

unique(kwic_crime$docname)

textos <- as.character(corp_antes)
names(textos) <- docnames(corp_antes)
if (nrow(kwic_crime) > 0L) {
  idx_crime <- match(kwic_crime$docname[1], docnames(corp_antes))
  if (!is.na(idx_crime)) cat(textos[idx_crime], "\n")
} 





# garantia 
kwic_garantia <- kwic(
  tokens(corp_antes),
  pattern = phrase("garantia é"),
  window = 10
)

kwic_garantia_final <- as.data.frame(kwic_garantia) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)
    
library(gt)
library(webshot2)

tabela_img <- kwic_garantia_final %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'garantia é'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img

gtsave(
  data = tabela_img,
  filename = "resultados/tabelas/kwic_garantia.png"
  )



unique(kwic_garantia_final$docname)

textos <- as.character(corp_antes)
names(textos) <- docnames(corp_antes)
cat(textos[kwic_garantia_final$docname[6]]) 


# crimes contra patrimônio 

kwic_crime_contra <- kwic(
  tokens(corp_assoc_original),
  pattern = phrase(c("crimes contra patrimônio", "crimes contra o patrimônio")),
  window = 10
)

kwic_crime_contra <- as.data.frame(kwic_crime_contra) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_crime_contra <- kwic_crime_contra %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'crimes contra (o) patrimônio'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_crime_contra

gtsave(
  data = tabela_img_crime_contra,
  filename = "resultados/tabelas/kwic_crime_contra.png"
)

### Para ver trecho completo

unique(kwic_crime_contra$docname)

textos <- as.character(corp_antes)
names(textos) <- docnames(corp_antes)
cat(textos[kwic_crime_contra$docname[1]]) 

# ==========================================================
# VÍDEOS DO PERÍODO "DEPOIS"

# Base por video, com rotulos efetivos de origem.
dfm_depois_docs_video <- quanteda::dfm_subset(
  dfm_tarcisio_m, video %in% c("flow", "coletiva")
)
dfm_depois_por_video <- quanteda::dfm_group(
  dfm_depois_docs_video,
  groups = quanteda::docvars(dfm_depois_docs_video, "video")
)
dfm_tarcisio_depois_video_limpo <- quanteda::dfm_remove(
  dfm_depois_por_video,
  pattern = stop_remove
)
freq_depois_video <- quanteda.textstats::textstat_frequency(
  dfm_tarcisio_depois_video_limpo,
  groups = quanteda::docnames(dfm_tarcisio_depois_video_limpo)
) %>%
  dplyr::rename(video = group)

freq_top_depois_video <- freq_depois_video %>%
  dplyr::group_by(video) %>%
  dplyr::slice_max(order_by = frequency, n = 15, with_ties = FALSE) %>%
  dplyr::ungroup()

graf_freq_depois_video <- ggplot(
  freq_top_depois_video,
  aes(x = reorder_within(feature, frequency, video), y = frequency)
) +
  geom_col(fill = "#4C6672") +
  coord_flip() +
  facet_wrap(~ video, scales = "free") +
  scale_x_reordered() +
  theme_minimal(base_size = 12) +
  labs(
    title = "Palavras mais frequentes do primeiro ano de mandato de Tarcísio de Freitas",
    subtitle = "Top 15 termos entre os vídeos selecionados",
    x = "termos",
    y = "frequência"
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

graf_freq_depois_video

kwic_operacao <- kwic(
  tokens(corp_depois),
  pattern = phrase("operação"),
  window = 10
)

kwic_operacao


kwic_operacao <- as.data.frame(kwic_operacao) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_operacao <- kwic_operacao %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'operação'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_operacao

gtsave(
  data = tabela_img_operacao,
  filename = "resultados/tabelas/kwic_operacao.png"
)    

#----------------------------------------------------------------------------------

# ==========================================================
# BIGRAMAS — CORPUS POSTERIOR (FLOW TEMATICO + COLETIVA)
# Frequencia e forca de associacao; recorte selecionado em 2023
# ==========================================================

library(dplyr)
library(tidyr)
library(tidytext)
library(quanteda)
library(quanteda.textstats)
library(ggplot2)
library(forcats)
library(readr)

# ----------------------------------------------------------
# 1. FILTROS LEXICAIS
# ----------------------------------------------------------

# Mesma lista utilizada na análise corrigida da pré-campanha.
# Não remover stopwords antes de extrair as associações.

# Reutilizar filtro_extra definido no bloco da campanha.
# Não redefinir a lista para evitar divergencias entre os periodos.
stop_grafico <- setdiff(unique(c(stop_remove, filtro_extra)), "é")

# Não compactar expressões: manter os bigramas originais.
# Não excluir automaticamente termos substantivos como
# "segurança pública", "polícia civil" ou "baixada santista".

# ==========================================================
# 2. BIGRAMAS MAIS FREQUENTES
# ==========================================================

bigramas_depois <- textos_depois_video %>%
  unnest_tokens(
    bigrama,
    texto,
    token = "ngrams",
    n = 2
  ) %>%
  separate(
    bigrama,
    into = c("palavra1", "palavra2"),
    sep = " ",
    remove = FALSE
  ) %>%
  filter(
    !is.na(palavra1),
    !is.na(palavra2),
    !palavra1 %in% stop_grafico,
    !palavra2 %in% stop_grafico,
    palavra1 != palavra2
  ) %>%
  count(bigrama, sort = TRUE) %>%
  filter(n >= 3)

top_bigramas_depois <- bigramas_depois %>%
  slice_head(n = 15)

print(top_bigramas_depois)

graf_bigramas_depois <- top_bigramas_depois %>%
  ggplot(aes(
    x = fct_reorder(bigrama, n),
    y = n
  )) +
  geom_col(fill = "#4C6672", width = 0.72) +
  coord_flip() +
  labs(
    title = "Bigramas mais frequentes no corpus posterior selecionado",
    x = NULL,
    y = "Frequência"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

print(graf_bigramas_depois)

# ==========================================================
# 3. BIGRAMAS COM MAIOR FORÇA DE ASSOCIAÇÃO
# ==========================================================

# Corpus sem compactação e sem remoção prévia de stopwords

corp_assoc_depois <- corpus(
  textos_depois_video,
  text_field = "texto"
)

toks_assoc_depois <- tokens(
  corp_assoc_depois,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>%
  tokens_tolower()

# Calcular lambda preservando a adjacência original

assoc_bigramas_depois <- textstat_collocations(
  toks_assoc_depois,
  size = 2,
  min_count = 3
) %>%
  as_tibble() %>%
  arrange(desc(lambda))

# Filtrar SOMENTE depois de calcular lambda, preservando os bigramas
# originalmente adjacentes e removendo repeticoes imediatas.
assoc_bigramas_depois_filtrados <- assoc_bigramas_depois %>%
  tidyr::separate(
    collocation, into = c("palavra1", "palavra2"),
    sep = " ", remove = FALSE
  ) %>%
  dplyr::filter(
    !is.na(palavra1), !is.na(palavra2),
    !palavra1 %in% stop_grafico,
    !palavra2 %in% stop_grafico,
    palavra1 != palavra2,
    is.finite(lambda), lambda > 0
  ) %>%
  dplyr::arrange(dplyr::desc(lambda))

top_coll_depois <- assoc_bigramas_depois_filtrados %>%
  dplyr::slice_head(n = 10)

print(tibble::as_tibble(top_coll_depois %>%
  dplyr::select(collocation, count, lambda)), n = Inf)

graf_coll_depois <- top_coll_depois %>%
  ggplot(aes(
    x = fct_reorder(collocation, lambda),
    y = lambda
  )) +
  geom_col(fill = "#607D8B", width = 0.72) +
  geom_text(
    aes(label = sprintf("%.2f", lambda)),
    hjust = -0.2,
    size = 4.5
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Associações lexicais — primeiro ano de mandato (2023)",
    x = NULL,
    y = "Força de associação (lambda)"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

print(graf_coll_depois)

# ==========================================================
# 4. EXPORTAÇÃO DOS RESULTADOS
# ==========================================================

dir.create(
  "resultados/figuras",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "resultados/figuras/tarcisio_bigramas_frequencia_depois.png",
  plot = graf_bigramas_depois,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

ggsave(
  "resultados/figuras/tarcisio_bigramas_associacao_depois.png",
  plot = graf_coll_depois,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

write_csv(
  bigramas_depois,
  "resultados/tabelas/tarcisio_bigramas_frequencia_depois.csv"
)

write_csv(
  assoc_bigramas_depois_filtrados,
  "resultados/tabelas/tarcisio_bigramas_associacao_depois.csv"
)

# kwic das colocações do período posterior  

kwic_ministerio <- kwic(
  tokens(corp_depois),
  pattern = phrase("ministério público"),
  window = 10
)

kwic_ministerio

kwic_ministerio <- as.data.frame(kwic_ministerio) %>% 
  mutate(
    pre = str_squish(pre),
    keyword = str_squish(keyword),
    post = str_remove_all(post, "\\.?\\s*\\d{2}\\s*:\\s*\\d{2}\\s*:\\s*\\d{2}"),
    post = str_squish(post),
    frase = str_squish(paste(pre, keyword, post))
  ) %>% 
  filter(
    !is.na(keyword),
    keyword != "",
    !is.na(frase),
    frase != ""
  ) %>% 
  select(docname, pre, keyword, post, frase)

library(gt)
library(webshot2)

tabela_img_ministerio <- kwic_ministerio %>% 
  gt() %>% 
  tab_header(
    title = "Ocorrências de 'ministério público'",
    subtitle = "Trechos extraídos com KWIC"
    
  )

tabela_img_ministerio

gtsave(
  data = tabela_img_ministerio,
  filename = "resultados/tabelas/kwic_ministerio.png"
)    


### Para ver trecho completo

unique(kwic_ministerio$docname)

textos_depois <- as.character(corp_depois)
names(textos_depois) <- docnames(corp_depois)
cat(textos_depois[kwic_ministerio$docname[3]]) 


#----------------------------------------------------------------



# conferir de onde vieram os matches
kwic_ministerio_df <- as.data.frame(kwic_ministerio)

kwic_ministerio_df %>%
  select(docname, pre, keyword, post)



textos_depois_tarcisio <- tibble(
  texto = c(
    as.character(flow_segpublica$texto),
    as.character(res_tarcisio_coletiva$falas_limpo$texto)
  ),
  origem = c(
    rep("flow", length(flow_segpublica$texto)),
    rep("coletiva", length(res_tarcisio_coletiva$falas_limpo$texto))
  )
) %>%
  filter(str_count(texto, "\\w+") >= 5) %>%
  mutate(docname = paste0("text", row_number()))

corp_depois_tarcisio <- corpus(
  textos_depois_tarcisio,
  text_field = "texto"
)

docnames(corp_depois_tarcisio) <- textos_depois_tarcisio$docname

kwic_ministerio <- kwic(
  tokens(corp_depois_tarcisio),
  pattern = phrase("ministério público"),
  window = 10
)

kwic_ministerio


textos_depois <- as.character(corp_depois_tarcisio)
names(textos_depois) <- docnames(corp_depois_tarcisio)


kwic_ministerio_df <- as.data.frame(kwic_ministerio)

kwic_ministerio_df %>%
  select(docname, pre, keyword, post)


doc <- kwic_ministerio_df$docname[1]

cat(textos_depois[[doc]])


doc <- kwic_ministerio_df$docname[2]

cat(textos_depois[[doc]])

writeLines(
  textos_depois[[kwic_ministerio_df$docname[1]]],
  "fala_ministerio_1.txt"
)


trechos_ministerio <- kwic_ministerio_df %>%
  distinct(docname) %>%
  mutate(
    texto_completo = textos_depois[docname],
    trecho = str_extract(
      texto_completo,
      regex(".{0,400}ministério público.{0,400}", ignore_case = TRUE)
    )
  )

print(trechos_ministerio)

# ---------------------------------------------------------------------------
  
# audiência pública

  kwic_queria <- kwic(
    tokens(corp_depois_tarcisio),
    pattern = phrase("queria senhor"),
    window = 10
  )

kwic_queria


textos_depois <- as.character(corp_depois_tarcisio)
names(textos_depois) <- docnames(corp_depois_tarcisio)


kwic_ministerio_df <- as.data.frame(kwic_ministerio)

kwic_ministerio_df %>%
  select(docname, pre, keyword, post)


doc <- kwic_ministerio_df$docname[1]

cat(textos_depois[[doc]])


doc <- kwic_ministerio_df$docname[2]

cat(textos_depois[[doc]])

writeLines(
  textos_depois[[kwic_ministerio_df$docname[1]]],
  "fala_ministerio_1.txt"
)


trechos_ministerio <- kwic_ministerio_df %>%
  distinct(docname) %>%
  mutate(
    texto_completo = textos_depois[docname],
    trecho = str_extract(
      texto_completo,
      regex(".{0,400}ministério público.{0,400}", ignore_case = TRUE)
    )
  )

print(trechos_ministerio)




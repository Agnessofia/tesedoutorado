# ============================================================
# CORPUS SOCIEDADE CIVIL — PIPELINE FINAL
# ============================================================

library(pdftools)
library(tidyverse)
library(stringr)
library(fs)
library(quanteda)
library(stm)
library(stopwords)
library(igraph)
library(ggraph)
library(gt)
library(webshot2)

# ============================================================
# 1. FUNÇÃO PARA EXTRAIR PDFs
# ============================================================

extrair_um_pdf <- function(arquivo, remover_inicio = 0, remover_fim = 0) {
  paginas <- pdf_text(arquivo)
  
  if (remover_inicio > 0) {
    paginas <- paginas[(remover_inicio + 1):length(paginas)]
  }
  
  if (remover_fim > 0) {
    paginas <- paginas[1:(length(paginas) - remover_fim)]
  }
  
  texto <- paginas %>%
    paste(collapse = " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_squish()
  
  tibble(
    arquivo = fs::path_file(arquivo),
    caminho = arquivo,
    texto = texto,
    n_paginas = length(paginas),
    n_caracteres = nchar(texto)
  )
}

# ============================================================
# 2. EXTRAIR PDFs
# ============================================================

pdf1 <- extrair_um_pdf("arquivo_pdf/relatorio_cndh.pdf") %>%
  mutate(tipo = "sociedade_civil", fonte = "cndh", ano = "2023")

pdf2 <- extrair_um_pdf("arquivo_pdf/prometeram_matar.pdf",
                       remover_inicio = 5, remover_fim = 2) %>%
  mutate(
    texto = str_remove(texto, "Agradecimentos[\\s\\S]*$"),
    tipo = "sociedade_civil",
    fonte = "prometeram_matar",
    ano = "2023"
  )

pdf3 <- extrair_um_pdf("arquivo_pdf/acp_escudo.pdf",
                       remover_fim = 1) %>%
  mutate(
    texto = str_remove(texto, "São Paulo, 04 de setembro de 2023[\\s\\S]*$"),
    tipo = "sociedade_civil",
    fonte = "acp_escudo",
    ano = "2023"
  )

corpus_sociedade_civil <- bind_rows(pdf1, pdf2, pdf3)

write_csv(corpus_sociedade_civil, "corpus_sociedade_civil.csv")

# ============================================================
# 3. DIVIDIR EM BLOCOS
# ============================================================

corpus_sociedade_civil <- read.csv("corpus_sociedade.csv")


dividir_em_blocos <- function(texto, tamanho = 1200) {
  palavras <- str_split(texto, "\\s+")[[1]]
  grupos <- ceiling(seq_along(palavras) / tamanho)
  as.character(tapply(palavras, grupos, paste, collapse = " "))
}

corpus_blocos <- corpus_sociedade_civil %>%
  mutate(blocos = purrr::map(texto, dividir_em_blocos)) %>%
  unnest_longer(blocos) %>%
  mutate(
    doc_id = paste(fonte, row_number(), sep = "_"),
    texto = blocos
  )

# ============================================================
# 4. CRIAR CORPUS QUANTEDA
# ============================================================

corp <- corpus(corpus_blocos, text_field = "texto")

# ============================================================
# ============================================================
# 5. TOKENIZAÇÃO + LIMPEZA AUTOMATIZADA (STM)
# ============================================================

limpar_texto_pdf <- function(x) {
  x %>%
    str_replace_all("\\S+@\\S+", " ") %>%              # e-mails
    str_replace_all("https?://\\S+|www\\.\\S+", " ") %>% # links
    str_replace_all("\\(?\\d{2}\\)?\\s?\\d{4,5}[- ]?\\d{4}", " ") %>% # telefones
    str_replace_all("\\bcep\\b\\s*\\d{5}[- ]?\\d{3}", " ") %>%
    str_replace_all("\\b(doc|art|inciso|parágrafo|tel|telefone|email)\\b", " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_squish()
}

corpus_blocos <- corpus_blocos %>%
  mutate(texto_limpo = limpar_texto_pdf(texto))

corp <- corpus(corpus_blocos, text_field = "texto_limpo")

stop_extra_sociedade <- c(
  # ruídos documentais/administrativos
  "doc", "docs", "art", "artigo", "inciso", "parágrafo", "ação civl", "ação_civil_pública", 
  "tel", "telefone", "email", "cep", "rua", "avenida", "ação pública", "ação_pública",
  "mezanino", "boa", "nucleo", "núcleo","prometeram matar", "prometeram_matar",
  "nucleo.dh", "nucleo.dh.defensoria.sp.def.br", "ação civil pública",
  "neste", "relatório", "neste_relatório",
  "disposto", "disposto_art", "acesso_01014-001", 
  
  # instituições ou marcas que estavam dominando como ruído
  "human", "rights", "watch", "hrw",
  "cndh",
  
  # genéricos
  "pessoas", "casos", "forma", "parte", "vista",
  "resumo", "introdução",
  
  # localização/assinaturas
  "paulo", "sp", "br", "são"
)

tokens_corpus <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE,
  remove_symbols = TRUE
) %>%
  tokens_tolower() %>%
  tokens_compound(pattern = phrase(c(
    "direitos humanos",
    "segurança pública",
    "operação escudo",
    "polícia militar",
    "polícia civil",
    "ministério público",
    "defensoria pública",
    "conselho nacional",
    "conselho nacional direitos humanos",
    "ouvidor polícia",
    "laudo necroscópico",
    "morte intervenção",
    "câmeras corporais",
    "são_vicente"
     
  ))) %>%
  tokens_remove(stopwords("pt")) %>%
  tokens_remove(stop_extra_sociedade) %>%
  tokens_remove(pattern = "\\S+@\\S+", valuetype = "regex") %>%
  tokens_remove(pattern = "https?://\\S+|www\\.\\S+", valuetype = "regex") %>%
  tokens_remove(pattern = "^[0-9]+$", valuetype = "regex") %>%
  tokens_remove(pattern = "^[a-záéíóúâêôãõç]{1,2}$", valuetype = "regex") %>%
  tokens_ngrams(n = 1:2)

# remover n-grams claramente ruins depois de criados
tokens_corpus <- tokens_remove(
  tokens_corpus,
  pattern = c(
    "*mezanino*",
    "*tel*",
    "*email*",
    "*nucleo*",
    "*art*",
    "*inciso*",
    "*disposto*",
    "*neste_relatório*",
    "*boa_mezanino*",
    "01014-001",
    "ofício_nº"
  ),
  valuetype = "glob"
)

tokens_corpus <- tokens_remove(
  tokens_corpus,
  pattern = c(
    "vii", "5o", "acesso_01014-001",
    "antes_ser", "ver"
  )
)

# ============================================================
# ESTATÍSTICAS GERAIS
# ============================================================

tokens_ttr <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE,
  remove_symbols = TRUE
) %>%
  tokens_tolower() %>%
  tokens_remove(stopwords("pt")) %>%
  tokens_remove(stop_extra_sociedade)

total_tokens <- sum(ntoken(tokens_ttr))

dfm_ttr <- dfm(tokens_ttr)

total_types <- nfeat(dfm_ttr)

ttr_total <- total_types / total_tokens

estatisticas_corpus <- tibble(
  tokens = total_tokens,
  types = total_types,
  ttr = round(ttr_total, 4)
)

print(estatisticas_corpus)

estatisticas_por_fonte <- tibble(
  doc_id = docnames(tokens_ttr),
  tokens = ntoken(tokens_ttr),
  types = ntype(tokens_ttr)
) %>%
  left_join(
    corpus_blocos %>% select(doc_id, fonte, arquivo),
    by = "doc_id"
  ) %>%
  group_by(fonte, arquivo) %>%
  summarise(
    tokens = sum(tokens),
    types = nfeat(dfm(tokens_ttr[doc_id])),
    ttr = round(types / tokens, 4),
    .groups = "drop"
  )

print(estatisticas_por_fonte)

# ============================================================
# 6. DFM + STM
# ============================================================

dfm_corpus <- dfm(tokens_corpus) %>%
  dfm_trim(min_docfreq = 3)

stm_input <- convert(dfm_corpus, to = "stm")

set.seed(123)

modelo_stm <- stm(
  documents = stm_input$documents,
  vocab = stm_input$vocab,
  K = 4,
  data = stm_input$meta,
  init.type = "Spectral"
)

labelTopics(modelo_stm, n = 10)
plot(modelo_stm, type = "summary")

# ============================================================
# 7. EVIDÊNCIAS (ANÁLISE PRINCIPAL)
# ============================================================

tokens_base <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>%
  tokens_tolower()

dfm_base <- dfm(tokens_base)

evidencia_dict <- dictionary(list(
  tecnica = c("laudo", "necropsia", "perícia", "iml"),
  visual = c("vídeo", "imagem", "filmagem", "câmera"),
  documental = c("relatório", "documento"),
  testemunhal = c("depoimento", "relato", "testemunha")
))

dfm_evidencia <- dfm_lookup(dfm_base, dictionary = evidencia_dict)

dados_por_fonte <- convert(dfm_evidencia, to = "data.frame") %>%
  bind_cols(corpus_blocos %>% select(fonte)) %>%
  pivot_longer(
    cols = -c(doc_id, fonte),
    names_to = "tipo_dado",
    values_to = "freq"
  ) %>%
  group_by(fonte, tipo_dado) %>%
  summarise(freq = sum(freq), .groups = "drop")

print(dados_por_fonte)

# ============================================================
# 8. REDE (ATORES + DADOS + AÇÕES)
# ============================================================

tokens_rede <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>%
  tokens_tolower() %>%
  tokens_remove(stopwords("pt")) %>%
  tokens_compound(pattern = phrase(c(
    "polícia militar",
    "ministério público",
    "defensoria pública",
    "human rights watch"
  )))

termos_rede <- c(
  "estado", "governo", "polícia", "polícia_militar",
  "defensoria", "ministério_público",
  "organização", "vítima", "família",
  "laudo", "necropsia", "vídeo", "imagem", "relatório",
  "denuncia", "relata", "mostra", "indica"
)

tokens_rede <- tokens_select(tokens_rede, pattern = termos_rede)

fcm_rede <- fcm(tokens_rede, context = "window", window = 6)

rede <- graph_from_adjacency_matrix(
  as.matrix(fcm_rede),
  mode = "undirected",
  weighted = TRUE,
  diag = FALSE
)

rede <- delete_edges(rede, E(rede)[weight < 2])

V(rede)$tipo <- case_when(
  V(rede)$name %in% c("laudo", "necropsia", "vídeo", "imagem", "relatório") ~ "dado",
  V(rede)$name %in% c("denuncia", "relata", "mostra", "indica") ~ "acao",
  TRUE ~ "ator"
)

V(rede)$grau <- degree(rede)

ggraph(rede, layout = "fr") +
  geom_edge_link(aes(width = weight), alpha = 0.3) +
  geom_node_point(aes(color = tipo, size = grau)) +
  geom_node_text(aes(label = name), repel = TRUE, size = 3) +
  theme_void()


# ============================================================
# 9. PESO DOS TÓPICOS NO CORPUS
# ============================================================

# Nomear os tópicos interpretativamente
nomes_topicos <- c(
  "T1_institucionalizacao_denuncia",
  "T2_materialidade_morte",
  "T3_experiencia_territorial",
  "T4_transparencia_institucional"
)

# Matriz theta: proporção de cada tópico em cada bloco
theta <- as_tibble(modelo_stm$theta)
colnames(theta) <- nomes_topicos

# Adicionar informações dos blocos
topicos_por_bloco <- corpus_blocos %>%
  select(doc_id, arquivo, fonte, ano, texto_limpo) %>%
  mutate(
    n_tokens_bloco = stringr::str_count(texto_limpo, "\\S+")
  ) %>%
  bind_cols(theta) %>%
  mutate(
    topico_predominante = nomes_topicos[max.col(across(all_of(nomes_topicos)), ties.method = "first")],
    peso_topico_predominante = pmax(!!!syms(nomes_topicos))
  )

# Peso médio dos tópicos no corpus inteiro
peso_topicos_corpus <- topicos_por_bloco %>%
  summarise(across(all_of(nomes_topicos), mean)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "topico",
    values_to = "peso_medio"
  ) %>%
  mutate(percentual = round(peso_medio * 100, 1)) %>%
  arrange(desc(peso_medio))

print(peso_topicos_corpus)

write_csv(peso_topicos_corpus, "peso_topicos_corpus.csv")
write_csv(topicos_por_bloco, "topicos_por_bloco.csv")

# ============================================================
# 10. PESO DOS TÓPICOS POR PDF / FONTE
# ============================================================

peso_topicos_por_pdf <- topicos_por_bloco %>%
  group_by(arquivo, fonte) %>%
  summarise(
    n_blocos = n(),
    n_tokens = sum(n_tokens_bloco, na.rm = TRUE),
    across(all_of(nomes_topicos), mean),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = all_of(nomes_topicos),
    names_to = "topico",
    values_to = "peso_medio"
  ) %>%
  mutate(percentual = round(peso_medio * 100, 1)) %>%
  arrange(arquivo, desc(peso_medio))

print(peso_topicos_por_pdf)

write_csv(peso_topicos_por_pdf, "peso_topicos_por_pdf.csv")

# ============================================================
# GRÁFICO — PESO GERAL DOS TÓPICOS NO CORPUS
# ============================================================
ggplot(
  peso_topicos_corpus,
  aes(
    x = reorder(topico, percentual),
    y = percentual,
    fill = topico
  )
) +
  geom_col(width = 0.65, show.legend = FALSE) +
  coord_flip() +
  
  geom_text(
    aes(label = paste0(round(percentual, 1), "%")),
    hjust = -0.1,
    size = 4.5
  ) +
  
  scale_fill_manual(values = c(
    "#5C1A33",  # vinho escuro
    "#8C3B5D",  # rosa queimado
    "#B56576",  # malva
    "#D9A5B3"   # rosa claro
  )) +
  
  labs(
    title = "Peso dos tópicos no corpus da sociedade civil",
    x = NULL,
    y = "Peso médio no corpus (%)"
  ) +
  
  ylim(0, 40) +
  
  theme_minimal(base_size = 14) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 18
    ),
    
    axis.text.y = element_text(
      size = 13,
      face = "bold"
    ),
    
    axis.text.x = element_text(size = 11),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank()
  )

#### ============================================================
###  11. KWIC — CONCORDÂNCIA
### ============================================================
###  escolher tokens limpos (SEM ngrams)

tokens_kwic <- tokens(
  corp,
  remove_punct = TRUE,
  remove_numbers = TRUE
) %>%
  tokens_tolower()

------------------------------------------------------------
###  EXEMPLO 1 — buscar "protocolo"
------------------------------------------------------------
  
  kwic_protocolo <- kwic(
    tokens_kwic,
    pattern = "protocolo",
    window = 12
  )

head(kwic_protocolo)

### ------------------------------------------------------------
###  transformar em tabela organizada
### ------------------------------------------------------------
  
  tabela_kwic_protocolo <- as_tibble(kwic_protocolo) %>%
  left_join(
    corpus_blocos %>%
      select(docname = doc_id, fonte, arquivo),
    by = "docname"
  ) %>%
  select(
    fonte,
    arquivo,
    pre,
    keyword,
    post
  )

view(tabela_kwic_protocolo)

write_csv(
  tabela_kwic_laudo,
  "kwic_laudo.csv"
)

### ============================================================
##  BUSCAS IMPORTANTES
## ============================================================
  
  kwic_necropsia <- kwic(tokens_kwic, "necropsia", window = 12)
kwic_video <- kwic(tokens_kwic, "vídeo", window = 12)
kwic_camera <- kwic(tokens_kwic, "câmera", window = 12)
kwic_policia <- kwic(tokens_kwic, "polícia", window = 12)
kwic_estado <- kwic(tokens_kwic, "estado", window = 12)
kwic_ouvidor <- kwic(tokens_kwic, "ouvidor", window = 12)


kwic_ouvidor <- kwic(
  tokens_kwic,
  pattern = "ouvidor",
  window = 12
)

head(kwic_ouvidor)

### ------------------------------------------------------------
###  transformar em tabela organizada
### ------------------------------------------------------------

tabela_kwic_protocolo <- as_tibble(kwic_protocolo) %>%
  left_join(
    corpus_blocos %>%
      select(docname = doc_id, fonte, arquivo),
    by = "docname"
  ) %>%
  select(
    fonte,
    arquivo,
    pre,
    keyword,
    post
  )

tabela_kwic_protocolo


library(gt)

# ------------------------------------------------------------
# preparar tabela
# ------------------------------------------------------------


# criar coluna de concordância
tabela_kwic_protocolo <- tabela_kwic_protocolo %>%
  mutate(
    concordancia = paste(
      pre,
      paste0("**", keyword, "**"),
      post
    )
  )

# agora formatar
tabela_kwic_protocolo <- tabela_kwic_protocolo %>%
  slice(1:12) %>%
  mutate(
    concordancia = str_wrap(concordancia, width = 90)
  )

tabela_kwic_protocolo

# ------------------------------------------------------------
# criar tabela estilizada
# ------------------------------------------------------------

tabela_protocolo <- tabela_kwic_protocolo %>%
  gt() %>%
  
  tab_header(
    title = md("** Linhas de concordância para o termo “protocolo”**"),
    subtitle = "Corpus da sociedade civil"
  ) %>%
  
  cols_label(
    fonte = "Fonte",
    arquivo = "Documento",
    concordancia = "Linha de concordância"
  ) %>%
  
  cols_width(
    fonte ~ px(120),
    arquivo ~ px(180),
    concordancia ~ px(700)
  ) %>%
  
  tab_options(
    table.font.size = 12,
    heading.title.font.size = 16,
    heading.subtitle.font.size = 12,
    data_row.padding = px(8)
  )

tabela_protocolo


# ------------------------------------------------------------
# salvar imagem
# ------------------------------------------------------------

gtsave(
  tabela_gt,
  filename = "kwic_laudo.png"
)


### ============================================================
###  12. CONSULTAR TRECHOS MAIORES DO CONTEXTO
### ============================================================
  
contexto_laudo <- as_tibble(kwic_laudo) %>%
  left_join(
    corpus_blocos %>%
      select(
        docname = doc_id,
        fonte,
        arquivo,
        texto_limpo
      ),
    by = "docname"
  )

View(contexto_laudo)

#### ============================================================
####  EXTRAIR APENAS TRECHOS MAIS LONGOS AO REDOR
#### ============================================================
  
###  Você pode extrair 400 caracteres antes/depois.

extrair_contexto <- function(texto, termo, n = 400){
  
  pos <- str_locate(texto, termo)[1]
  
  if(is.na(pos)){
    return(NA)
  }
  
  inicio <- max(pos - n, 1)
  fim <- min(pos + n, nchar(texto))
  
  str_sub(texto, inicio, fim)
}

### aplicar nos blocos

contextos_longos_laudo <- corpus_blocos %>%
  filter(str_detect(texto_limpo, "laudo")) %>%
  mutate(
    contexto = map_chr(
      texto_limpo,
      ~extrair_contexto(.x, "laudo")
    )
  ) %>%
  select(
    fonte,
    arquivo,
    contexto
  )

View(contextos_longos_laudo)

write_csv(
  contextos_longos_laudo,
  "contextos_longos_laudo.csv"
)

###============================================================
##  13. CONSULTA POR TÓPICO STM
##============================================================
  
topico1_blocos <- topicos_por_bloco %>%
  filter(
    topico_predominante ==
      "T1_institucionalizacao_denuncia"
  )

## recuperar textos do tópico

textos_topico1 <- corpus_blocos %>%
  inner_join(
    topico1_blocos %>%
      select(doc_id),
    by = "doc_id"
  )

### rodar KWIC só no tópico

corp_topico1 <- corpus(
  textos_topico1,
  text_field = "texto_limpo"
)

tokens_topico1 <- tokens(
  corp_topico1,
  remove_punct = TRUE
)

kwic_laudo_topico1 <- kwic(
  tokens_topico1,
  pattern = "protocolo",
  window = 15
)

View(kwic_laudo_topico1)

#### ============================================================
##  14. TABELA FINAL PARA A TESE
## ============================================================
  

tabela_analise <- as_tibble(kwic_laudo_topico1) %>%
  left_join(
    textos_topico1 %>%
      select(
        docname = doc_id,
        fonte,
        arquivo
      ),
    by = "docname"
  ) %>%
  mutate(
    linha = row_number(),
    concordancia = str_c(
      pre,
      " ",
      paste0("**", keyword, "**"),
      " ",
      post
    )
  ) %>%
  select(
    linha,
    fonte,
    arquivo,
    concordancia
  )


write_csv(
  tabela_analise,
  "tabela_analise_laudo_topico1.csv"
)

cols_label(
  linha = "Linha",
  fonte = "Fonte",
  arquivo = "Documento",
  concordancia = "Linha de concordância"
)


cols_width(
  linha ~ px(60),
  fonte ~ px(120),
  arquivo ~ px(180),
  concordancia ~ px(700)
)






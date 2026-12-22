############################################################
# ANÁLISE DISCURSIVA — CORPUS DE AGENTE PÚBLICO
# Versão com participante e fontes pseudonimizados
# Mesmos procedimentos analíticos da versão de trabalho
############################################################
# IDENTIFICADORES UTILIZADOS
# Participante: agente_publico
# Fontes: canal_01 e canal_02 (antes); canal_03, canal_04 e canal_05 (depois)
# Para executar, colocar os cinco documentos de entrada com os nomes abaixo
# no diretório de trabalho (os documentos originais não são modificados):
# - entrada_antes_canal_01.docx
# - entrada_antes_canal_02.docx
# - entrada_depois_canal_03.docx
# - entrada_depois_canal_04.docx
# - entrada_depois_canal_05.docx
# IMPORTANTE: a expressão MARCA_DE_PATROCINADOR no filtro de falas
# é um marcador genérico; substitua localmente pelo termo usado na
# limpeza original para reproduzir exatamente aquele critério.
# Transcrições, concordâncias e tabelas de resultados não são
# anonimizadas automaticamente por este script.

# ==========================================================
# 0) PACOTES
# ==========================================================

library(readtext)
library(stringr)
library(dplyr)
library(tibble)
library(readr)
library(tidyr)
library(purrr)
library(quanteda)
library(quanteda.textstats)
library(tidytext)
library(ggplot2)
library(gt)
library(tm)

set.seed(123)

dir.create("resultados", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/figuras", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/tabelas", showWarnings = FALSE, recursive = TRUE)
dir.create("resultados/dados", showWarnings = FALSE, recursive = TRUE)
dir.create("objetos_r", showWarnings = FALSE, recursive = TRUE)

# ==========================================================
# 1) STOPWORDS E FILTROS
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
# 1.1) FILTROS DE VISUALIZAÇÃO PARA OS DOIS PERÍODOS
# ==========================================================
# Critério padronizado para comparação entre os dois períodos.
# NÃO remover estas palavras antes de calcular lambda.
# Preservar "é" em associações potencialmente discursivas.
filtro_extra <- c(
  "não", "vai", "está", "ser", "ter", "porque",
  "coisa", "coisas", "cada", "vez", "vezes", "já", "ali",
  "vamos", "pessoa", "pessoas", "acho", "gente", "questão",
  "então", "agora", "aí"
)
stop_grafico <- setdiff(unique(c(stop_remove, filtro_extra)), "é")
# Não há compactação nem lista de exclusões temáticas no ranking lambda.

# ==========================================================
# 2) FUNÇÕES
# ==========================================================

ler_transcricao_spk <- function(path_docx, speaker_alvo) {
  
  tx <- readtext(path_docx)$text
  
  blocos <- unlist(str_split(tx, "(?=SPK_)"))
  
  tibble(bloco = blocos) %>%
    mutate(
      speaker = str_extract(bloco, "SPK_\\d+"),
      texto = str_remove(bloco, "^SPK_\\d+\\s*"),
      texto = str_squish(texto)
    ) %>%
    filter(!is.na(speaker), speaker == speaker_alvo)
}

# Remove marcações temporais internas à fala, antes das contagens.
# A separação entre documentos/turnos de fala é preservada.
limpar_timestamps <- function(x) {
  x <- stringr::str_replace_all(
    x,
    "\\b[0-9]{1,2}\\s*:\\s*[0-9]{2}(?:\\s*:\\s*[0-9]{2})?\\b",
    " "
  )
  stringr::str_squish(x)
}

limpar_falas <- function(df_falas, min_palavras = 3) {
  df_falas %>%
    mutate(texto = limpar_timestamps(texto)) %>%
    filter(
      str_count(texto, "\\w+") >= min_palavras,
      !str_detect(
        texto,
        regex("Oferecimento|Apoio cultural|Patrocínio|MARCA_DE_PATROCINADOR|Legendas", ignore_case = TRUE)
      )
    )
}

normalizar_entidades <- function(x) {
  
  x %>%
    str_replace_all(regex("\\bSão\\s+Paulo\\b", ignore_case = TRUE), "sao_paulo") %>%
    str_replace_all(regex("\\bSegurança\\s+Pública\\b", ignore_case = TRUE), "seguranca_publica") %>%
    str_replace_all(regex("\\bPolícia\\s+Civil\\b", ignore_case = TRUE), "policia_civil") %>%
    str_replace_all(regex("\\bPolícia\\s+Militar\\b", ignore_case = TRUE), "policia_militar") %>%
    str_replace_all(regex("\\bCrime\\s+Organizado\\b", ignore_case = TRUE), "crime_organizado")
}

# Expressões originais permanecem separadas no cálculo de bigramas.

montar_video <- function(path_docx, speaker_alvo, video, periodo) {
  
  ler_transcricao_spk(path_docx, speaker_alvo) %>%
    limpar_falas() %>%
    mutate(
      video = video,
      periodo = periodo
    ) %>%
    select(video, periodo, speaker, texto)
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

montar_estatisticas <- function(base_textos) {
  
  dfm_base <- fazer_dfm(base_textos$texto, remove_stopwords = FALSE)
  
  docvars(dfm_base, "video") <- base_textos$video
  docvars(dfm_base, "periodo") <- base_textos$periodo
  
  dfm_video <- dfm_group(dfm_base, groups = docvars(dfm_base, "video"))
  
  estatisticas_video <- tibble(
    video = docnames(dfm_video),
    tokens = ntoken(dfm_video),
    types = rowSums(dfm_video > 0),
    TTR = round(types / tokens, 3)
  ) %>%
    left_join(
      base_textos %>% distinct(video, periodo),
      by = "video"
    ) %>%
    select(periodo, video, tokens, types, TTR)
  
  base_periodo <- base_textos %>%
    group_by(periodo) %>%
    summarise(texto = paste(texto, collapse = " "), .groups = "drop")
  
  dfm_periodo <- fazer_dfm(base_periodo$texto, remove_stopwords = FALSE)
  
  estatisticas_periodo <- tibble(
    periodo = base_periodo$periodo,
    tokens = ntoken(dfm_periodo),
    types = rowSums(dfm_periodo > 0),
    TTR = round(types / tokens, 3)
  )
  
  dfm_total <- fazer_dfm(
    paste(base_textos$texto, collapse = " "),
    remove_stopwords = FALSE
  )
  
  estatisticas_total <- tibble(
    periodo = "total",
    video = "corpus_total",
    tokens = sum(ntoken(dfm_total)),
    types = nfeat(dfm_total),
    TTR = round(nfeat(dfm_total) / sum(ntoken(dfm_total)), 3)
  )
  
  list(
    por_video = estatisticas_video,
    por_periodo = estatisticas_periodo,
    total = estatisticas_total
  )
}

gerar_frequencia_video <- function(base_textos, periodo_alvo, titulo, arquivo_saida) {
  
  base_periodo <- base_textos %>%
    filter(periodo == periodo_alvo)
  
  dfm_freq <- fazer_dfm(base_periodo$texto, remove_stopwords = FALSE)
  docvars(dfm_freq, "video") <- base_periodo$video
  
  dfm_freq_video <- dfm_group(dfm_freq, groups = docvars(dfm_freq, "video"))
  
  dfm_freq_limpo <- dfm_remove(
    dfm_freq_video,
    pattern = unique(c(stop_remove, stop_visual)),
    valuetype = "fixed"
  )
  
  freq_video <- textstat_frequency(
    dfm_freq_limpo,
    groups = docnames(dfm_freq_limpo)
  ) %>%
    rename(video = group)
  
  freq_top <- freq_video %>%
    group_by(video) %>%
    slice_max(order_by = frequency, n = 15, with_ties = FALSE) %>%
    ungroup()
  
  graf <- ggplot(
    freq_top,
    aes(x = reorder_within(feature, frequency, video), y = frequency)
  ) +
    geom_col(fill = "#4C6672") +
    coord_flip() +
    facet_wrap(~ video, scales = "free") +
    scale_x_reordered() +
    theme_minimal(base_size = 12) +
    labs(
      title = titulo,
      subtitle = "Top 15 termos em cada vídeo",
      x = "termos",
      y = "frequência"
    ) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      panel.grid.major.y = element_blank()
    )
  
  ggsave(
    filename = arquivo_saida,
    plot = graf,
    width = 12,
    height = 8
  )
  
  list(
    tabela = freq_top,
    grafico = graf
  )
}

gerar_colocacoes <- function(base_textos, periodo_alvo, titulo, arquivo_saida, min_count = 3) {
  base_periodo <- base_textos %>%
    filter(periodo == periodo_alvo) %>%
    mutate(docname = paste0("text", row_number()),
           texto = limpar_timestamps(texto))

  # Corpus de tokens originalmente adjacentes, sem compactação.
  corp_col <- quanteda::corpus(base_periodo, text_field = "texto")
  docnames(corp_col) <- base_periodo$docname
  docvars(corp_col, "video") <- base_periodo$video
  docvars(corp_col, "periodo") <- base_periodo$periodo

  toks <- quanteda::tokens(
    corp_col, remove_punct = TRUE, remove_numbers = TRUE
  ) %>% quanteda::tokens_tolower()

  # Lambda calculado ANTES da remoção de palavras: preserva adjacência.
  coll <- quanteda.textstats::textstat_collocations(
    toks, size = 2, min_count = min_count
  ) %>% tibble::as_tibble()

  coll_refinado <- coll %>%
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

  top_coll <- coll_refinado %>% dplyr::slice_head(n = 10)

  graf <- top_coll %>%
    ggplot2::ggplot(ggplot2::aes(
      x = forcats::fct_reorder(collocation, lambda), y = lambda
    )) +
    ggplot2::geom_col(fill = "#607D8B", width = 0.72) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f", lambda)),
      hjust = -0.2, size = 4
    ) +
    ggplot2::coord_flip(clip = "off") +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.15))
    ) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::labs(
      title = titulo, x = NULL, y = "Força de associação (lambda)"
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.major.y = ggplot2::element_blank()
    )

  ggplot2::ggsave(
    arquivo_saida, plot = graf,
    width = 12, height = 8, dpi = 300, bg = "white"
  )

  list(
    base = base_periodo,
    corpus = corp_col,            # texto original para KWIC, sem compactação
    tokens = toks,                # tokens originais sem remoção de stopwords
    colocacoes_completas = coll,
    colocacoes = coll_refinado,
    top = top_coll,
    grafico = graf
  )
}

# Frequência de bigramas originalmente adjacentes; não compactar expressões.
gerar_bigramas_frequentes <- function(base_textos, periodo_alvo, arquivo_saida, min_count = 3) {
  dados <- base_textos %>%
    filter(periodo == periodo_alvo) %>%
    mutate(texto = limpar_timestamps(texto)) %>%
    tidytext::unnest_tokens(bigrama, texto, token = "ngrams", n = 2) %>%
    tidyr::separate(
      bigrama, into = c("palavra1", "palavra2"),
      sep = " ", remove = FALSE
    ) %>%
    filter(
      !is.na(palavra1), !is.na(palavra2),
      stringr::str_detect(palavra1, "[[:alpha:]]"),
      stringr::str_detect(palavra2, "[[:alpha:]]"),
      !stringr::str_detect(palavra1, "[[:digit:]]"),
      !stringr::str_detect(palavra2, "[[:digit:]]"),
      !palavra1 %in% stop_grafico,
      !palavra2 %in% stop_grafico,
      palavra1 != palavra2
    ) %>%
    count(bigrama, sort = TRUE) %>%
    filter(n >= min_count)

  top <- dados %>% slice_head(n = 15)
  graf <- top %>%
    ggplot(aes(x = forcats::fct_reorder(bigrama, n), y = n)) +
    geom_col(fill = "#4C6672", width = 0.72) +
    coord_flip() +
    theme_minimal(base_size = 14) +
    labs(
      title = paste0("Bigramas mais frequentes: período ", periodo_alvo),
      x = NULL, y = "Frequência"
    ) +
    theme(panel.grid.major.y = element_blank())
  ggsave(arquivo_saida, plot = graf, width = 12, height = 8, dpi = 300, bg = "white")
  list(tabela = dados, top = top, grafico = graf)
}

extrair_trechos_longos <- function(colocacao, corpus_obj, janela = 800) {
  
  textos_vec <- as.character(corpus_obj)
  names(textos_vec) <- docnames(corpus_obj)
  
  meta <- tibble(
    docname = docnames(corpus_obj),
    video = docvars(corpus_obj, "video"),
    periodo = docvars(corpus_obj, "periodo")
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
    select(periodo, video, docname, ocorrencia, trecho)
}


# ==========================================================
# 2.1) CONCORDÂNCIAS — correspondência exata no texto original
# ==========================================================
# Diferente do script de maio, não inserir "de/do/da" automaticamente
# entre os termos. Uma variante é uma consulta distinta.
extrair_concordancias_df <- function(corpus_obj, colocacao, janela = 180,
                                     destacar = FALSE) {
  textos_vec <- as.character(corpus_obj)
  names(textos_vec) <- quanteda::docnames(corpus_obj)
  meta <- tibble::tibble(
    docname = quanteda::docnames(corpus_obj),
    video = quanteda::docvars(corpus_obj, "video"),
    periodo = quanteda::docvars(corpus_obj, "periodo")
  )

  # Expressões fornecidas pelo pesquisador (sem compactar ou remover artigo).
  termos <- stringr::str_split(
    stringr::str_squish(stringr::str_replace_all(colocacao, "_", " ")),
    "\\s+"
  )[[1]]
  padrao_regex <- stringr::regex(
    paste0("\\b", paste(termos, collapse = "\\s+"), "\\b"),
    ignore_case = TRUE
  )

  resultados <- purrr::map_dfr(names(textos_vec), function(doc) {
    txt <- limpar_timestamps(textos_vec[[doc]])
    pos <- stringr::str_locate_all(txt, padrao_regex)[[1]]
    if (nrow(pos) == 0L) return(NULL)
    purrr::map_dfr(seq_len(nrow(pos)), function(i) {
      ini <- pos[i, 1]; fim <- pos[i, 2]
      antes <- stringr::str_sub(txt, max(1L, ini - janela), ini - 1L)
      trecho <- stringr::str_sub(txt, ini, fim)
      depois <- stringr::str_sub(txt, fim + 1L, min(nchar(txt), fim + janela))
      if (ini - janela > 1L)
        antes <- stringr::str_replace(antes, "^\\S*\\s+", "")
      if (fim + janela < nchar(txt))
        depois <- stringr::str_replace(depois, "\\s+\\S*$", "")
      if (destacar) trecho <- paste0("**", trecho, "**")
      tibble::tibble(docname = doc,
                     concordancia = stringr::str_squish(paste(antes, trecho, depois)))
    })
  })

  if (nrow(resultados) == 0L) {
    return(tibble::tibble(
      linha = integer(), periodo = character(),
      video = character(), concordancia = character()
    ))
  }
  resultados %>%
    left_join(meta, by = "docname") %>%
    mutate(linha = row_number()) %>%
    select(linha, periodo, video, concordancia)
}

criar_tabela_concordancia <- function(corpus_obj, colocacao,
                                     titulo = NULL, janela = 180) {
  if (is.null(titulo)) titulo <- paste0("Ocorrências de '", colocacao, "'")
  dados <- extrair_concordancias_df(
    corpus_obj, colocacao, janela = janela, destacar = TRUE
  )
  if (nrow(dados) == 0L)
    return(gt::gt(tibble::tibble(Mensagem = "Nenhuma ocorrência encontrada.")) %>%
             gt::tab_header(title = titulo))

  dados %>%
    gt::gt() %>%
    gt::fmt_markdown(columns = concordancia) %>%
    gt::tab_header(title = titulo, subtitle = "Trechos extraídos automaticamente") %>%
    gt::cols_label(
      linha = "Linha", periodo = "Período", video = "Vídeo",
      concordancia = "Concordância"
    ) %>%
    gt::cols_width(
      linha ~ gt::px(90), periodo ~ gt::px(180),
      video ~ gt::px(260), concordancia ~ gt::px(2200)
    ) %>%
    gt::tab_options(
      table.font.names = "Arial", table.font.size = gt::px(26),
      data_row.padding = gt::px(14),
      heading.title.font.size = gt::px(34),
      heading.subtitle.font.size = gt::px(22),
      table.width = gt::px(2800)
    )
}

salvar_tabela_concordancia <- function(
    tabela_gt, arquivo_saida, vwidth = 3200,
    vheight = 4200, zoom = 3
) {
  # PNG requer Chromium/Edge configurado. Falha no PNG não interrompe
  # as análises: em seu lugar é salvo HTML no mesmo diretório.
  tryCatch(
    gt::gtsave(
      tabela_gt, filename = arquivo_saida,
      vwidth = vwidth, vheight = vheight, zoom = zoom
    ),
    error = function(e) {
      arquivo_html <- sub("\\.png$", ".html", arquivo_saida, ignore.case = TRUE)
      message("[AVISO] PNG não exportado: ", conditionMessage(e))
      message("[INFO] Exportando HTML em: ", arquivo_html)
      gt::gtsave(tabela_gt, filename = arquivo_html)
    }
  )
}

# ==========================================================
# 3) MONTAR CORPUS AGENTE_PUBLICO
# ==========================================================

# Códigos de falante (SPK) preservados; confira sua correspondência com as transcrições.
arquivos_entrada <- c(
  "entrada_antes_canal_01.docx", "entrada_antes_canal_02.docx",
  "entrada_depois_canal_03.docx", "entrada_depois_canal_04.docx",
  "entrada_depois_canal_05.docx"
)
ausentes <- arquivos_entrada[!file.exists(arquivos_entrada)]
if (length(ausentes) > 0L) {
  stop("Arquivos de transcrição não encontrados em getwd(): ",
       paste(ausentes, collapse = ", "))
}

agente_publico_antes <- bind_rows(
  montar_video(
    path_docx = "entrada_antes_canal_01.docx",
    speaker_alvo = "SPK_3",
    video = "canal_01",
    periodo = "antes"
  ),
  montar_video(
    path_docx = "entrada_antes_canal_02.docx",
    speaker_alvo = "SPK_1",
    video = "canal_02",
    periodo = "antes"
  )
)


agente_publico_depois <- bind_rows(
  montar_video(
    path_docx = "entrada_depois_canal_03.docx",
    speaker_alvo = "SPK_1",
    video = "canal_03",
    periodo = "depois"
  ),
  montar_video(
    path_docx = "entrada_depois_canal_04.docx",
    speaker_alvo = "SPK_2",
    video = "canal_04",
    periodo = "depois"
  ),
  montar_video(
    path_docx = "entrada_depois_canal_05.docx",
    speaker_alvo = "SPK_3",
    video = "canal_05",
    periodo = "depois"
  )
)

agente_publico_corpus <- bind_rows(
  agente_publico_antes,
  agente_publico_depois
) %>%
  filter(str_count(texto, "\\w+") >= 5) %>%
  mutate(
    id = row_number(),
    docname = paste0("text", id),
    texto = str_squish(texto)
  )

write_csv(agente_publico_corpus, "resultados/agente_publico_corpus_final.csv")

# ==========================================================
# 4) ESTATÍSTICAS TÉCNICAS
# ==========================================================

estatisticas_agente_publico <- montar_estatisticas(agente_publico_corpus)

estatisticas_agente_publico_por_video <- estatisticas_agente_publico$por_video
estatisticas_agente_publico_por_periodo <- estatisticas_agente_publico$por_periodo
estatisticas_agente_publico_total <- estatisticas_agente_publico$total

write_csv(estatisticas_agente_publico_por_video, "resultados/agente_publico_estatisticas_por_video.csv")
write_csv(estatisticas_agente_publico_por_periodo, "resultados/agente_publico_estatisticas_por_periodo.csv")
write_csv(estatisticas_agente_publico_total, "resultados/agente_publico_estatisticas_total.csv")

estatisticas_agente_publico_resumo <- bind_rows(
  estatisticas_agente_publico_por_periodo %>%
    mutate(video = paste0("periodo_", periodo)) %>%
    select(periodo, video, tokens, types, TTR),
  estatisticas_agente_publico_total
)

write_csv(estatisticas_agente_publico_resumo, "resultados/agente_publico_estatisticas_resumo_periodos_total.csv")

estatisticas_agente_publico_por_video
estatisticas_agente_publico_por_periodo
estatisticas_agente_publico_total
estatisticas_agente_publico_resumo

# ==========================================================
# 5) FREQUÊNCIA — ANTES E DEPOIS
# ==========================================================

freq_agente_publico_antes <- gerar_frequencia_video(
  base_textos = agente_publico_corpus,
  periodo_alvo = "antes",
  titulo = "Palavras mais frequentes no período anterior",
  arquivo_saida = "resultados/agente_publico_freq_antes_video.png"
)

freq_agente_publico_depois <- gerar_frequencia_video(
  base_textos = agente_publico_corpus,
  periodo_alvo = "depois",
  titulo = "Palavras mais frequentes no período posterior",
  arquivo_saida = "resultados/agente_publico_freq_depois_video.png"
)

write_csv(freq_agente_publico_antes$tabela, "resultados/agente_publico_freq_antes_video.csv")
write_csv(freq_agente_publico_depois$tabela, "resultados/agente_publico_freq_depois_video.csv")

freq_agente_publico_antes$grafico
freq_agente_publico_depois$grafico

# ==========================================================
# 5.1) BIGRAMAS MAIS FREQUENTES — ANTES E DEPOIS
# ==========================================================
bigramas_agente_publico_antes <- gerar_bigramas_frequentes(
  agente_publico_corpus, "antes", "resultados/figuras/agente_publico_bigramas_frequencia_antes.png"
)
bigramas_agente_publico_depois <- gerar_bigramas_frequentes(
  agente_publico_corpus, "depois", "resultados/figuras/agente_publico_bigramas_frequencia_depois.png"
)
readr::write_csv(bigramas_agente_publico_antes$tabela,
                 "resultados/dados/agente_publico_bigramas_frequencia_antes.csv")
readr::write_csv(bigramas_agente_publico_depois$tabela,
                 "resultados/dados/agente_publico_bigramas_frequencia_depois.csv")

# ==========================================================
# 6) COLOCAÇÕES — ANTES E DEPOIS
# ==========================================================

coll_agente_publico_antes <- gerar_colocacoes(
  base_textos = agente_publico_corpus,
  periodo_alvo = "antes",
  titulo = "Colocações mais fortes no período anterior",
  arquivo_saida = "resultados/agente_publico_collocations_antes.png",
  min_count = 3
)

coll_agente_publico_depois <- gerar_colocacoes(
  base_textos = agente_publico_corpus,
  periodo_alvo = "depois",
  titulo = "Colocações mais fortes no período posterior",
  arquivo_saida = "resultados/agente_publico_collocations_depois.png",
  min_count = 3
)

write_csv(coll_agente_publico_antes$top, "resultados/agente_publico_top_collocations_antes.csv")
write_csv(coll_agente_publico_depois$top, "resultados/agente_publico_top_collocations_depois.csv")

write_csv(coll_agente_publico_antes$colocacoes_completas,
          "resultados/dados/agente_publico_collocations_antes_completas.csv")
write_csv(coll_agente_publico_depois$colocacoes_completas,
          "resultados/dados/agente_publico_collocations_depois_completas.csv")
write_csv(coll_agente_publico_antes$colocacoes,
          "resultados/dados/agente_publico_collocations_antes_filtradas.csv")
write_csv(coll_agente_publico_depois$colocacoes,
          "resultados/dados/agente_publico_collocations_depois_filtradas.csv")


# Exibir os gráficos de colocações mais fortemente associadas
coll_agente_publico_antes$grafico
coll_agente_publico_depois$grafico

# As duas figuras já foram exportadas em gerar_colocacoes().

# ==========================================================
# 7) TABELAS KWIC / CONCORDÂNCIA FORMATADAS
# ==========================================================
# As tabelas abaixo usam a função criar_tabela_concordancia().
# Elas geram uma tabela com:
# Linha | Período | Vídeo | Concordância
#
# A expressão encontrada aparece em negrito na coluna Concordância.
# Não há coluna de colocação nem força de associação na tabela.
#
# Para trocar a expressão, altere apenas o argumento colocacao.

# ----------------------------------------------------------
# Exemplo 1 — antes: crime organizado
# ----------------------------------------------------------

tabela_crime_organizado_antes <- criar_tabela_concordancia(
  corpus_obj = coll_agente_publico_antes$corpus,
  colocacao = "crime organizado",
  titulo = "Ocorrências de 'crime organizado' — período anterior",
  janela = 180
)

tabela_crime_organizado_antes

salvar_tabela_concordancia(
  tabela_gt = tabela_crime_organizado_antes,
  arquivo_saida = "resultados/kwic_crime_organizado_antes.png"
)

concordancias_crime_organizado_antes <- extrair_concordancias_df(
  corpus_obj = coll_agente_publico_antes$corpus,
  colocacao = "crime organizado",
  janela = 180
)

write_csv(
  concordancias_crime_organizado_antes,
  "resultados/kwic_crime_organizado_antes.csv"
)

# ----------------------------------------------------------
# Exemplo 2 — depois: crime organizado
# ----------------------------------------------------------

tabela_crime_organizado_depois <- criar_tabela_concordancia(
  corpus_obj = coll_agente_publico_depois$corpus,
  colocacao = "crime organizado",
  titulo = "Ocorrências de 'crime organizado' — período posterior",
  janela = 180
)

tabela_crime_organizado_depois

salvar_tabela_concordancia(
  tabela_gt = tabela_crime_organizado_depois,
  arquivo_saida = "resultados/kwic_crime_organizado_depois.png"
)

concordancias_crime_organizado_depois <- extrair_concordancias_df(
  corpus_obj = coll_agente_publico_depois$corpus,
  colocacao = "crime organizado",
  janela = 180
)

write_csv(
  concordancias_crime_organizado_depois,
  "resultados/kwic_crime_organizado_depois.csv"
)

# ----------------------------------------------------------
# Modelo para novas tabelas
# ----------------------------------------------------------
# Copie e troque a colocação.
#
# tabela_exemplo <- criar_tabela_concordancia(
#   corpus_obj = coll_agente_publico_depois$corpus,
#   colocacao = "expressao de interesse",
#   titulo = "Ocorrências de 'expressao de interesse' — período posterior",
#   janela = 180
# )
#
# tabela_exemplo
#
# salvar_tabela_concordancia(
#   tabela_gt = tabela_exemplo,
#   arquivo_saida = "resultados/kwic_expressao_de_interesse_depois.png"
# )
#
# concordancias_exemplo <- extrair_concordancias_df(
#   corpus_obj = coll_agente_publico_depois$corpus,
#   colocacao = "expressao de interesse",
#   janela = 180
# )
#
# write_csv(
#   concordancias_exemplo,
#   "resultados/kwic_expressao_de_interesse_depois.csv"
# )

# ==========================================================
# 8) SALVAR OBJETOS
# ==========================================================

saveRDS(agente_publico_corpus, "objetos_r/agente_publico_corpus_final.rds")
saveRDS(estatisticas_agente_publico, "objetos_r/agente_publico_estatisticas.rds")
saveRDS(freq_agente_publico_antes, "objetos_r/agente_publico_freq_antes.rds")
saveRDS(freq_agente_publico_depois, "objetos_r/agente_publico_freq_depois.rds")
saveRDS(coll_agente_publico_antes, "objetos_r/agente_publico_coll_antes.rds")
saveRDS(coll_agente_publico_depois, "objetos_r/agente_publico_coll_depois.rds")

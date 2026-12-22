# ============================================================================
# CORPUS JORNALÍSTICO — SCRIPT CONSOLIDADO (VERSÃO PSEUDONIMIZADA)
# Representações da segurança pública na cobertura do evento focal
# Base: revisão técnica de diferentes versões de um mesmo roteiro de pesquisa.
# ============================================================================
# ATENÇÃO METODOLÓGICA
# - Este arquivo consolida o pipeline e corrige falhas de alinhamento e sintaxe.
# - K = 4, set.seed(123), init.type = "Spectral", min_docfreq = 3 e
#   min_termfreq = 8 preservam a parametrização do rascunho de setembro.
# - A ordem e a interpretação dos tópicos precisam ser confrontadas com
#   labelTopics(modelo_imp) e com os resultados efetivamente usados na tese.
# - As redes e análises lexicais suplementares vêm da versão histórica de maio;
#   estão explicitamente separadas do conjunto principal de figuras.
# - Os resultados são produzidos pelo CSV original, que NÃO acompanha o script.
# ============================================================================

# 0. PACOTES E CAMINHOS -------------------------------------------------------
pacotes_necessarios <- c(
  "dplyr", "tidyr", "tibble", "readr", "stringr", "purrr", "lubridate",
  "quanteda", "quanteda.textstats", "stm", "stopwords", "ggplot2", "scales"
)
faltando <- pacotes_necessarios[
  !vapply(pacotes_necessarios, requireNamespace, logical(1), quietly = TRUE)
]
if (length(faltando)) {
  stop(
    "Instale os pacotes necessários: install.packages(c(",
    paste(sprintf('"%s"', faltando), collapse = ", "), "))"
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(readr)
  library(stringr)
  library(purrr)
  library(lubridate)
  library(quanteda)
  library(quanteda.textstats)
  library(stm)
  library(ggplot2)
})

set.seed(123)

# CONFIGURAÇÃO PRIVADA (não depositar no repositório):
# Estes parâmetros permitem reproduzir filtros sobre nomes próprios sem
# publicar aqui a identidade dos participantes, fontes ou do evento.
# Exemplo de configuração local, somente no seu RStudio:
# options(redu.imprensa.termos_exclusao_stm = c("<termo_privado>"))
# options(redu.imprensa.expressoes_compostas = c("<expressao_privada>"))
# options(redu.imprensa.nomes_agente = c("<nome_privado>"))
# options(redu.imprensa.nomes_organizacoes = c("<entidade_privada>"))
# options(redu.imprensa.termos_kwic_evento = c("<termo_tokenizado>"))
# Todos são opcionais para rodar a versão pública, mas sua ausência pode
# alterar a reprodutibilidade numérica em relação à execução original.
TERMOS_EXCLUSAO_STM <- as.character(getOption(
  "redu.imprensa.termos_exclusao_stm", character()
))
EXPRESSOES_COMPOSTAS_PRIVADAS <- as.character(getOption(
  "redu.imprensa.expressoes_compostas", character()
))
NOMES_AGENTE <- as.character(getOption(
  "redu.imprensa.nomes_agente", character()
))
NOMES_ORGANIZACOES <- as.character(getOption(
  "redu.imprensa.nomes_organizacoes", character()
))
TERMOS_KWIC_EVENTO <- as.character(getOption(
  "redu.imprensa.termos_kwic_evento", character()
))

ARQUIVO_ENTRADA <- getOption("redu.imprensa.arquivo_entrada", "corpus_imprensa.csv")
PASTA_SAIDA <- "resultados_imprensa"
PASTA_DADOS <- file.path(PASTA_SAIDA, "dados")
PASTA_TABELAS <- file.path(PASTA_SAIDA, "tabelas")
PASTA_FIGURAS <- file.path(PASTA_SAIDA, "figuras")
PASTA_KWIC <- file.path(PASTA_SAIDA, "kwic")
PASTA_REDES <- file.path(PASTA_SAIDA, "redes")
PASTA_OBJETOS <- file.path(PASTA_SAIDA, "objetos")
for (pasta in c(PASTA_SAIDA, PASTA_DADOS, PASTA_TABELAS,
                PASTA_FIGURAS, PASTA_KWIC, PASTA_REDES, PASTA_OBJETOS)) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
}

salvar_figura <- function(grafico, nome, largura = 11, altura = 7) {
  print(grafico)
  ggplot2::ggsave(
    filename = file.path(PASTA_FIGURAS, nome),
    plot = grafico, width = largura, height = altura, dpi = 300,
    bg = "white", limitsize = FALSE
  )
}

# 1. CORPUS E METADADOS -------------------------------------------------------
if (!file.exists(ARQUIVO_ENTRADA)) {
  stop("Arquivo de entrada não encontrado: ", ARQUIVO_ENTRADA,
       ". Pasta atual: ", getwd())
}

bruto <- readr::read_csv(
  ARQUIVO_ENTRADA,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)

obter_coluna <- function(base, candidatos, obrigatoria = TRUE) {
  achadas <- candidatos[candidatos %in% names(base)]
  if (!length(achadas)) {
    if (obrigatoria) {
      stop("Coluna obrigatória ausente. Esperada: ",
           paste(candidatos, collapse = " ou "),
           ". Encontradas: ", paste(names(base), collapse = ", "))
    }
    return(rep(NA_character_, nrow(base)))
  }
  as.character(base[[achadas[1]]])
}

texto_data <- obter_coluna(bruto, "data")
data_dmy <- suppressWarnings(lubridate::dmy(texto_data, quiet = TRUE))
data_ymd <- suppressWarnings(lubridate::ymd(texto_data, quiet = TRUE))
data_final <- dplyr::coalesce(data_dmy, data_ymd)

corpus_imprensa <- tibble::tibble(
  titulo = obter_coluna(bruto, c("título", "titulo")),
  texto = obter_coluna(bruto, "texto"),
  veiculo = obter_coluna(bruto, c("veículo", "veiculo")),
  data = data_final,
  link = obter_coluna(bruto, c("link", "url"), obrigatoria = FALSE)
) %>%
  mutate(
    titulo = replace_na(titulo, ""),
    texto = replace_na(texto, ""),
    veiculo = str_squish(replace_na(veiculo, "Não informado")),
    texto_completo = str_squish(paste(titulo, texto))
  ) %>%
  filter(nzchar(texto_completo)) %>%
  mutate(doc_id = paste0("mat_", row_number())) %>%
  select(doc_id, veiculo, data, titulo, link, texto, texto_completo)

# Substitui os nomes dos veículos por identificadores estáveis dentro desta base.
# O mapeamento nominal não é exportado nem incluído no script depositado.
# Não altera a tokenização do texto jornalístico nem os atributos do STM.
veiculos_identificados <- sort(unique(corpus_imprensa$veiculo))
if (!all(grepl("^veiculo_[0-9]+$", veiculos_identificados))) {
  corpus_imprensa <- corpus_imprensa %>%
    mutate(veiculo = sprintf("veiculo_%02d", match(veiculo, veiculos_identificados)))
}
rm(veiculos_identificados)

if (!nrow(corpus_imprensa)) stop("O corpus não contém matérias com texto.")
if (anyNA(corpus_imprensa$data)) {
  warning(sum(is.na(corpus_imprensa$data)),
          " matéria(s) sem data válida; serão omitidas da evolução temporal.")
}
stopifnot(!anyDuplicated(corpus_imprensa$doc_id))
cat("Matérias no corpus:", nrow(corpus_imprensa), "\n")
print(corpus_imprensa %>% count(veiculo, name = "n_materias"))
readr::write_csv(
  corpus_imprensa %>% select(doc_id, veiculo, data),
  file.path(PASTA_DADOS, "imprensa_metadados.csv")
)

corp_imp <- quanteda::corpus(
  corpus_imprensa, text_field = "texto_completo", docid_field = "doc_id"
)

# 2. TOKENIZAÇÃO PARA STM (PROC. HISTÓRICO) -----------------------------------
stopwords_imprensa <- unique(c(
  stopwords::stopwords("pt"),
  "disse", "afirmou", "segundo", "ainda", "após", "antes",
  "durante", "informou", "declarou", "relatou", "ontem", "hoje",
  "sexta", "sábado", "domingo", "segunda", "terça", "quarta", "quinta",
  "caso", "casos", "pessoas", "parte", "ano", "anos", "dia", "dias",
  "homem", "mulher", "pessoa", "foto", "reprodução", "arquivo",
  "divulgação", "paulo", "são", "sp", "brasil"
))

# Remoções adicionais do rascunho (aplicadas só ao STM, não à análise de atores).
nomes_contextuais_stm <- unique(c(
  "vídeo", "segundo", "após", TERMOS_EXCLUSAO_STM
))

expressoes_stm <- unique(c(
  "polícia militar", "segurança pública", "direitos humanos",
  "ministério público", "defensoria pública",
  "baixada santista", "são paulo", EXPRESSOES_COMPOSTAS_PRIVADAS
))

tokens_imp <- quanteda::tokens(
  corp_imp, remove_punct = TRUE,
  remove_numbers = TRUE, remove_symbols = TRUE
) %>%
  quanteda::tokens_tolower() %>%
  quanteda::tokens_compound(pattern = quanteda::phrase(expressoes_stm)) %>%
  quanteda::tokens_remove(pattern = stopwords_imprensa, valuetype = "fixed") %>%
  quanteda::tokens_remove(pattern = nomes_contextuais_stm, valuetype = "fixed") %>%
  quanteda::tokens_remove(pattern = "^[0-9]+$", valuetype = "regex") %>%
  quanteda::tokens_remove(pattern = "^[a-z0-9]{1,3}$", valuetype = "regex")

# 3. TAMANHO DO CORPUS POR VEÍCULO -------------------------------------------
# Tokens/types calculados sobre a representação filtrada usada no STM.
dfm_imp_sem_trim <- quanteda::dfm(tokens_imp)
contagem_por_materia <- tibble(
  doc_id = quanteda::docnames(dfm_imp_sem_trim),
  tokens = as.integer(quanteda::ntoken(dfm_imp_sem_trim))
) %>%
  left_join(corpus_imprensa %>% select(doc_id, veiculo), by = "doc_id")

matriz_por_veiculo <- quanteda::dfm_group(
  dfm_imp_sem_trim, groups = corpus_imprensa$veiculo
)
types_veiculo <- tibble(
  veiculo = quanteda::docnames(matriz_por_veiculo),
  types = as.integer(rowSums(matriz_por_veiculo > 0))
)
tamanho_corpus_veiculo <- corpus_imprensa %>%
  count(veiculo, name = "n_materias") %>%
  left_join(
    contagem_por_materia %>% group_by(veiculo) %>%
      summarise(tokens = sum(tokens), .groups = "drop"),
    by = "veiculo"
  ) %>%
  left_join(types_veiculo, by = "veiculo") %>%
  mutate(TTR = if_else(tokens > 0, round(types / tokens, 4), NA_real_))
print(tamanho_corpus_veiculo)
readr::write_csv(
  tamanho_corpus_veiculo,
  file.path(PASTA_TABELAS, "imprensa_tamanho_corpus_por_veiculo.csv")
)

# 4. DFM E STM (K = 4) --------------------------------------------------------
dfm_imp <- quanteda::dfm_trim(
  dfm_imp_sem_trim, min_docfreq = 3, min_termfreq = 8
)
dfm_imp <- dfm_imp[quanteda::ntoken(dfm_imp) > 0, ]
if (quanteda::ndoc(dfm_imp) < 5 || quanteda::nfeat(dfm_imp) < 4) {
  stop("DFM após filtragem insuficiente para STM(K=4). ",
       "Confira os textos e os filtros min_docfreq/min_termfreq.")
}
cat("Documentos após dfm_trim:", quanteda::ndoc(dfm_imp),
    "| Termos:", quanteda::nfeat(dfm_imp), "\n")

metadados_modelo <- tibble(doc_id = quanteda::docnames(dfm_imp)) %>%
  left_join(
    corpus_imprensa %>% select(doc_id, veiculo, data, titulo, link),
    by = "doc_id"
  )
if (anyNA(metadados_modelo$veiculo)) {
  stop("Falha no alinhamento dos metadados com o DFM do modelo.")
}

stm_imp_input <- quanteda::convert(dfm_imp, to = "stm")
set.seed(123)
modelo_imp <- stm::stm(
  documents = stm_imp_input$documents,
  vocab = stm_imp_input$vocab,
  K = 4,
  data = as.data.frame(metadados_modelo),
  init.type = "Spectral"
)
cat("\n--- TÓPICOS: PALAVRAS INDICATIVAS ---\n")
print(stm::labelTopics(modelo_imp, n = 12))
writeLines(
  capture.output(stm::labelTopics(modelo_imp, n = 12)),
  file.path(PASTA_TABELAS, "imprensa_stm_palavras_topicos.txt")
)
saveRDS(modelo_imp, file.path(PASTA_OBJETOS, "modelo_stm_imprensa_k4.rds"))
saveRDS(dfm_imp, file.path(PASTA_OBJETOS, "dfm_stm_imprensa.rds"))

# 5. INTERPRETAÇÃO DOS QUATRO TÓPICOS ----------------------------------------
# RÓTULOS DA SEÇÃO FINAL DO RASCUNHO DE SETEMBRO.
# O início do mesmo rascunho apresenta outra correspondência T1–T4.
# Conferir com as palavras de labelTopics e com a versão defendida da tese.
rotulos_topicos <- c(
  "T1" = "Mediação institucional da denúncia de violência do Estado",
  "T2" = "Testemunhos da violência do Estado",
  "T3" = "Criminalização de pessoas e territórios",
  "T4" = "Disputas de versões sobre a violência"
)
rotulos_curtos <- c(
  "T1" = "T1 – Mediação institucional",
  "T2" = "T2 – Testemunhos",
  "T3" = "T3 – Criminalização",
  "T4" = "T4 – Disputa de versões"
)
cores_topicos <- c(
  "T1" = "#2C3E50", "T2" = "#27AE60",
  "T3" = "#C0392B", "T4" = "#8E44AD"
)

if (nrow(modelo_imp$theta) != nrow(metadados_modelo)) {
  stop("STM e metadados têm dimensões divergentes: não combinar linhas.")
}
theta_imp <- tibble::as_tibble(modelo_imp$theta, .name_repair = "minimal")
names(theta_imp) <- paste0("topico_", seq_len(ncol(theta_imp)))

topicos_imp <- dplyr::bind_cols(metadados_modelo, theta_imp) %>%
  mutate(
    topico_dominante = paste0(
      "T", max.col(as.matrix(theta_imp), ties.method = "first")
    )
  )
readr::write_csv(topicos_imp,
  file.path(PASTA_TABELAS, "imprensa_topicos_por_materia.csv"))

proporcoes <- colMeans(modelo_imp$theta)
df_topics_imp <- tibble(
  topico = paste0("T", seq_along(proporcoes)),
  proporcao = as.numeric(proporcoes)
) %>%
  mutate(
    regime_discursivo = unname(rotulos_topicos[topico]),
    label_curto = unname(rotulos_curtos[topico]),
    percentual = scales::percent(proporcao, accuracy = 0.1)
  )
readr::write_csv(
  df_topics_imp, file.path(PASTA_TABELAS, "imprensa_resumo_topicos.csv")
)

grafico_topicos_imp_final <- ggplot(
  df_topics_imp,
  aes(x = proporcao, y = reorder(label_curto, proporcao), fill = topico)
) +
  geom_col(width = 0.68) +
  geom_text(aes(label = percentual), hjust = -0.2, size = 4) +
  scale_fill_manual(values = cores_topicos, name = "Tópico") +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.18))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Modos de representação da violência na cobertura jornalística",
    subtitle = "Proporção média dos tópicos no corpus de imprensa",
    x = "Proporção média", y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom")
salvar_figura(grafico_topicos_imp_final,
              "imprensa_modos_representacao_geral.png", 11, 6.5)

# 6. DISTRIBUIÇÃO DOS TÓPICOS POR VEÍCULO ------------------------------------
topicos_por_veiculo <- topicos_imp %>%
  pivot_longer(
    cols = starts_with("topico_"),
    names_to = "topico", values_to = "proporcao"
  ) %>%
  group_by(veiculo, topico) %>%
  summarise(proporcao_media = mean(proporcao), .groups = "drop") %>%
  mutate(
    topico_id = sub("^topico_", "T", topico),
    topico_nome = unname(rotulos_curtos[topico_id]),
    percentual = scales::percent(proporcao_media, accuracy = 1)
  )
readr::write_csv(topicos_por_veiculo,
  file.path(PASTA_TABELAS, "imprensa_topicos_por_veiculo.csv"))

grafico_topicos_veiculo_final <- ggplot(
  topicos_por_veiculo,
  aes(x = proporcao_media, y = reorder(topico_nome, proporcao_media),
      fill = topico_id)
) +
  geom_col(width = 0.68) +
  geom_text(aes(label = percentual), hjust = -0.2, size = 3) +
  facet_wrap(~veiculo, ncol = 2) +
  scale_fill_manual(values = cores_topicos, name = "Tópico") +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.22))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Modos de representação da violência por veículo",
    subtitle = "Proporção média dos tópicos nas matérias de cada veículo",
    x = "Proporção média", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom")
salvar_figura(grafico_topicos_veiculo_final,
              "imprensa_modos_por_veiculo.png", 12, 8)

# 7. EVOLUÇÃO SEMANAL DOS TÓPICOS ---------------------------------------------
# Mantido o agrupamento semanal do rascunho; não interpolar semanas sem dados.
topicos_tempo <- topicos_imp %>%
  filter(!is.na(data)) %>%
  pivot_longer(
    cols = starts_with("topico_"),
    names_to = "topico", values_to = "proporcao"
  ) %>%
  mutate(semana = lubridate::floor_date(data, unit = "week")) %>%
  group_by(semana, topico) %>%
  summarise(
    proporcao_media = mean(proporcao),
    n_materias = n(), .groups = "drop"
  ) %>%
  mutate(
    topico_id = sub("^topico_", "T", topico),
    topico_nome = unname(rotulos_curtos[topico_id])
  )
readr::write_csv(topicos_tempo,
  file.path(PASTA_TABELAS, "imprensa_topicos_por_semana.csv"))
if (nrow(topicos_tempo)) {
  grafico_tempo_imp_final <- ggplot(
    topicos_tempo,
    aes(x = semana, y = proporcao_media,
        color = topico_id, group = topico_id)
  ) +
    geom_line(linewidth = 1.15) +
    geom_point(size = 2) +
    scale_color_manual(values = cores_topicos,
                       labels = rotulos_curtos, name = "Tópico") +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    labs(
      title = "Evolução dos modos de representação da violência",
      subtitle = "Proporção média dos tópicos por semana",
      x = "Semana", y = "Proporção média"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          legend.position = "bottom")
  salvar_figura(grafico_tempo_imp_final,
                "imprensa_evolucao_semanal_topicos.png", 12, 7)
} else {
  message("Sem datas válidas: gráfico temporal não gerado.")
}

# 8. ATORES E EVIDÊNCIAS: DICIONÁRIOS SOBRE CORPUS SEM STOPWORDS -------------
# NOTA: freq = ocorrências dos termos nos dicionários, não número de matérias
# nem presença comprovada de indivíduos. Categorias interpretativas do rascunho.
tokens_imp_base <- quanteda::tokens(
  corp_imp, remove_punct = TRUE, remove_numbers = TRUE,
  remove_symbols = TRUE
) %>%
  quanteda::tokens_tolower() %>%
  quanteda::tokens_compound(pattern = quanteda::phrase(c(
    "polícia militar", "ministério público", "defensoria pública",
    "direitos humanos", "secretaria da segurança pública",
    "governo de são paulo", EXPRESSOES_COMPOSTAS_PRIVADAS
  )))
dfm_imp_base <- quanteda::dfm(tokens_imp_base)

# Convertendo matrizes sem perder doc_id nem confiar na ordem de bind_cols().
tabela_por_dicionario <- function(dfm_resultado) {
  m <- as.matrix(dfm_resultado)
  dados <- tibble::as_tibble(as.data.frame(m, check.names = FALSE))
  dados$doc_id <- rownames(m)
  dados %>% relocate(doc_id)
}

atores_dict <- quanteda::dictionary(list(
  estado_governo = c(
    "governo", "governador", "secretaria",
    "secretaria_da_segurança_pública", "ssp", NOMES_AGENTE
  ),
  policia = c(
    "polícia", "policial", "policiais", "polícia_militar", "pm", "rota", "baep"
  ),
  sistema_justica = c(
    "ministério_público", "defensoria_pública",
    "justiça", "promotoria", "gaeco"
  ),
  sociedade_civil = c(
    "direitos_humanos", "organização", "organizações",
    "movimento", "movimentos", NOMES_ORGANIZACOES
  ),
  vitimas_familiares = c(
    "vítima", "vítimas", "morto", "mortos",
    "família", "familiares", "mãe", "morador", "moradores"
  )
))

dfm_atores_imp <- quanteda::dfm_lookup(
  dfm_imp_base, dictionary = atores_dict, valuetype = "fixed"
)
atores_materia <- tabela_por_dicionario(dfm_atores_imp) %>%
  left_join(corpus_imprensa %>% select(doc_id, veiculo, data), by = "doc_id") %>%
  pivot_longer(
    cols = -c(doc_id, veiculo, data),
    names_to = "ator", values_to = "freq"
  )
atores_imp <- atores_materia %>%
  group_by(ator) %>%
  summarise(freq = sum(freq), .groups = "drop") %>%
  arrange(desc(freq))

rotulos_atores <- c(
  "estado_governo" = "Estado e governo",
  "policia" = "Polícia",
  "sistema_justica" = "Sistema de justiça",
  "sociedade_civil" = "Sociedade civil organizada",
  "vitimas_familiares" = "Vítimas e familiares"
)
readr::write_csv(atores_materia,
  file.path(PASTA_TABELAS, "imprensa_atores_por_materia.csv"))
readr::write_csv(atores_imp,
  file.path(PASTA_TABELAS, "imprensa_atores_frequencias.csv"))

if (sum(atores_imp$freq) > 0) {
  atores_plot <- atores_imp %>%
    mutate(
      ator_nome = unname(rotulos_atores[ator]),
      proporcao = freq / sum(freq),
      percentual = scales::percent(proporcao, accuracy = 1)
    )
  grafico_atores_imp_final <- ggplot(
    atores_plot, aes(x = proporcao, y = reorder(ator_nome, proporcao))
  ) +
    geom_col(fill = "#546E7A", width = 0.68) +
    geom_text(aes(label = percentual), hjust = -0.2, size = 4) +
    scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.18))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title = "Atores mobilizados na cobertura jornalística",
      subtitle = "Distribuição relativa das ocorrências classificadas",
      x = "Proporção das menções classificadas", y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"))
  salvar_figura(grafico_atores_imp_final,
                "imprensa_atores_mobilizados.png", 11, 6)
}

evidencias_dict <- quanteda::dictionary(list(
  evidencia_tecnica = c("laudo", "laudos", "necropsia", "perícia", "iml"),
  evidencia_visual = c(
    "vídeo", "vídeos", "imagem", "imagens", "câmera", "câmeras",
    "filmagem", "filmagens"
  ),
  evidencia_documental = c(
    "relatório", "relatórios", "documento", "documentos",
    "boletim", "registro", "registros", "inquérito"
  ),
  evidencia_testemunhal = c(
    "depoimento", "depoimentos", "relato", "relatos",
    "testemunha", "testemunhas"
  ),
  evidencia_estatistica = c(
    "dados", "número", "números", "levantamento",
    "taxa", "percentual", "estatística"
  )
))

dfm_evid_imp <- quanteda::dfm_lookup(
  dfm_imp_base, dictionary = evidencias_dict, valuetype = "fixed"
)
evidencias_materia <- tabela_por_dicionario(dfm_evid_imp) %>%
  left_join(corpus_imprensa %>% select(doc_id, veiculo, data), by = "doc_id") %>%
  pivot_longer(
    cols = -c(doc_id, veiculo, data),
    names_to = "tipo_evidencia", values_to = "freq"
  )
evidencias_imp <- evidencias_materia %>%
  group_by(tipo_evidencia) %>%
  summarise(freq = sum(freq), .groups = "drop") %>%
  arrange(desc(freq))
rotulos_evidencias <- c(
  "evidencia_tecnica" = "Técnica/pericial",
  "evidencia_visual" = "Audiovisual",
  "evidencia_documental" = "Documental",
  "evidencia_testemunhal" = "Testemunhal",
  "evidencia_estatistica" = "Estatística"
)
readr::write_csv(evidencias_materia,
  file.path(PASTA_TABELAS, "imprensa_evidencias_por_materia.csv"))
readr::write_csv(evidencias_imp,
  file.path(PASTA_TABELAS, "imprensa_evidencias_frequencias.csv"))

if (sum(evidencias_imp$freq) > 0) {
  evidencias_plot <- evidencias_imp %>%
    mutate(
      evidencia_nome = unname(rotulos_evidencias[tipo_evidencia]),
      proporcao = freq / sum(freq),
      percentual = scales::percent(proporcao, accuracy = 1)
    )
  grafico_evidencias_imp_final <- ggplot(
    evidencias_plot,
    aes(x = proporcao, y = reorder(evidencia_nome, proporcao))
  ) +
    geom_col(fill = "#607D8B", width = 0.68) +
    geom_text(aes(label = percentual), hjust = -0.2, size = 4) +
    scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.18))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title = "Tipos de evidência mobilizados pela imprensa",
      subtitle = "Distribuição relativa das ocorrências classificadas",
      x = "Proporção das menções classificadas", y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"))
  salvar_figura(grafico_evidencias_imp_final,
                "imprensa_tipos_evidencias.png", 11, 6)
}

# 9. KWIC E LINHAS DE CONCORDÂNCIA -------------------------------------------
# Usa tokens sem remoção de palavras funcionais; não aplicar tokens_imp do STM.
tokens_kwic_imp <- quanteda::tokens(
  corp_imp, remove_punct = FALSE,
  remove_numbers = FALSE, remove_symbols = TRUE
) %>%
  quanteda::tokens_tolower() %>%
  quanteda::tokens_compound(pattern = quanteda::phrase(c(
    "polícia militar", "segurança pública", "direitos humanos",
    "ministério público", "defensoria pública",
    "baixada santista", "são paulo", EXPRESSOES_COMPOSTAS_PRIVADAS
  )))

colunas_kwic <- c(
  "docname", "from", "to", "pre", "keyword", "post", "pattern"
)
exportar_kwic <- function(termos, identificador, janela = 18) {
  k <- quanteda::kwic(
    tokens_kwic_imp, pattern = termos,
    window = janela, valuetype = "fixed"
  )
  if (!nrow(k)) {
    message("Sem ocorrências KWIC para: ", identificador)
    return(tibble(
      docname = character(), from = integer(), to = integer(),
      pre = character(), keyword = character(), post = character(),
      pattern = character(), veiculo = character(), data = as.Date(character()),
      titulo = character(), link = character(), consulta = character()
    ))
  }
  tabela <- tibble::as_tibble(as.data.frame(k)) %>%
    left_join(
      corpus_imprensa %>% select(doc_id, veiculo, data, titulo, link),
      by = c("docname" = "doc_id")
    ) %>%
    mutate(consulta = identificador)
  readr::write_csv(
    tabela, file.path(PASTA_KWIC, paste0("kwic_", identificador, ".csv"))
  )
  tabela
}

kwic_consultas <- list(
  confronto = "confronto",
  mortes = "mortes",
  laudo = "laudo",
  video = "vídeo",
  direitos_humanos = "direitos_humanos",
  policia_militar = "polícia_militar"
)
if (length(TERMOS_KWIC_EVENTO)) {
  kwic_consultas <- c(
    list(evento_focal = TERMOS_KWIC_EVENTO), kwic_consultas
  )
}
kwic_exemplos <- purrr::imap_dfr(
  kwic_consultas, ~exportar_kwic(.x, .y, janela = 8)
)
if (nrow(kwic_exemplos)) {
  readr::write_csv(kwic_exemplos,
    file.path(PASTA_KWIC, "kwic_exemplos_consolidados.csv"))
}

# Vocabulário de leitura qualitativa recuperado da versão de maio de 2026.
# Os nomes abaixo são GRUPOS DE BUSCA, não classificação automática de matérias.
termos_topicos <- list(
  mediacao_institucional = c(
    "direitos_humanos", "câmeras", "ouvidor",
    "defensoria_pública", "batalhões", "letalidade", "comando"
  ),
  testemunhos = c(
    "boletim", "casa", "corpo", "barraco", "favela",
    "fuzil", "esposa", "mãe", "moradores"
  ),
  criminalizacao = c(
    "criminoso", "criminosos", "facção", "homicídio",
    "apreendidas", "tráfico", "drogas", "bandidos"
  ),
  disputa_versoes = c(
    "advogado", "estratégia", "matar", "inocente",
    "capturado", "suspeito", "gravado"
  )
)
kwic_topicos <- purrr::imap_dfr(
  termos_topicos, ~exportar_kwic(.x, paste0("grupo_", .y), janela = 18)
)
if (nrow(kwic_topicos)) {
  readr::write_csv(
    kwic_topicos, file.path(PASTA_KWIC, "kwic_grupos_qualitativos.csv")
  )
}

# HTML opcional: não depende do Chrome; PNG via gt exige navegador Chromium.
criar_tabela_kwic_html <- function(base_kwic, termo, n = 6) {
  if (!requireNamespace("gt", quietly = TRUE)) {
    message("Pacote gt ausente; apenas CSV de KWIC foi exportado.")
    return(invisible(NULL))
  }
  linhas <- base_kwic %>%
    filter(keyword == termo) %>%
    distinct(docname, from, .keep_all = TRUE) %>%
    slice_head(n = n) %>%
    mutate(
      contexto = paste0(pre, " **", str_replace_all(keyword, "_", " "), "** ", post)
    ) %>%
    select(veiculo, data, contexto)
  if (!nrow(linhas)) {
    message("Termo sem concordâncias para quadro HTML: ", termo)
    return(invisible(NULL))
  }
  tabela <- linhas %>%
    gt::gt() %>%
    gt::fmt_markdown(columns = contexto) %>%
    gt::tab_header(title = paste0("Concordâncias: ", str_replace_all(termo, "_", " "))) %>%
    gt::cols_label(veiculo = "Veículo", data = "Data", contexto = "Concordância") %>%
    gt::tab_options(table.font.size = gt::px(14))
  nome <- stringr::str_replace_all(termo, "[^[:alnum:]_]+", "_")
  gt::gtsave(tabela, file.path(PASTA_KWIC, paste0("quadro_", nome, ".html")))
  invisible(tabela)
}

if (nrow(kwic_topicos)) {
  for (termo in c("favela", "barraco", "inocente", "corpo", "bandidos",
                  "tráfico", "suspeito", "advogado", "câmeras", "letalidade", "ouvidor")) {
    criar_tabela_kwic_html(kwic_topicos, termo, n = 6)
  }
}

# 10. ANÁLISES SUPLEMENTARES RECUPERADAS DE MAIO/2026 ------------------------
# 10.1 Marcadores raciais: CONTAGEM, não inferência sobre raça das vítimas.
lexico_racial <- c(
  "negro", "negra", "negros", "negras", "preto", "preta", "pretos",
  "pretas", "pardo", "parda", "pardos", "pardas", "branco", "branca",
  "brancos", "brancas", "racismo", "racial", "raça", "indígena",
  "indígenas", "periférico", "periférica", "favela", "favelado", "favelada"
)
# Base sem trim, para não apagar palavras menos frequentes.
frequencias_suplementares <- quanteda.textstats::textstat_frequency(dfm_imp_base)
frequencia_racial <- frequencias_suplementares %>%
  filter(feature %in% lexico_racial) %>%
  arrange(desc(frequency))
readr::write_csv(
  frequencia_racial, file.path(PASTA_TABELAS, "imprensa_marcadores_raciais.csv")
)
if (nrow(frequencia_racial)) {
  grafico_racial <- ggplot(
    frequencia_racial,
    aes(x = reorder(feature, frequency), y = frequency)
  ) +
    geom_col(fill = "#546E7A") + coord_flip() +
    labs(title = "Ocorrências de marcadores raciais e territoriais",
         x = NULL, y = "Frequência") +
    theme_minimal(base_size = 12)
  salvar_figura(grafico_racial, "imprensa_marcadores_raciais.png", 10, 7)
}

# 10.2 Rede lexical para Gephi: co-menção dos termos no MESMO DOCUMENTO.
# Não é rede de atores sociais; o peso expressa quantas matérias compartilham
# as duas palavras de consulta. Corrigida a dependência de URLs não únicas.
termos_rede_gephi <- tibble(
  palavra = c(
    "batalhões", "boletim", "testemunhas", "câmeras", "disseram",
    "praia", "barraco", "ocorrência", "favela", "delegado", "criminoso",
    "facção", "homicídio", "criminosos", "atendimento", "homens",
    "costas", "atingido", "apurado", "hospital", "cabeça", "advogado",
    "cooptar", "estratégia", "inocente", "gravado", "matar",
    "aumento", "unidade", "capturado", "matando", "solteiro", "efetivo",
    "direitos_humanos", "ouvidor", "defensoria_pública", "oficiais",
    "governo", "forma", "comando", "ministério_público", "órgãos"
  ),
  grupo = c(
    rep("testemunhos", 9), rep("criminalizacao", 12),
    rep("disputa_versoes", 12), rep("mediacao_institucional", 9)
  )
)

# O dicionário histórico contém repetições entre grupos: guardar a origem
# interpretativa, sem forçar uma categoria única quando houver duplicidade.
termos_rede_gephi <- termos_rede_gephi %>%
  group_by(palavra) %>%
  summarise(grupo = paste(unique(grupo), collapse = "; "), .groups = "drop")

# Recupera KWIC dos termos da rede, não apenas termos selecionados em quadros.
kwic_rede <- quanteda::kwic(
  tokens_kwic_imp, pattern = termos_rede_gephi$palavra,
  valuetype = "fixed", window = 5
)
if (nrow(kwic_rede)) {
  termos_documentos <- tibble::as_tibble(as.data.frame(kwic_rede)) %>%
    distinct(docname, keyword) %>%
    filter(keyword %in% termos_rede_gephi$palavra)
  termos_pares <- termos_documentos %>%
    inner_join(termos_documentos, by = "docname",
               relationship = "many-to-many", suffix = c("_1", "_2")) %>%
    filter(keyword_1 < keyword_2) %>%
    count(keyword_1, keyword_2, name = "Weight") %>%
    rename(Source = keyword_1, Target = keyword_2) %>%
    filter(Weight >= 2)
  nodes_gephi <- termos_rede_gephi %>%
    rename(Id = palavra, Topic = grupo)
  readr::write_csv(termos_pares,
    file.path(PASTA_REDES, "imprensa_gephi_edges.csv"))
  readr::write_csv(nodes_gephi,
    file.path(PASTA_REDES, "imprensa_gephi_nodes.csv"))
}

# 10.3 Rede de evidências: coocorrência documental (recuperada da versão maio).
termos_evidencias_rede <- tibble(
  evidencia = c(
    "boletim_de_ocorrência", "laudo", "laudo_necroscópico",
    "câmeras", "câmeras_corporais", "imagens", "vídeo",
    "gravações", "testemunhas", "relatos", "depoimentos", "marcas",
    "sangue", "perfurações", "tiros", "cápsulas", "estojos",
    "exame_residuográfico", "perícia", "investigação", "inquérito",
    "habeas_corpus"
  ),
  tipo = c(
    "Registro policial", "Documento técnico", "Documento técnico",
    rep("Imagem/monitoramento", 5), rep("Testemunho", 3),
    rep("Vestígio material", 6), rep("Documento técnico", 2),
    "Procedimento investigativo", "Procedimento investigativo",
    "Procedimento judicial"
  )
)

tokens_evidencias <- quanteda::tokens(
  corp_imp, remove_punct = TRUE, remove_numbers = TRUE,
  remove_symbols = TRUE
) %>%
  quanteda::tokens_tolower() %>%
  quanteda::tokens_compound(pattern = quanteda::phrase(c(
    "boletim de ocorrência", "laudo necroscópico", "câmeras corporais",
    "exame residuográfico", "habeas corpus"
  ))) %>%
  quanteda::tokens_select(
    pattern = termos_evidencias_rede$evidencia,
    valuetype = "fixed", selection = "keep"
  )

if (quanteda::nfeat(quanteda::dfm(tokens_evidencias)) >= 2) {
  fcm_evidencias <- quanteda::fcm(
    tokens_evidencias, context = "document", count = "frequency", tri = TRUE
  )
  mat_evid <- as.matrix(fcm_evidencias)
  edges_evidencias <- as.data.frame(as.table(mat_evid)) %>%
    setNames(c("from", "to", "weight")) %>%
    mutate(
      from = as.character(from), to = as.character(to),
      weight = as.numeric(weight)
    ) %>%
    filter(from != to, weight >= 2)

  nodes_evidencias <- termos_evidencias_rede %>%
    rename(name = evidencia, grupo = tipo) %>%
    filter(name %in% c(edges_evidencias$from, edges_evidencias$to))

  readr::write_csv(edges_evidencias,
    file.path(PASTA_REDES, "imprensa_rede_evidencias_edges.csv"))
  readr::write_csv(nodes_evidencias,
    file.path(PASTA_REDES, "imprensa_rede_evidencias_nodes.csv"))

  if (nrow(edges_evidencias) &&
      requireNamespace("igraph", quietly = TRUE) &&
      requireNamespace("ggraph", quietly = TRUE)) {
    grafo_evidencias <- igraph::graph_from_data_frame(
      d = edges_evidencias, vertices = nodes_evidencias, directed = FALSE
    )
    igraph::V(grafo_evidencias)$freq <- colSums(
      as.matrix(quanteda::dfm(tokens_evidencias))
    )[igraph::V(grafo_evidencias)$name]
    grafico_evidencias_rede <- ggraph::ggraph(
      grafo_evidencias, layout = "fr"
    ) +
      ggraph::geom_edge_link(aes(width = weight), alpha = 0.28,
                             colour = "gray65", show.legend = FALSE) +
      ggraph::geom_node_point(aes(size = freq, color = grupo)) +
      ggraph::geom_node_text(aes(label = stringr::str_replace_all(name, "_", " ")),
                             repel = TRUE, size = 3.4) +
      ggplot2::labs(
        title = "Rede de evidências mencionadas na cobertura jornalística",
        subtitle = "Coocorrência de termos de evidência no mesmo documento",
        color = "Tipo", size = "Frequência"
      ) + ggplot2::theme_void(base_size = 12)
    salvar_figura(grafico_evidencias_rede,
                  "imprensa_rede_evidencias.png", 12, 8)
  }
}

# 11. OBJETOS E REPRODUTIBILIDADE ---------------------------------------------
saveRDS(
  list(
    metadados_modelo = metadados_modelo,
    topicos_imp = topicos_imp,
    topicos_por_veiculo = topicos_por_veiculo,
    topicos_tempo = topicos_tempo,
    atores_imp = atores_imp,
    evidencias_imp = evidencias_imp
  ),
  file.path(PASTA_OBJETOS, "resultados_intermediarios_imprensa.rds")
)
writeLines(capture.output(sessionInfo()),
           file.path(PASTA_SAIDA, "sessionInfo.txt"))
cat("\nAnálise finalizada. Resultados em: ",
    normalizePath(PASTA_SAIDA, mustWork = FALSE), "\n", sep = "")

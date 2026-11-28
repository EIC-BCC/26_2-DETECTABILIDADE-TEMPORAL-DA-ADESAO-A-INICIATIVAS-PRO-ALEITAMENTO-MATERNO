config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

evaluation_summary <- load_object("06-evaluation_summary.rds")
campaign_summary <- load_object("06-campaign_summary.rds")
detections <- load_object("05-detections.rds")


#==================================================
# P1 - PREPARAÇÃO DOS DADOS
#==================================================

# Calcular a média das métricas por modelo e janela k
compute_eval_plot_data <- function(evaluation_summary) {
  
  # 1. Manter apenas casos ativos
  active_cases <- evaluation_summary %>%
    group_by(model, CODE_CNES) %>%
    filter(any(!is.na(f1))) %>%
    ungroup()
  
  # 2. Substituir NA por zero apenas nesses casos
  active_cases <- active_cases %>%
    mutate(
      f1 = ifelse(is.na(f1), 0, f1),
      precision = ifelse(is.na(precision), 0, precision),
      recall = ifelse(is.na(recall), 0, recall)
    )
  
  # 3. Agregação por modelo e k
  eval_plot_data <- active_cases %>%
    group_by(model, k) %>%
    summarise(
      mean_f1 = mean(f1),
      sd_f1 = sd(f1),
      
      mean_precision = mean(precision),
      sd_precision = sd(precision),
      
      mean_recall = mean(recall),
      sd_recall = sd(recall),
      
      .groups = "drop"
    )
  
  return(eval_plot_data)
}

eval_plot_data <- compute_eval_plot_data(evaluation_summary)



#==================================================
# P2 - TABELA DE DESEMPENHO DOS DETECTORES
#==================================================

#--------------------------------------------------
# 1. Contagem de detecções por hospital e detector
#--------------------------------------------------

detection_counts <- purrr::map_dfr(
  names(detections),
  function(cnes) {
    
    purrr::map_dfr(
      names(detections[[cnes]]),
      function(model) {
        
        detection_obj <- detections[[cnes]][[model]]
        
        event_vector <- detection_obj$detection$event
        
        tibble::tibble(
          CODE_CNES = cnes,
          model = model,
          
          n_detections = if (
            is.null(event_vector) ||
            length(event_vector) == 0 ||
            all(is.na(event_vector))
          ) {
            NA_integer_
          } else {
            sum(event_vector, na.rm = TRUE)
          }
        )
      }
    )
  }
)


#--------------------------------------------------
# 2. Manter avaliações com F1 válido
#--------------------------------------------------

evaluation_valid <- evaluation_summary %>%
  group_by(model, CODE_CNES) %>%
  filter(any(!is.na(f1))) %>%
  ungroup() %>%
  mutate(
    f1 = ifelse(is.na(f1), 0, f1),
    precision = ifelse(is.na(precision), 0, precision),
    recall = ifelse(is.na(recall), 0, recall)
  )


#--------------------------------------------------
# 3. Resumir métricas por detector e janela k
#--------------------------------------------------

performance_table <- evaluation_valid %>%
  group_by(model, k) %>%
  summarise(
    
    # Número de avaliações válidas
    n_avaliacoes = n(),
    
    # F1
    f1_medio = mean(f1),
    
    f1_sd = if (n() > 1) {
      sd(f1)
    } else {
      NA_real_
    },
    
    .groups = "drop"
  )


#--------------------------------------------------
# 4. Somar detecções dos hospitais avaliados
#--------------------------------------------------

detection_totals <- evaluation_valid %>%
  distinct(CODE_CNES, model, k) %>%
  left_join(
    detection_counts,
    by = c("CODE_CNES", "model")
  ) %>%
  group_by(model, k) %>%
  summarise(
    
    n_deteccoes = if (all(is.na(n_detections))) {
      NA_integer_
    } else {
      sum(n_detections, na.rm = TRUE)
    },
    
    n_series_com_contagem = sum(!is.na(n_detections)),
    
    .groups = "drop"
  )


#--------------------------------------------------
# 5. Tabela final
#--------------------------------------------------

performance_table <- performance_table %>%
  left_join(
    detection_totals,
    by = c("model", "k")
  ) %>%
  select(
    model,
    k,
    n_avaliacoes,
    n_deteccoes,
    n_series_com_contagem,
    f1_medio,
    f1_sd
  ) %>%
  arrange(model, k)


#--------------------------------------------------
# 6. Formatação dos valores e nomes das colunas
#--------------------------------------------------

performance_table_formatted <- performance_table %>%
  mutate(
    f1_medio = round(f1_medio, 3),
    f1_sd = round(f1_sd, 3)
  ) %>%
  rename(
    Detector = model,
    Janela = k,
    Avaliacoes = n_avaliacoes,
    Deteccoes = n_deteccoes,
    Hospitais = n_series_com_contagem,
    F1_medio = f1_medio,
    Desvio_padrao = f1_sd
  )

print(performance_table_formatted)


#--------------------------------------------------
# 7. Salvar tabela
#--------------------------------------------------

save_object(
  performance_table,
  "07.2-performance-table.rds"
)

save_object(
  performance_table_formatted,
  "07.2-performance-table-formatted.rds"
)



#==================================================
# P3 - GRÁFICO DE DESEMPENHO DOS MODELOS
#==================================================

p11 <- ggplot(eval_plot_data, aes(x = factor(k), y = mean_f1, fill = reorder(model, mean_f1))) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  labs(
    # title = "Avaliação de Performance dos Modelos",
    # subtitle = "Média do F1-Score por janela de tolerância (k)",
    x = "Janela de Tolerância (k meses)",
    y = "F1-Score Médio",
    fill = "Modelo"
  ) +
  scale_fill_viridis_d(option = "turbo")
print(p11)



p12 <- ggplot(
  eval_plot_data,
  aes(
    x = reorder(model, mean_f1),
    y = mean_f1,
    fill = factor(k)
  )
) +
  geom_bar(
    stat = "identity",
    position = "dodge"
  ) +
  coord_flip() +
  theme_minimal() +
  labs(
    x = "Detector",
    y = "F1-Score Médio",
    fill = "Janela (k)"
  ) +
  scale_fill_viridis_d(
    option = "mako",
    direction = -1,
    begin = 0.2,
    end = 0.8
  )

print(p12)


#==================================================
# P4 - GRÁFICO DE PRECISÃO, RECALL E F1
#==================================================

eval_plot_long <- eval_plot_data %>%
  pivot_longer(
    cols = c(mean_f1, mean_precision, mean_recall),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(
      metric,
      mean_f1 = "F1-score",
      mean_precision = "Precisão",
      mean_recall = "Recall"
    )
  )

p13 <- ggplot(
  eval_plot_long,
  aes(
    x = factor(k),
    y = value,
    fill = metric
  )
) +
  geom_bar(
    stat = "identity",
    position = "dodge"
  ) +
  facet_wrap(~ model) +
  theme_minimal() +
  labs(
    x = "Janela de tolerância (k meses)",
    y = "Valor médio",
    fill = "Métrica"
  ) +
  scale_fill_viridis_d(option = "viridis")

print(p13)


#==================================================
# P5 - PREPARAÇÃO DOS DADOS DAS INICIATIVAS
#==================================================

camp_plot_data <- campaign_summary %>%
  tidyr::pivot_longer(
    cols = c(before, after, coincident),
    names_to = "relative_position",
    values_to = "count"
  )


#--------------------------------------------------
# Selecionar os três melhores modelos
#--------------------------------------------------

top_models <- eval_plot_data %>%
  group_by(model) %>%
  summarise(
    mean_f1 = mean(mean_f1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_f1)) %>%
  slice_head(n = 3) %>%
  pull(model)


#--------------------------------------------------
# Filtrar os dados dos três melhores modelos
#--------------------------------------------------

camp_plot_data_top <- camp_plot_data %>%
  filter(model %in% top_models)


#--------------------------------------------------
# Calcular proporções, rótulos e traduzir categorias
#--------------------------------------------------

camp_plot_data_top <- camp_plot_data_top %>%
  group_by(model, window, campaign) %>%
  mutate(
    prop = count / sum(count),
    
    label = ifelse(
      prop > 0,
      paste0(
        count,
        "\n(",
        scales::percent(prop, accuracy = 0.1),
        ")"
      ),
      ""
    )
  ) %>%
  ungroup() %>%
  mutate(
    window = factor(window),
    
    relative_position = factor(
      relative_position,
      levels = c("after", "coincident", "before"),
      labels = c("Depois", "Coincidente", "Antes")
    )
  )


#==================================================
# P6 - DISTRIBUIÇÃO DAS DETECÇÕES POR INICIATIVA
#==================================================

p23 <- ggplot(
  camp_plot_data_top,
  aes(
    x = window,
    y = count,
    fill = relative_position
  )
) +
  geom_bar(
    stat = "identity",
    position = "fill"
  ) +
  facet_grid(
    model ~ campaign
  ) +
  coord_flip() +
  theme_light() +
  labs(
    title = "Distribuição das Detecções em Relação às Iniciativas",
    x = "Janela de tolerância (meses)",
    y = "Proporção de Detecções",
    fill = "Posição Relativa"
  ) +
  scale_fill_manual(
    breaks = c("Antes", "Coincidente", "Depois"),
    values = c(
      "Antes" = "#E41A1C",
      "Coincidente" = "#4DAF4A",
      "Depois" = "#377EB8"
    )
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(p23)


#==================================================
# P7 - DISTRIBUIÇÃO DAS DETECÇÕES COM NÚMEROS
#==================================================

p24 <- ggplot(
  camp_plot_data_top,
  aes(
    x = window,
    y = count,
    fill = relative_position
  )
) +
  geom_bar(
    stat = "identity",
    position = "fill"
  ) +
  geom_text(
    aes(label = label),
    position = position_fill(vjust = 0.5),
    size = 3,
    color = "black",
    lineheight = 0.9
  ) +
  facet_grid(
    model ~ campaign
  ) +
  coord_flip() +
  theme_light() +
  labs(
    x = "Janela de tolerância (meses)",
    y = "Proporção de Detecções",
    fill = "Posição Relativa"
  ) +
  scale_fill_manual(
    breaks = c("Antes", "Coincidente", "Depois"),
    values = c(
      "Antes" = "#E41A1C",
      "Coincidente" = "#4DAF4A",
      "Depois" = "#377EB8"
    )
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(p24)

#==================================================
# P8 - SALVAR GRÁFICOS
#==================================================

save_plot(
  p11,
  "07.2-plot-evaluate",
  "performance_por_k",
  width = 7,
  height = 4
)

save_plot(
  p12,
  "07.2-plot-evaluate",
  "performance_modelos_horizontal",
  width = 7,
  height = 4
)

save_plot(
  p13,
  "07.2-plot-evaluate",
  "performance_prf",
  width = 7,
  height = 4
)

save_plot(
  p23,
  "07.2-plot-evaluate",
  "distribuicao_iniciativas_top",
  width = 10,
  height = 6
)

save_plot(
  p24,
  "07.2-plot-evaluate",
  "distribuicao_iniciativas_top_num",
  width = 10,
  height = 6
)
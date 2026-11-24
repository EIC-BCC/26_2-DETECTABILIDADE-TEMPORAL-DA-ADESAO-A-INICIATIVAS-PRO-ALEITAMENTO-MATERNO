config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

#--------------------------------------------------
# P1 P2
#--------------------------------------------------
# Preparando os dados: calcular a média das métricas por modelo e janela k
compute_eval_plot_data <- function(evaluation_summary) {
  
  # 1. manter apenas casos ativos (pelo menos um F1 válido)
  active_cases <- evaluation_summary %>%
    group_by(model, CODE_CNES) %>%
    filter(any(!is.na(f1))) %>%
    ungroup()
  
  # 2. substituir NA por 0 apenas nesses casos
  active_cases <- active_cases %>%
    mutate(
      f1 = ifelse(is.na(f1), 0, f1),
      precision = ifelse(is.na(precision), 0, precision),
      recall = ifelse(is.na(recall), 0, recall)
    )
  
  # 3. agregação por modelo e k
  eval_plot_data <- active_cases %>%
    group_by(model, k) %>%
    summarise(
      mean_f1 = mean(f1),
      mean_precision = mean(precision),
      mean_recall = mean(recall),
      .groups = "drop"
    )
  
  return(eval_plot_data)
}

eval_plot_data <- compute_eval_plot_data(evaluation_summary)


# Gráfico de barras comparativo usando a estética do daltoolbox/ggplot2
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


p12 <- ggplot(eval_plot_data, aes(x = reorder(model, mean_f1), y = mean_f1, fill = factor(k))) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    # title = "Performance dos Modelos por Janela de Tolerância",
    # subtitle = "Impacto da variação de k meses no F1-Score médio",
    x = "Detector",
    y = "F1-Score Médio",
    fill = "Janela (k)",
  ) +
  scale_fill_viridis_d(option = "mako",
                       direction = -1,
                       begin = 0.2,
                       end = 0.8,)

print(p12)

############################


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
    #title = "Avaliação de Performance dos Modelos",
    x = "Janela de tolerância (k meses)",
    y = "Valor médio",
    fill = "Métrica"
  ) +
  scale_fill_viridis_d(option = 'viridis')

print(p13)



#--------------------------------------------------
# P3
#--------------------------------------------------
# Transformar os dados para formato longo (tidy) para o gráfico
camp_plot_data <- campaign_summary %>%
  tidyr::pivot_longer(
    cols = c(before, after, coincident),
    names_to = "relative_position",
    values_to = "count"
  )


top_models <- eval_plot_data %>%
  group_by(model) %>%
  summarise(mean_f1 = mean(mean_f1, na.rm = TRUE)) %>%
  arrange(desc(mean_f1)) %>%
  slice_head(n = 3) %>%
  pull(model)

camp_plot_data_top <- camp_plot_data %>%
  filter(model %in% top_models)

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
     ))

camp_plot_data_top <- camp_plot_data_top %>%
  mutate(
    window = factor(window),
    relative_position = factor(
      relative_position,
      levels = c("after", "coincident", "before")
    )
  )



# Gráfico de colunas empilhadas para mostrar o comportamento do modelo por campanha 
#
# CLEAN
#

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
    values = c(
      "before" = "#E41A1C",
      "coincident" = "#4DAF4A",
      "after" = "#377EB8"
    )
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
print(p23)



#--------------------------------------------------
# P4
#--------------------------------------------------
# Gráfico de colunas empilhadas para mostrar o comportamento do modelo por campanha
#
# Números
#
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
    # title = "Distribuição das Detecções em Relação às Campanhas",
    x = "Janela de tolerância (meses)",
    y = "Proporção de Detecções",
    fill = "Posição Relativa"
  ) +
  scale_fill_manual(
    values = c(
      "before" = "#E41A1C",
      "coincident" = "#4DAF4A",
      "after" = "#377EB8"
    )
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
print(p24)



#--------------------------------------------------
# Save Plot
#--------------------------------------------------


save_plot(p11, "07.2-plot-evaluate", "performance_por_k", width = 7, height = 4)
save_plot(p12, "07.2-plot-evaluate", "performance_modelos_horizontal", width = 7, height = 4)
save_plot(p13, "07.2-plot-evaluate", "performance_prf", width = 7, height = 4)
save_plot(p23, "07.2-plot-evaluate", "distribuicao_iniciativas_top", width = 10, height = 6)
save_plot(p24, "07.2-plot-evaluate", "distribuicao_iniciativas_top_num", width = 10, height = 6)
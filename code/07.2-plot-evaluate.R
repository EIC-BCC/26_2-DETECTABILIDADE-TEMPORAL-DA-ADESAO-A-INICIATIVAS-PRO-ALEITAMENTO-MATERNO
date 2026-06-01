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

# eval_plot_data <- evaluation_summary %>%
#   group_by(model, k) %>%
#   summarise(
#     mean_f1 = mean(f1, na.rm = TRUE),
#     mean_precision = mean(precision, na.rm = TRUE),
#     mean_recall = mean(recall, na.rm = TRUE),
#     .groups = "drop"
#   )

# Gráfico de barras comparativo usando a estética do daltoolbox/ggplot2
p1 <- ggplot(eval_plot_data, aes(x = factor(k), y = mean_f1, fill = reorder(model, mean_f1))) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  labs(
    title = "Avaliação de Performance dos Modelos",
    subtitle = "Média do F1-Score por janela de tolerância (k)",
    x = "Janela de Tolerância (k meses)",
    y = "F1-Score Médio",
    fill = "Modelo"
  ) +
  scale_fill_brewer(palette = "Set2")
print(p1)


p2 <- ggplot(eval_plot_data, aes(x = reorder(model, mean_f1), y = mean_f1, fill = factor(k))) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Performance dos Modelos por Janela de Tolerância",
    subtitle = "Impacto da variação de k meses no F1-Score médio",
    x = "Modelo Preditivo",
    y = "F1-Score Médio",
    fill = "Janela (k)",
  ) +
  scale_fill_brewer(palette = "Blues")

print(p2)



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
  mutate(prop = count / sum(count))



# Gráfico de colunas empilhadas para mostrar o comportamento do modelo por campanha 
#
# CLEAN
#
p3 <- ggplot(camp_plot_data_top, aes(x = campaign, y = count, fill = relative_position)) +
  geom_bar(stat = "identity", position = "fill") + # "fill" mostra a proporção (100%) 
  facet_grid(model ~ window) +
  theme_light() +
  labs( 
    title = "Distribuição das Detecções em Relação às Campanhas",
    subtitle = "Facitado por Modelo e Janela (k)",
    x = "Tipo de Campanha",
    y = "Proporção de Detecções",
    fill = "Posição Relativa" 
    ) + 
  scale_fill_manual(values = c("before" = "#E41A1C", "coincident" = "#4DAF4A", "after" = "#377EB8")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 
print(p3)



#--------------------------------------------------
# P4
#--------------------------------------------------
# Gráfico de colunas empilhadas para mostrar o comportamento do modelo por campanha
#
# Números
#
p4 <- ggplot(camp_plot_data_top, aes(x = campaign, y = count, fill = relative_position)) +
  geom_bar(stat = "identity", position = "fill") +
  geom_text(
    aes(label = ifelse(
      prop > 0.08,
      paste0(count, "\n(", round(prop * 100, 1), "%)"),
      ""
    )),
    position = position_fill(vjust = 0.5),
    size = 3,
    lineheight = 0.9
  ) +
  facet_grid(model ~ window) +
  coord_cartesian(clip = "off") +
  theme_light() +
  labs(
    title = "Distribuição das Detecções em Relação às Campanhas",
    subtitle = "Proporção com contagem absoluta (Top 3 modelos)",
    x = "Tipo de Campanha",
    y = "Proporção de Detecções",
    fill = "Posição Relativa"
  ) +
  scale_fill_manual(values = c("before" = "#E41A1C", "coincident" = "#4DAF4A", "after" = "#377EB8")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)



#--------------------------------------------------
# Save Plot
#--------------------------------------------------
save_plot <- function(plot_obj, filename, width = 10, height = 6) {
  ggsave(
    filename = file.path(figures_dir, filename),
    plot = plot_obj,
    width = width,
    height = height,
    dpi = 300
  )
}

save_plot(p1, "performance_por_k.png", width = 10, height = 6)
save_plot(p2, "performance_modelos_horizontal.png", width = 12, height = 7)
save_plot(p3, "distribuicao_campanhas_top.png", width = 14, height = 8)
save_plot(p4, "distribuicao_campanhas_top_num.png", width = 14, height = 8)
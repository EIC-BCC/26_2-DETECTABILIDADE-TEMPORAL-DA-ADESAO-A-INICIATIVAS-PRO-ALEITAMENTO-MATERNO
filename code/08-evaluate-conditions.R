
config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)



# ------------------------------------------------------------
# 1. Carregamento dos objetos
# ------------------------------------------------------------

hospital_series <- load_object("04-hospital_series.rds")
detections <- load_object("05-detections.rds")
evaluation_summary <- load_object("06-evaluation_summary.rds")
hospital_info <- load_object("07.5-hospital_info.rds")


# ------------------------------------------------------------
# 2. Preparação das características hospitalares
# ------------------------------------------------------------

# O porte e as demais características são obtidos de hospital_info.
# Não recalculamos o porte neste script.

hospital_characteristics <- hospital_info %>%
  mutate(
    CODE_CNES = as.character(CODE_CNES),
    uf_code = as.character(uf_code),
    n_campanhas = n_iniciativas,
    concomitancia = case_when(
      is.na(n_campanhas) ~ "Não informado",
      n_campanhas == 0 ~ "Nenhuma iniciativa",
      n_campanhas == 1 ~ "Uma iniciativa",
      n_campanhas > 1 ~ "Mais de uma iniciativa"
    )
  )


# ------------------------------------------------------------
# 3. Identificação de UF e região
# ------------------------------------------------------------

uf_lookup <- geobr::read_state(
  year = 2020,
  simplified = TRUE
) %>%
  sf::st_drop_geometry() %>%
  transmute(
    uf_code = as.character(code_state),
    uf = abbrev_state,
    regiao = name_region
  ) %>%
  distinct(uf_code, .keep_all = TRUE)


hospital_characteristics <- hospital_characteristics %>%
  select(-any_of(c("uf", "regiao"))) %>%
  left_join(
    uf_lookup,
    by = "uf_code"
  ) %>%
  mutate(
    porte_anual = coalesce(
      as.character(porte_anual),
      "Não informado"
    ),
    uf = coalesce(uf, "Não informado"),
    regiao = coalesce(regiao, "Não informado"),
    mortalidade = as.numeric(mortalidade)
  )


save_object(
  hospital_characteristics,
  "08-hospital_characteristics.rds"
)


# ------------------------------------------------------------
# 4. Preparação da tabela de avaliações
# ------------------------------------------------------------

evaluation_summary <- evaluation_summary %>%
  mutate(
    CODE_CNES = as.character(CODE_CNES),
    model = as.character(model),
    campaign = as.character(campaign),
    k = as.numeric(k)
  )


evaluation_with_characteristics <- evaluation_summary %>%
  left_join(
    hospital_characteristics %>%
      select(
        CODE_CNES,
        porte_anual,
        uf,
        regiao,
        mortalidade,
        n_campanhas,
        concomitancia
      ),
    by = "CODE_CNES"
  ) %>%
  mutate(
    porte_anual = coalesce(
      porte_anual,
      "Não informado"
    ),
    uf = coalesce(uf, "Não informado"),
    regiao = coalesce(regiao, "Não informado"),
    concomitancia = coalesce(
      concomitancia,
      "Não informado"
    )
  )


# ------------------------------------------------------------
# 5. Funções auxiliares para resumir as métricas
# ------------------------------------------------------------

safe_mean <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  
  mean(x, na.rm = TRUE)
}


summarise_metrics <- function(data, group_var) {
  
  data %>%
    group_by(
      grupo = .data[[group_var]],
      model,
      campaign,
      k
    ) %>%
    summarise(
      n_avaliacoes = n(),
      n_hospitais = n_distinct(CODE_CNES),
      precision_media = safe_mean(precision),
      recall_media = safe_mean(recall),
      f1_medio = safe_mean(f1),
      .groups = "drop"
    ) %>%
    arrange(grupo, campaign, k, desc(f1_medio))
}


# ------------------------------------------------------------
# 6. Métricas por porte hospitalar
# ------------------------------------------------------------

evaluation_by_porte <- summarise_metrics(
  evaluation_with_characteristics,
  "porte_anual"
)


save_object(
  evaluation_by_porte,
  "08-evaluation_by_porte.rds"
)


# ------------------------------------------------------------
# 7. Métricas por UF
# ------------------------------------------------------------

evaluation_by_uf <- summarise_metrics(
  evaluation_with_characteristics,
  "uf"
)


save_object(
  evaluation_by_uf,
  "08-evaluation_by_uf.rds"
)


# ------------------------------------------------------------
# 8. Métricas por região
# ------------------------------------------------------------

evaluation_by_regiao <- summarise_metrics(
  evaluation_with_characteristics,
  "regiao"
)


save_object(
  evaluation_by_regiao,
  "08-evaluation_by_regiao.rds"
)


# ------------------------------------------------------------
# 9. Métricas por concomitância de iniciativas
# ------------------------------------------------------------

evaluation_by_concomitancia <- summarise_metrics(
  evaluation_with_characteristics,
  "concomitancia"
)


save_object(
  evaluation_by_concomitancia,
  "08-evaluation_by_concomitancia.rds"
)


# ------------------------------------------------------------
# 10. Função para construir gráficos de métricas
# ------------------------------------------------------------

plot_metric_by_group <- function(data,
                                 metric = "f1_medio",
                                 titulo,
                                 y_label = "F1 médio") {
  
  ggplot(
    data,
    aes(
      x = grupo,
      y = .data[[metric]],
      fill = campaign
    )
  ) +
    geom_col(
      position = position_dodge(width = 0.8),
      na.rm = TRUE
    ) +
    facet_wrap(
      ~ model,
      scales = "fixed"
    ) +
    labs(
      title = titulo,
      x = NULL,
      y = y_label,
      fill = "Iniciativa"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      legend.position = "bottom",
      plot.title = element_text(
        face = "bold"
      )
    )
}


# ------------------------------------------------------------
# 11. Gráfico: F1 por porte
# ------------------------------------------------------------

p_f1_porte <- plot_metric_by_group(
  evaluation_by_porte,
  metric = "f1_medio",
  titulo = "Desempenho dos modelos por porte hospitalar"
)

save_plot(
  p_f1_porte,
  code = "08-evaluate-conditions",
  filename = "f1_por_porte",
  width = 11,
  height = 7
)


# ------------------------------------------------------------
# 12. Gráfico: F1 por UF
# ------------------------------------------------------------

p_f1_uf <- plot_metric_by_group(
  evaluation_by_uf,
  metric = "f1_medio",
  titulo = "Desempenho dos modelos por unidade federativa"
)

save_plot(
  p_f1_uf,
  code = "08-evaluate-conditions",
  filename = "f1_por_uf",
  width = 14,
  height = 8
)


# ------------------------------------------------------------
# 13. Gráfico: F1 por região
# ------------------------------------------------------------

p_f1_regiao <- plot_metric_by_group(
  evaluation_by_regiao,
  metric = "f1_medio",
  titulo = "Desempenho dos modelos por região"
)

save_plot(
  p_f1_regiao,
  code = "08-evaluate-conditions",
  filename = "f1_por_regiao",
  width = 11,
  height = 7
)


# ------------------------------------------------------------
# 14. Gráfico: F1 por concomitância
# ------------------------------------------------------------

p_f1_concomitancia <- plot_metric_by_group(
  evaluation_by_concomitancia,
  metric = "f1_medio",
  titulo = "Desempenho segundo o número de iniciativas"
)

save_plot(
  p_f1_concomitancia,
  code = "08-evaluate-conditions",
  filename = "f1_por_concomitancia",
  width = 12,
  height = 7
)



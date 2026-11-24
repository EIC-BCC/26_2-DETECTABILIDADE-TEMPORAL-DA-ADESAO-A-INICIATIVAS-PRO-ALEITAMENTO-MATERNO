
# ============================================================
# 08 - DISTRIBUIÇÃO DO F1 POR CARACTERÍSTICAS HOSPITALARES
# ============================================================

# ------------------------------------------------------------
# 1. Configuração e carregamento dos objetos
# ------------------------------------------------------------

config_path <- if (file.exists(file.path("code", "01-config.R"))) {
  file.path("code", "01-config.R")
} else {
  "01-config.R"
}

source(config_path)

evaluation_summary <- load_object("06-evaluation_summary.rds")
hospital_info <- load_object("07.5-hospital_info.rds")


# ------------------------------------------------------------
# 2. Preparação das características hospitalares
# ------------------------------------------------------------

# Tabela de correspondência entre UF e região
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


# Características dos hospitais
hospital_characteristics <- hospital_info %>%
  mutate(
    CODE_CNES = as.character(CODE_CNES),
    uf_code = as.character(uf_code)
  ) %>%
  left_join(
    uf_lookup,
    by = "uf_code"
  ) %>%
  mutate(
    concomitancia = case_when(
      is.na(n_iniciativas) ~ "Não informado",
      n_iniciativas == 0 ~ "Nenhuma iniciativa",
      n_iniciativas == 1 ~ "Uma iniciativa",
      n_iniciativas > 1 ~ "Mais de uma iniciativa"
    ),
    concomitancia = factor(
      concomitancia,
      levels = c(
        "Nenhuma iniciativa",
        "Uma iniciativa",
        "Mais de uma iniciativa",
        "Não informado"
      )
    ),
    porte_anual = factor(
      porte_anual,
      levels = c(
        "Pequeno Porte",
        "Porte I",
        "Porte II",
        "Grande Porte"
      )
    ),
    regiao = factor(
      regiao,
      levels = c(
        "Norte",
        "Nordeste",
        "Centro-Oeste",
        "Sudeste",
        "Sul"
      )
    )
  ) %>%
  select(
    CODE_CNES,
    porte_anual,
    uf,
    regiao,
    concomitancia
  ) %>%
  distinct(CODE_CNES, .keep_all = TRUE)


# ------------------------------------------------------------
# 3. Integração com os resultados de avaliação
# ------------------------------------------------------------

evaluation_with_characteristics <- evaluation_summary %>%
  mutate(
    CODE_CNES = as.character(CODE_CNES),
    f1 = as.numeric(f1)
  ) %>%
  left_join(
    hospital_characteristics,
    by = "CODE_CNES"
  ) %>%
  filter(
    !is.na(f1),
    is.finite(f1)
  ) %>%
  mutate(
    campaign = factor(
      campaign,
      levels = c("IHAC", "BLH", "MC")
    ),
    model = factor(model),
    k = factor(k)
  )


# ------------------------------------------------------------
# 4. Função para gerar os gráficos
# ------------------------------------------------------------

plot_f1_distribution <- function(
    data,
    category,
    titulo,
    filename,
    width = 12,
    height = 8
) {
  
  # Seleciona observações com categoria conhecida
  plot_data <- data %>%
    filter(
      !is.na(.data[[category]]),
      !is.na(f1),
      is.finite(f1),
      !is.na(campaign)
    ) %>%
    mutate(
      categoria = droplevels(as.factor(.data[[category]]))
    )
  
  # Gráfico
  p <- ggplot(
    plot_data,
    aes(
      x = categoria,
      y = f1,
      fill = campaign
    )
  ) +
    
    # Boxplots
    geom_boxplot(
      position = position_dodge(width = 0.8),
      width = 0.65,
      alpha = 0.65,
      outlier.shape = NA,
      na.rm = TRUE
    ) +
    
    # Pontos individuais sobre os boxplots
    geom_point(
      aes(color = campaign),
      position = position_jitterdodge(
        jitter.width = 0.15,
        dodge.width = 0.8
      ),
      alpha = 0.45,
      size = 1.5,
      na.rm = TRUE
    ) +
    
    # Um painel para cada modelo e valor de k
    facet_grid(
      model ~ k,
      labeller = label_both
    ) +
    
    # Escala do F1
    scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      expand = expansion(mult = c(0, 0.02))
    ) +
    
    # Rótulos
    labs(
      title = titulo,
      x = NULL,
      y = "F1",
      fill = "Iniciativa",
      color = "Iniciativa"
    ) +
    
    # Tema
    theme_minimal() +
    
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      ),
      legend.position = "bottom",
      plot.title = element_text(
        face = "bold"
      ),
      strip.text = element_text(
        face = "bold"
      )
    )
  
  # Salva o gráfico
  save_plot(
    plot_obj = p,
    code = "08-evaluate-conditions/f1-distribution",
    filename = filename,
    width = width,
    height = height
  )
  
  return(p)
}


# ------------------------------------------------------------
# 5. Distribuição do F1 por porte hospitalar
# ------------------------------------------------------------

p_f1_distribution_porte <- plot_f1_distribution(
  data = evaluation_with_characteristics,
  category = "porte_anual",
  titulo = "Distribuição do F1 por porte hospitalar",
  filename = "f1_distribution_porte",
  width = 13,
  height = 9
)


# ------------------------------------------------------------
# 6. Distribuição do F1 por unidade federativa
# ------------------------------------------------------------

p_f1_distribution_uf <- plot_f1_distribution(
  data = evaluation_with_characteristics,
  category = "uf",
  titulo = "Distribuição do F1 por unidade federativa",
  filename = "f1_distribution_uf",
  width = 16,
  height = 10
)


# ------------------------------------------------------------
# 7. Distribuição do F1 por região
# ------------------------------------------------------------

p_f1_distribution_regiao <- plot_f1_distribution(
  data = evaluation_with_characteristics,
  category = "regiao",
  titulo = "Distribuição do F1 por região",
  filename = "f1_distribution_regiao",
  width = 12,
  height = 9
)


# ------------------------------------------------------------
# 8. Distribuição do F1 por número de iniciativas
# ------------------------------------------------------------

p_f1_distribution_concomitancia <- plot_f1_distribution(
  data = evaluation_with_characteristics,
  category = "concomitancia",
  titulo = "Distribuição do F1 por número de iniciativas",
  filename = "f1_distribution_concomitancia",
  width = 14,
  height = 9
)


# ------------------------------------------------------------
# 9. Exibição dos gráficos
# ------------------------------------------------------------

print(p_f1_distribution_porte)
print(p_f1_distribution_uf)
print(p_f1_distribution_regiao)
print(p_f1_distribution_concomitancia)


# ------------------------------------------------------------
# 10. Salvamento dos dados utilizados
# ------------------------------------------------------------

save_object(
  evaluation_with_characteristics,
  "08-evaluation_with_characteristics.rds"
)

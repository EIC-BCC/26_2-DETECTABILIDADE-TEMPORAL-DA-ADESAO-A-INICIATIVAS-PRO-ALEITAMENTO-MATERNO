config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)


# analysis_base <- load_object("analysis_base.rds")
# hospital_series <- load_object("hospital_series.rds")


create_cnes_strata <- function(df, n_groups = 4, method = 'q', breaks) {
  
  # 1. resumir volume de nascimentos por CNES
  cnes_summary <- df %>%
    group_by(CODE_CNES) %>%
    summarise(
      total_births = sum(NU_LB_ALL, na.rm = TRUE),
      mean_births  = mean(NU_LB_ALL, na.rm = TRUE),
      .groups = "drop"
    )%>%
    arrange(total_births)
  
  
  cnes_summary <- cnes_summary %>%
    mutate(
      cum_births = cumsum(total_births),
      total_all  = sum(total_births),
      cum_prop   = cum_births / total_all
    )
  
  # 2. criar estratos
  
  breaks <- quantile(cnes_summary$total_births,
                     probs = seq(0, 1, length.out = n_groups + 1),
                     na.rm = TRUE)
  
  # breaks <- c(0, 500, 2000, 5000, Inf)
  
  # breaks <- seq(0, 1, length.out = n_groups + 1)
  
  cnes_summary <- cnes_summary %>%
    mutate(
      stratum = cut(
        # cum_prop,
        total_births,
        breaks = unique(breaks),
        include.lowest = TRUE,
        labels = paste0("G", seq_len(n_groups))
      )
    )
    
  return(cnes_summary)
}
################################


  
#--------------------------------------
# 1. extrair CNES que sobreviveram
valid_cnes <- hospital_series %>%
  map(~ unique(.x$CODE_CNES)) %>%
  unlist() %>%
  unique()

#--------------------------------------
# 2. criar estratos no universo completo
cnes_strata <- create_cnes_strata(analysis_base, n_groups = 4)

#--------------------------------------
# 3. filtrar apenas hospitais que sobreviveram
cnes_filtered <- cnes_strata %>%
  filter(CODE_CNES %in% valid_cnes)

#--------------------------------------
# 4. gráfico
print(
  ggplot(cnes_strata, aes(x = total_births, fill = factor(stratum))) +
    geom_histogram(bins = 30, color = "white", alpha = 0.85) +
    scale_x_log10(labels = scales::comma) +
    theme_minimal() +
    labs(
      title = "Distribuição de nascimentos por CNES (escala log)[TODOS]",
      x = "Total de nascimentos (escala log10)",
      y = "Número de hospitais",
      fill = "Estrato"
    ) +
    scale_fill_brewer(palette = "Set2")
)
####
print(
ggplot(cnes_filtered, aes(x = total_births, fill = factor(stratum))) +
  geom_histogram(bins = 30, color = "white", alpha = 0.8) +
  theme_minimal() +
  labs(
    title = "Distribuição de nascimentos por CNES estratificada[FILTRADOS]",
    subtitle = "Estrato total",
    x = "Total de nascimentos (NU_LB_ALL)",
    y = "Número de hospitais",
    fill = "Estrato"
  ) +
  scale_fill_brewer(palette = "Set2")
)


###############################
# Apenas de hospital_series 
dados_series <- dplyr::bind_rows(hospital_series)

cnes_strata_hs <- create_cnes_strata(dados_series, n_groups = 4)

print(
  ggplot(cnes_strata_hs, aes(x = total_births, fill = factor(stratum))) +
    geom_histogram(bins = 30, color = "white", alpha = 0.8) +
    theme_minimal() +
    labs(
      title = "Distribuição de nascimentos por CNES estratificada[FILTRADOS]",
      subtitle = "Estrato interno",
      x = "Total de nascimentos (NU_LB_ALL)",
      y = "Número de hospitais",
      fill = "Estrato"
    ) +
    scale_fill_brewer(palette = "Set2")
)



################################################################################









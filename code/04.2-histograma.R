#--------------------------------------------------
# Histograma genérico
#--------------------------------------------------
plot_prop_histogram <- function(df, var, k, xlab) {
  ggplot(df, aes(x = .data[[var]])) +
    geom_histogram(
      binwidth = 0.05,
      fill = "skyblue",
      color = "black"
    ) +
    stat_bin(
      binwidth = 0.05,
      geom = "text",
      aes(label = after_stat(count)),
      vjust = -0.5
    ) +
    geom_vline(
      xintercept = k,
      color = "red",
      linetype = "dashed",
      linewidth = 1
    ) +
    annotate(
      "text",
      x = k,
      y = 0,
      label = paste0("k = ", k),
      vjust = 1.2,
      hjust = 1.1,
      color = "red",
      fontface = "bold"
    ) +
    labs(x = xlab, y = "Frequência") +
    theme_minimal()
}


#--------------------------------------------------
# Função principal DIAGNÓSTICO
#--------------------------------------------------
diagnose_series_quality <- function(
    series_list,
    k_na = 0.125,
    k_zero = 0.875,
    show_plots = TRUE
) {
  
  #--------------------------------------
  # juntar todas as séries
  df <- dplyr::bind_rows(series_list)
  
  #--------------------------------------
  # calcular proporções
  prop_df <- df %>%
    dplyr::group_by(CODE_CNES) %>%
    dplyr::summarise(
      prop_na   = mean(is.na(MORTALITY_NEO_ALL)),
      prop_zero = mean(MORTALITY_NEO_ALL == 0, na.rm = TRUE),
      .groups = "drop"
    )
  
  #--------------------------------------
  # prints
  cat("===== Diagnóstico das Séries =====\n")
  cat("\nResumo:\n")
  print(summary(prop_df))
  
  #--------------------------------------
  # histogramas
  p_na <- plot_prop_histogram(
    prop_df,
    "prop_na",
    k_na,
    "Proporção de NA"
  )
  
  p_zero <- plot_prop_histogram(
    prop_df,
    "prop_zero",
    k_zero,
    "Proporção de zeros"
  )
  
  if (show_plots) {
    print(p_na)
    print(p_zero)
  }
  
  #--------------------------------------
  # quantos seriam removidos
  n_total <- nrow(prop_df)
  
  n_na <- sum(prop_df$prop_na >= k_na)
  n_zero <- sum(prop_df$prop_zero >= k_zero)
  n_removed_total <- sum(
    prop_df$prop_na >= k_na |
      prop_df$prop_zero >= k_zero
  )
  
  cat("\nImpacto dos thresholds atuais:\n")
  cat(paste0("Removidos por NA: ", n_na, " (", round(n_na/n_total, 3), ")\n"))
  cat(paste0("Removidos por zero: ", n_zero, " (", round(n_zero/n_total, 3), ")\n"))
  cat(paste0(
    "Removidos no total (união): ",
    n_removed_total,
    " (", round(n_removed_total / n_total, 3), ")\n"
  ))
  
  #--------------------------------------
  return(list(
    prop_df = prop_df,
    plot_na = p_na,
    plot_zero = p_zero
  ))
}






#############################################
plot_removed_NA_series <- function(series_list,
                                   k_na = 0.125) {
  
  df <- bind_rows(series_list)
  
  removed_NA <- df %>%
    group_by(CODE_CNES) %>%
    summarise(
      prop_na = mean(is.na(MORTALITY_NEO_ALL)),
      .groups = "drop"
    ) %>%
    filter(prop_na >= k_na)
  
  
  plot_df <- df %>%
    inner_join(
      removed_NA %>% select(CODE_CNES, prop_na),
      by = "CODE_CNES"
    )
  
  
  ggplot(
    plot_df,
    aes(
      x = date,
      y = MORTALITY_NEO_ALL
    )
  ) +
    geom_line(
      linewidth = 0.6
    ) +
    geom_point(
      data = plot_df %>% filter(is.na(MORTALITY_NEO_ALL)),
      aes(y = 0),
      color = "red",
      size = 1.5
    ) +
    facet_wrap(
      ~ CODE_CNES,
      scales = "free_y",
      ncol = 3,
      labeller = labeller(CODE_CNES = function(x) "")
    ) +
    theme_minimal() +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      strip.text = element_blank(),
      strip.background = element_blank()
    )
}


#############################
plot_removed_zero_series <- function(series_list,
                                     k_zero = 0.875) {
  
  df <- bind_rows(series_list)
  
  removed_zero <- df %>%
    group_by(CODE_CNES) %>%
    summarise(
      prop_zero = mean(MORTALITY_NEO_ALL == 0, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(prop_zero >= k_zero)
  
  
  plot_df <- df %>%
    inner_join(
      removed_zero %>% select(CODE_CNES, prop_zero),
      by = "CODE_CNES"
    )
  
  
  ggplot(
    plot_df,
    aes(
      x = date,
      y = MORTALITY_NEO_ALL
    )
  ) +
    geom_line(
      linewidth = 0.6
    ) +
    facet_wrap(
      ~ CODE_CNES,
      scales = "free_y",
      ncol = 5,
      labeller = labeller(CODE_CNES = function(x) "")
    ) +
    theme_minimal() +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      strip.text = element_blank(),
      strip.background = element_blank()
    )
}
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
  if (show_plots) {
    
    print(
      plot_prop_histogram(
        prop_df,
        "prop_na",
        k_na,
        "Proporção de NA"
      )
    )
    
    print(
      plot_prop_histogram(
        prop_df,
        "prop_zero",
        k_zero,
        "Proporção de zeros"
      )
    )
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
    prop_df = prop_df
  ))
}







#--------------------------------------------------
# Proporção de NA
#--------------------------------------------------
calc_prop_na <- function(df) {
  df %>%
    group_by(CODE_CNES) %>%
    summarise(prop_na = mean(is.na(MORTALITY_NEO_ALL)), .groups = "drop")
}

#--------------------------------------------------
# Proporção de zeros
#--------------------------------------------------
calc_prop_zero <- function(df) {
  df %>%
    group_by(CODE_CNES) %>%
    summarise(prop_zero = mean(MORTALITY_NEO_ALL == 0, na.rm = TRUE), .groups = "drop")
}

#--------------------------------------------------
# Filtrar CNES baseado em proporção
#--------------------------------------------------
get_cnes_by_threshold <- function(prop_df, var, k) {
  prop_df %>%
    filter(.data[[var]] >= k) %>%
    pull(CODE_CNES)
}

#--------------------------------------------------
# Função principal ( não usado )
#--------------------------------------------------
filter_by_proportion <- function(df, k_na = 0.125, k_zero = 0.875, verbose = TRUE) {
  
  #-------------------------------
  # Filtro por NA
  prop_na <- calc_prop_na(df)
  cnes_na <- get_cnes_by_threshold(prop_na, "prop_na", k_na)
  
  n_antes <- n_distinct(df$CODE_CNES)
  
  df_filtered <- df %>%
    filter(!(CODE_CNES %in% cnes_na))
  
  n_depois <- n_distinct(df_filtered$CODE_CNES)
  
  if (verbose) {
    cat("Filtro por proporção de NA\n")
    cat(paste0("Antes: ", n_antes,
               " | Depois: ", n_depois,
               " | Removidos: ", n_antes - n_depois,
               " | Proporção: ", round((n_antes - n_depois)/n_antes, 3), "\n\n"))
  }
  
  #-------------------------------
  # Filtro por zeros
  prop_zero <- calc_prop_zero(df_filtered)
  cnes_zero <- get_cnes_by_threshold(prop_zero, "prop_zero", k_zero)
  
  n_antes <- n_distinct(df_filtered$CODE_CNES)
  
  df_filtered <- df_filtered %>%
    filter(!(CODE_CNES %in% cnes_zero))
  
  n_depois <- n_distinct(df_filtered$CODE_CNES)
  
  if (verbose) {
    cat("Filtro por proporção de zeros\n")
    cat(paste0("Antes: ", n_antes,
               " | Depois: ", n_depois,
               " | Removidos: ", n_antes - n_depois,
               " | Proporção: ", round((n_antes - n_depois)/n_antes, 3), "\n"))
  }
  
  return(df_filtered)
}
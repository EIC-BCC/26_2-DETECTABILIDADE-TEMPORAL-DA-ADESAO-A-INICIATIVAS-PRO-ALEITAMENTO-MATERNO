
# hospital_series_base <- analysis_base %>%
#   group_split(CODE_CNES) %>%
#   map(create_hospital_series,
#       start_date = as.Date("2006-01-01")) %>%
#   compact()

hs_base <- analysis_base %>%
  group_split(CODE_CNES) %>%
  map(create_hospital_series) %>%
  compact()


hs_base <- hs_base %>%
  map(~ .x %>%
        filter_series_by_proportion()
  ) %>%
  compact()

com_NA <- which(sapply(hs_base, function(x)
  any(is.na(x$MORTALITY_NEO_ALL))
))


smooth_teste <- function(df, smooth_k = 12) {
  
  #--------------------------------------
  # smoothing
  df <- df %>%
    mutate(
      mortality_smoothed = zoo::rollapply(
        MORTALITY_NEO_ALL,
        width = smooth_k,
        FUN = function(x) mean(x, na.rm = TRUE),
        align = "right",
        fill = "extend"
      )
    )
  
  return(df)
}

hs_teste <- hs_base %>%
  map(~ .x %>%
        smooth_teste()
  ) %>%
  compact()


hs_final <- hs_base %>%
  map(~ .x %>%
        finalize_hospital_series()
  ) %>%
  compact()




print("hospital_series NA:")
print(which(
  map_lgl(hs_final, ~ any(is.na(.x$mortality_smoothed)))
))

print("hs_teste NA:")
print(which(
  map_lgl(hs_teste, ~ any(is.na(.x$mortality_smoothed)))
))

t <- function(df, n){
  dados <- df[[n]]
  
  na_pos <- dados %>%
    filter(is.na(mortality_smoothed))
  
  p<- plot_ts(dados$date,dados$mortality_smoothed)+
    geom_point(
      data = na_pos,
      aes(date, 0),
      color = "red",
      size = 3,
      inherit.aes = FALSE
    )
  print(p)
}
t(hs_final,81)
t(hs_teste,81)






##########################################
plots_compare <- map(com_NA, function(i) {
  
  original_df <- hs_base[[i]]
  teste_df    <- hs_teste[[i]]
  final_df    <- hs_final[[i]]
  
  #----------------------------------------------------------
  # base longa para ggplot
  plot_df <- tibble(
    date = original_df$date,
    
    original = original_df$MORTALITY_NEO_ALL,
    
    smooth_only = teste_df$mortality_smoothed,
    
    locf_smooth = final_df$mortality_smoothed
  ) %>%
    pivot_longer(
      cols = -date,
      names_to = "serie",
      values_to = "value"
    )
  
  #----------------------------------------------------------
  # posições dos NA originais
  na_points <- original_df %>%
    filter(is.na(MORTALITY_NEO_ALL))
  
  #----------------------------------------------------------
  p <- ggplot(plot_df, aes(x = date, y = value)) +
    
    geom_line(
      color = "steelblue",
      linewidth = 0.7
    ) +
    
    geom_point(
      data = na_points,
      aes(x = date, y = 0),
      inherit.aes = FALSE,
      color = "red",
      size = 2
    ) +
    
    facet_wrap(
      ~ serie,
      ncol = 1,
      scales = "fixed"
    ) +
    
    labs(
      title = paste0(
        "Serie [[", i, "]] - CNES ",
        unique(original_df$CODE_CNES)
      ),
      subtitle = "Vermelho = posição dos NA na série original",
      x = NULL,
      y = "MORTALITY_NEO_ALL"
    ) +
    
    theme_minimal(base_size = 12)
  
  return(p)
})

#------------------------------------------------------------
# imprimir todos
walk(plots_compare, print)
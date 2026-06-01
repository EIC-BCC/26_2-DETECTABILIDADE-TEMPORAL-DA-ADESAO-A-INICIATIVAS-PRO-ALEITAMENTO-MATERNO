config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)



plot_one_case_with_k <- function(cnes, model_name = "hcp_scp", ks = c(6, 12, 24)) {
  
  series_df <- hospital_series[[cnes]]
  detection_obj <- detections[[cnes]][[model_name]]
  
  if (is.null(series_df) || is.null(detection_obj$detection)) {
    return(NULL)
  }
  
  # métricas
  metrics_df <- evaluation_summary %>%
    filter(
      CODE_CNES == cnes,
      model == model_name,
      k %in% ks
    ) %>%
    arrange(k)
  
  # índices dos eventos reais
  event_idx <- which(series_df$event_any)
  
  if (length(event_idx) == 0) return(NULL)
  
  # criar janelas ao redor dos eventos (CORRETO)
  window_df <- do.call(rbind, lapply(ks, function(k_val) {
    
    do.call(rbind, lapply(event_idx, function(i) {
      
      start_i <- max(1, i - k_val)
      end_i   <- min(nrow(series_df), i + k_val)
      
      data.frame(
        k = factor(k_val),
        start = series_df$date[start_i],
        end   = series_df$date[end_i]
      )
    }))
    
  }))
  
  # texto métricas
  metrics_text <- metrics_df %>%
    mutate(
      label = paste0(
        "k=", k,
        " | P=", round(precision, 3),
        " R=", round(recall, 3),
        " F1=", round(f1, 3)
      )
    ) %>%
    pull(label) %>%
    paste(collapse = "\n")
  
  p <- harbinger::har_plot(
    detection_obj$fitted_model,
    series_df$mortality_smoothed,
    detection_obj$detection,
    series_df$event_any,
    idx = series_df$date
  ) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    ggtitle(
      paste("CNES", cnes),
      subtitle = paste(model_name, "\n", metrics_text)
    ) +
    
    # eventos reais (linha azul)
    geom_vline(
      data = series_df %>% filter(event_any),
      aes(xintercept = date),
      color = "blue",
      linewidth = 0.5
    ) +
    
    # janelas SoftED (ao redor dos eventos)
    geom_rect(
      data = window_df,
      aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = k),
      alpha = 0.12,
      inherit.aes = FALSE
    ) +
    
    scale_fill_manual(values = c("6" = "yellow", "12" = "orange", "24" = "red"))
  
  
  out_dir <- file.path(plots_dir, paste0("07.2.1_",model_name))
  
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  ggsave(
    filename = file.path(out_dir, paste0(cnes, "_", model_name, "_k_windows.png")),
    plot = p,
    width = 14,
    height = 7,
    dpi = 300
  )
  
  p
}



###################################################

eval_1 <- evaluation_summary %>%
  group_by(model, k) %>%
  summarise(
    mean_f1 = mean(f1, na.rm = TRUE),
    mean_precision = mean(precision, na.rm = TRUE),
    mean_recall = mean(recall, na.rm = TRUE),
    .groups = "drop"
  )

df_check <- eval_1 %>%
  arrange(model, k) %>%
  group_by(model) %>%
  mutate(
    prev_k = lag(k),
    prev_f1 = lag(mean_f1),
    violation = mean_f1 < prev_f1 
  ) %>%
  ungroup()

# dataframe só com os casos problemáticos
violations_df <- df_check %>%
  filter(violation == TRUE) %>%
  select(model, prev_k, k, prev_f1, mean_f1)



cases_by_model <- evaluation_summary %>%
  filter(
    model %in% violations_df$model,
    !is.nan(f1),
    !is.na(f1)
  ) %>%
  group_by(model) %>%
  summarise(cases = list(unique(CODE_CNES)), .groups = "drop")

walk2(cases_by_model$model, cases_by_model$cases, function(m, cases) {
  selected_cases <- cases[seq_len(min(10, length(cases)))]
  walk(selected_cases, ~plot_one_case_with_k(.x, model_name = m))
})












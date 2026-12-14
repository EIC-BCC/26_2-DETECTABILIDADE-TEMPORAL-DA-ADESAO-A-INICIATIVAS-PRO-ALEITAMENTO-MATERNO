config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

CNES_sample <- c("2273748", "2781859", "2079720")

for (cnes in CNES_sample) {
  
  series_df <- hospital_series[[cnes]]
  
  plots_list <- list()
  
  for (model_name in names(models)) {
    
    model <- models[[model_name]]
    
    # Ajustar modelo e detectar eventos
    signal <- series_df$mortality_smoothed
    
    fitted_model <- fit(model, signal)
    detection <- harbinger::detect(fitted_model, signal)
    
    # Gerar gráfico
    p <- harbinger::har_plot(
      fitted_model,
      signal,
      detection,
      series_df$event_any,
      idx = series_df$date
    ) +
      ggtitle(
        paste("CNES", cnes),
        subtitle = model_name
      ) +
      geom_vline(
        data = series_df %>% dplyr::filter(event_IHAC %in% TRUE),
        aes(xintercept = date, color = "IHAC"),
        linewidth = 0.6
      ) +
      geom_vline(
        data = series_df %>% dplyr::filter(event_BLH %in% TRUE),
        aes(xintercept = date, color = "BLH"),
        linewidth = 0.6
      ) +
      geom_vline(
        data = series_df %>% dplyr::filter(event_MC %in% TRUE),
        aes(xintercept = date, color = "MC"),
        linewidth = 0.6
      ) +
      scale_color_manual(
        name = "Campanhas",
        values = c(
          "IHAC" = "#D55E00",
          "BLH" = "#009E73",
          "MC" = "#CC79A7"
        ),
        breaks = c("IHAC", "BLH", "MC")
      ) +
      theme(
        plot.title = element_blank()
      )
    
    plots_list[[model_name]] <- p
  }
  
  # Combinar os nove detectores
  combined_plot <- patchwork::wrap_plots(
    plots_list,
    ncol = 3,
    nrow = 3,
    guides = "collect"
  ) +
    patchwork::plot_annotation(
      title = paste("CNES", cnes)
    ) &
    theme(
      legend.position = "bottom"
    )
  
  # Exibir
  print(combined_plot)
  
  # Salvar
  out_dir <- file.path(plots_dir, "07.1_case_studies")
  
  dir.create(
    out_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  ggsave(
    filename = file.path(
      out_dir,
      paste0(cnes, "_all_detectors.pdf")
    ),
    plot = combined_plot,
    width = 11,
    height = 7,
    dpi = 300
  )
}
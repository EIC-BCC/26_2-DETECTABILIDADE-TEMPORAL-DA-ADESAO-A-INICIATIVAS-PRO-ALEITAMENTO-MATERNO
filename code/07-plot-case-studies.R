config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

hospital_series <- load_object("hospital_series.rds")
detections <- load_object("detections.rds")

plot_one_case <- function(cnes, model_name = "hcp_pelt") {
  series_df <- hospital_series[[cnes]]
  detection_obj <- detections[[cnes]][[model_name]]

  if (is.null(series_df) || is.null(detection_obj$detection)) {
    return(NULL)
  }

  p <- harbinger::har_plot(
    detection_obj$fitted_model,
    series_df$mortality_smoothed,
    detection_obj$detection,
    series_df$event_any,
    idx = series_df$date
  ) +
    ggtitle(paste("CNES", cnes), subtitle = model_name) +
    geom_vline(
      data = series_df %>% filter(event_any),
      aes(xintercept = date),
      color = "blue",
      linewidth = 0.4
    )

  ggsave(
    filename = file.path(plots_dir, paste0(cnes, "_", model_name, ".png")),
    plot = p,
    width = 14,
    height = 7,
    dpi = 300
  )

  p
}

case_candidates <- names(hospital_series)[seq_len(min(10, length(hospital_series)))]
walk(case_candidates, plot_one_case)

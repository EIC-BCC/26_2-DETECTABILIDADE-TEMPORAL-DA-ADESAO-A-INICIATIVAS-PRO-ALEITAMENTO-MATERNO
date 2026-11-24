config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)


hospital_series <- load_object("04-hospital_series.rds")
detections <- load_object("05-detections.rds")
evaluation_summary <- load_object("06-evaluation_summary.rds")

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
    scale_x_date(
      date_breaks = "1 year",
      date_labels = "%Y"
    ) +
    ggtitle(
      paste("CNES", cnes),
      subtitle = model_name
    ) +
    geom_vline(
      data = series_df %>% filter(event_IHAC %in% TRUE),
      aes(xintercept = date, color = "IHAC"),
      linewidth = 0.6
    ) +
    geom_vline(
      data = series_df %>% filter(event_BLH %in% TRUE),
      aes(xintercept = date, color = "BLH"),
      linewidth = 0.6
    ) +
    geom_vline(
      data = series_df %>% filter(event_MC %in% TRUE),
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
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1
      )
    )
  
  out_dir <- file.path(plots_dir, paste0("07.1_",model_name))
  
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  ggsave(
    filename = file.path(
      out_dir,
      paste0(cnes, "_", model_name, ".pdf")
    ),
    plot = p,
    width = 8,
    height = 4,
    dpi = 300
  )

  p
}

# case_candidates <- names(hospital_series)[seq_len(min(10, length(hospital_series)))]

MODEL <- "hcp_cf_lr"
# hcp_cf_lr

valid_cases <- evaluation_summary %>%
  dplyr::filter(
    model == MODEL,
    !is.nan(f1),
    !is.na(f1)
  ) %>%
  dplyr::pull(CODE_CNES) %>%
  unique()
valid_cases <- intersect(valid_cases, names(hospital_series))

case_candidates <- valid_cases[seq_len(min(10, length(valid_cases)))]

# walk(case_candidates, plot_one_case)
walk(case_candidates, ~plot_one_case(.x, model_name = MODEL))

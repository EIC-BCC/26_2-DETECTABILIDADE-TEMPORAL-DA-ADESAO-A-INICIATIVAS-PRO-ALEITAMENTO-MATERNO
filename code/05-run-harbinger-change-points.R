config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

hospital_series <- load_object("hospital_series.rds")

models <- list(
  hcp_binseg = harbinger::hcp_binseg(Q = 20),
  hcp_cf_arima = harbinger::hcp_cf_arima(),
  hcp_cf_ets = harbinger::hcp_cf_ets(),
  hcp_cf_lr = harbinger::hcp_cf_lr(),
  hcp_garch = harbinger::hcp_garch(),
  hcp_gft = harbinger::hcp_gft(),
  hcp_pelt = harbinger::hcp_pelt(),
  hcp_scp = harbinger::hcp_scp()
)

run_detector <- function(model, series_df, target_col = "mortality_smoothed") {
  signal <- series_df[[target_col]]

  fitted_model <- fit(model, signal)
  detection <- harbinger::detect(fitted_model, signal)

  detected_idx <- which(detection$event)
  detected_dates <- series_df$date[detected_idx]

  list(
    fitted_model = fitted_model,
    detection = detection,
    detected_idx = detected_idx,
    detected_dates = detected_dates
  )
}

detections <- imap(hospital_series, function(series_df, cnes) {
  imap(models, function(model, model_name) {
    result <- tryCatch(
      run_detector(model, series_df),
      error = function(e) {
        list(error = e$message, detection = NULL, detected_idx = integer(), detected_dates = as.Date(character()))
      }
    )

    c(result, list(model_name = model_name, CODE_CNES = cnes))
  })
})

save_object(detections, "detections.rds")

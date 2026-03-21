config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

hospital_series <- load_object("hospital_series.rds")
detections <- load_object("detections.rds")

evaluate_one <- function(series_df, detection_obj, k_values = c(6, 12, 24)) {
  if (is.null(detection_obj$detection)) {
    return(tibble(
      k = k_values,
      precision = NA_real_,
      recall = NA_real_,
      f1 = NA_real_
    ))
  }

  map_dfr(k_values, function(k) {
    evaluation <- harbinger::evaluate(
      harbinger::har_eval_soft(k = k),
      detection_obj$detection$event,
      series_df$event_any
    )

    tibble(
      k = k,
      precision = evaluation$confMatrix$precision %||% NA_real_,
      recall = evaluation$confMatrix$recall %||% NA_real_,
      f1 = evaluation$confMatrix$f1 %||% NA_real_
    )
  })
}

classify_relative_position <- function(event_date, detected_dates, windows = c(6, 12, 24)) {
  if (length(detected_dates) == 0 || is.na(event_date)) {
    return(tibble(window = windows, before = 0L, after = 0L, coincident = 0L))
  }

  map_dfr(windows, function(w) {
    diff_months <- round(interval(event_date, detected_dates) / months(1))
    tibble(
      window = w,
      before = sum(diff_months < 0 & abs(diff_months) <= w),
      after = sum(diff_months > 0 & abs(diff_months) <= w),
      coincident = sum(diff_months == 0)
    )
  })
}

evaluation_summary <- imap_dfr(detections, function(model_results, cnes) {
  series_df <- hospital_series[[cnes]]

  imap_dfr(model_results, function(detection_obj, model_name) {
    evaluate_one(series_df, detection_obj) %>%
      mutate(CODE_CNES = cnes, model = model_name, .before = 1)
  })
})

campaign_events <- bind_rows(lapply(hospital_series, function(df) {
  tibble(
    CODE_CNES = df$CODE_CNES[[1]],
    campaign = c("IHAC", "BLH", "MC"),
    event_date = c(df$cred_IHAC[[1]], df$cred_BLH[[1]], df$cred_MC[[1]])
  )
})) %>%
  filter(!is.na(event_date))

campaign_summary <- imap_dfr(detections, function(model_results, cnes) {
  event_rows <- campaign_events %>% filter(CODE_CNES == cnes)

  imap_dfr(model_results, function(detection_obj, model_name) {
    event_rows %>%
      group_by(campaign) %>%
      group_modify(~ classify_relative_position(.x$event_date[[1]], detection_obj$detected_dates)) %>%
      ungroup() %>%
      mutate(CODE_CNES = cnes, model = model_name, .before = 1)
  })
}) %>%
  group_by(model, campaign, window) %>%
  summarise(
    before = sum(before, na.rm = TRUE),
    after = sum(after, na.rm = TRUE),
    coincident = sum(coincident, na.rm = TRUE),
    .groups = "drop"
  )

save_object(evaluation_summary, "evaluation_summary.rds")
readr::write_csv(campaign_summary, file.path(output_dir, "campaign_summary.csv"))

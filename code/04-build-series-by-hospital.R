config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

analysis_base <- load_object("analysis_base.rds")

create_hospital_series <- function(df, start_date = as.Date("2006-01-01"), smooth_k = 12) {
  hospital_df <- df %>%
    filter(date >= start_date) %>%
    select(
      CODE_CNES,
      date,
      MORTALITY_NEO_ALL,
      NU_LB_ALL,
      NU_DEATH_NEO_ALL,
      starts_with("cred_"),
      starts_with("event_"),
      campaign_label
    ) %>%
    arrange(date)

  if (nrow(hospital_df) == 0 || !any(hospital_df$event_any, na.rm = TRUE)) {
    return(NULL)
  }

  if (all(is.na(hospital_df$MORTALITY_NEO_ALL))) {
    return(NULL)
  }

  first_valid <- which(!is.na(hospital_df$MORTALITY_NEO_ALL))[1]
  last_valid <- tail(which(!is.na(hospital_df$MORTALITY_NEO_ALL)), 1)

  hospital_df <- hospital_df[first_valid:last_valid, , drop = FALSE]
  hospital_df$MORTALITY_NEO_ALL[is.na(hospital_df$MORTALITY_NEO_ALL)] <- 0

  hospital_df <- hospital_df %>%
    mutate(
      mortality_smoothed = zoo::rollmean(
        MORTALITY_NEO_ALL,
        k = smooth_k,
        fill = "extend",
        align = "right"
      )
    )

  hospital_df
}

hospital_series <- analysis_base %>%
  group_split(CODE_CNES) %>%
  map(create_hospital_series) %>%
  compact()

names(hospital_series) <- map_chr(hospital_series, ~ .x$CODE_CNES[[1]])

save_object(hospital_series, "hospital_series.rds")

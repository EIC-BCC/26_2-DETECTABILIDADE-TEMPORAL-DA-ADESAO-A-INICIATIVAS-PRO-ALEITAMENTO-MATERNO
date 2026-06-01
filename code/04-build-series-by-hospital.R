config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

analysis_base <- load_object("analysis_base.rds")

##-----------------------------------
create_hospital_series <- function(df, start_date = as.Date("2000-01-01"), smooth_k = 12) {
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
  
  ##--------------------------------------
  # first_valid <- which(!is.na(hospital_df$MORTALITY_NEO_ALL))[1]
  # last_valid <- tail(which(!is.na(hospital_df$MORTALITY_NEO_ALL)), 1)
  
  # NU_LB_ALL != 0 ou NU_DEATH_NEO_ALL != 0
  first_valid <- which(hospital_df$NU_LB_ALL != 0 | hospital_df$NU_DEATH_NEO_ALL != 0)[1]
  last_valid <- tail(which(hospital_df$NU_LB_ALL != 0 | hospital_df$NU_DEATH_NEO_ALL != 0), 1)
  
  hospital_df <- hospital_df[first_valid:last_valid, , drop = FALSE]
  
  if (!any(hospital_df$event_any, na.rm = TRUE)) {
    return(NULL)
  }
  ##--------------------------------------
  # hospital_df$MORTALITY_NEO_ALL[is.na(hospital_df$MORTALITY_NEO_ALL)] <- 0
  
  ## Quando NU_LB_ALL == 0 e NU_DEATH_NEO_ALL == 0, -> MORTALITY_NEO_ALL == 0
  hospital_df$MORTALITY_NEO_ALL <- with(hospital_df, ifelse(
    NU_LB_ALL == 0 & NU_DEATH_NEO_ALL == 0, #SE
    0,                          # Muda para 0
    MORTALITY_NEO_ALL           # Mantém o valor original
  ))
  
  hospital_df
}

##-----------------------------------
filter_series_by_proportion <- function(df, k_na = 0.125, k_zero = 0.875) {
  
  prop_na   <- mean(is.na(df$MORTALITY_NEO_ALL))
  prop_zero <- mean(df$MORTALITY_NEO_ALL == 0, na.rm = TRUE)
  
  if (prop_na >= k_na) return(NULL)
  if (prop_zero >= k_zero) return(NULL)
  
  return(df)
}

##-----------------------------------
finalize_hospital_series <- function(df, smooth_k = 12) {
  
  #--------------------------------------
  # LOCF
  df$MORTALITY_NEO_locf <- zoo::na.locf(df$MORTALITY_NEO_ALL, na.rm = FALSE)
  
  #--------------------------------------
  # smoothing
  df <- df %>%
    mutate(
      mortality_smoothed = zoo::rollmean(
        MORTALITY_NEO_locf,
        k = smooth_k,
        fill = "extend",
        align = "right"
      )
    )
  
  return(df)
}

###################################################################################

hospital_series_base <- analysis_base %>%
  group_split(CODE_CNES) %>%
  map(create_hospital_series) %>%
  compact()

##-----------------------------------
## PLOT HISTOGRAMA
source(file.path("code", "04.2-histograma.R"))

diag <- diagnose_series_quality(hospital_series_base)

##-----------------------------------

hospital_series <- hospital_series_base %>%
  map(~ .x %>%
        filter_series_by_proportion() %>%
        { if (is.null(.)) NULL else finalize_hospital_series(.) }
  ) %>%
  compact()



names(hospital_series) <- map_chr(hospital_series, ~ .x$CODE_CNES[[1]])

save_object(hospital_series, "hospital_series.rds")

rm(hospital_series_base)
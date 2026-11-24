config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

mortality_data_all <- load_object("02-mortality_data_all.rds")

required_columns <- c(
  "YEAR",
  "MONTH",
  "CODE_CNES",
  "cred_IHAC",
  "cred_BLH",
  "cred_MC",
  "NU_LB_ALL",
  "NU_DEATH_NEO_ALL",
  "MORTALITY_NEO_ALL"
)

missing_columns <- setdiff(required_columns, names(mortality_data_all))
if (length(missing_columns) > 0) {
  stop("Colunas ausentes na base atual: ", paste(missing_columns, collapse = ", "))
}

analysis_base <- mortality_data_all %>%
  mutate(
    CODE_CNES = str_pad(as.character(CODE_CNES), width = 7, side = "left", pad = "0"),
    YEAR = as.integer(YEAR),
    MONTH = as.integer(MONTH),
    date = as.Date(sprintf("%04d-%02d-01", YEAR, MONTH)),
    cred_IHAC = suppressWarnings(as.Date(cred_IHAC)),
    cred_BLH = suppressWarnings(as.Date(cred_BLH)),
    cred_MC = suppressWarnings(as.Date(cred_MC)),
    event_IHAC = !is.na(cred_IHAC) & floor_date(cred_IHAC, "month") == date,
    event_BLH = !is.na(cred_BLH) & floor_date(cred_BLH, "month") == date,
    event_MC = !is.na(cred_MC) & floor_date(cred_MC, "month") == date,
    event_any = event_IHAC | event_BLH | event_MC,
    campaign_label = case_when(
      event_IHAC & event_BLH & event_MC ~ "IHAC;BLH;MC",
      event_IHAC & event_BLH ~ "IHAC;BLH",
      event_IHAC & event_MC ~ "IHAC;MC",
      event_BLH & event_MC ~ "BLH;MC",
      event_IHAC ~ "IHAC",
      event_BLH ~ "BLH",
      event_MC ~ "MC",
      TRUE ~ NA_character_
    )
  ) %>%
  arrange(CODE_CNES, date)

save_object(analysis_base, "03-analysis_base.rds")

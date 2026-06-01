config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)



#####################################################
build_geo_series <- function(hospital_series) {
  geo_ref <- analysis_base %>%
    dplyr::select(CODE_CNES, CODE_MUNIC, uf_code) %>%
    dplyr::distinct()
  
  hospital_series_geo <- purrr::map(hospital_series, function(df) {
    
    geo <- geo_ref %>%
      dplyr::filter(CODE_CNES == df$CODE_CNES[[1]])
    
    df %>%
      dplyr::mutate(
        CODE_MUNIC = geo$CODE_MUNIC,
        uf_code = geo$uf_code
      )
  })
  
  dplyr::bind_rows(hospital_series_geo)
}

#####################################################
aggregate_by_municipality <- function(dados_series_geo) {
  
  dados_series_geo %>%
    dplyr::group_by(CODE_MUNIC, date) %>%
    dplyr::summarise(
      mortality = mean(mortality_smoothed, na.rm = TRUE),
      events = sum(event_any, na.rm = TRUE),
      n_cnes = dplyr::n_distinct(CODE_CNES),
      .groups = "drop"
    )
}

#####################################################
aggregate_by_uf <- function(dados_series_geo) {
  
  dados_series_geo %>%
    dplyr::group_by(uf_code, date) %>%
    dplyr::summarise(
      mortality = mean(mortality_smoothed, na.rm = TRUE),
      events = sum(event_any, na.rm = TRUE),
      n_cnes = dplyr::n_distinct(CODE_CNES),
      .groups = "drop"
    )
}

#####################################################
plot_uf_series <- function(uf_summary) {
  
  ggplot2::ggplot(uf_summary, ggplot2::aes(x = date, y = mortality, color = uf_code)) +
    ggplot2::geom_line() +
    ggplot2::facet_wrap(~ uf_code, scales = "free_y") +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      title = "Mortalidade suavizada por UF",
      x = "Data",
      y = "Mortalidade média"
    )
}

#####################################################
create_geo_snapshot <- function(dados_series_geo, date_value = NULL) {
  
  if (is.null(date_value)) {
    date_value <- max(dados_series_geo$date, na.rm = TRUE)
  }
  
  dados_series_geo %>%
    dplyr::filter(date == date_value) %>%
    dplyr::group_by(CODE_MUNIC, uf_code) %>%
    dplyr::summarise(
      mortality = mean(mortality_smoothed, na.rm = TRUE),
      events = sum(event_any, na.rm = TRUE),
      .groups = "drop"
    )
}




#####################################################
dados_series_geo <- build_geo_series(hospital_series)

mun_summary <- aggregate_by_municipality(dados_series_geo)
uf_summary  <- aggregate_by_uf(dados_series_geo)

plot_uf_series(uf_summary)

snapshot <- create_geo_snapshot(dados_series_geo)


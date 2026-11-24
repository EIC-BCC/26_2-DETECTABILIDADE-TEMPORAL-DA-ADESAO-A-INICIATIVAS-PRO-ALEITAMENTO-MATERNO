config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

library(purrr)
library(furrr)
library(future)
library(parallelly)

hospital_series <- load_object("04-hospital_series.rds")

hospital_series <- hospital_series[130]

models <- list(
  hcp_binseg = harbinger::hcp_binseg(Q = 6),
  hcp_cf_arima = harbinger::hcp_cf_arima(),
  hcp_cf_ets = harbinger::hcp_cf_ets(),
  hcp_cf_lr = harbinger::hcp_cf_lr(),
  hcp_garch = harbinger::hcp_garch(),
  hcp_gft = harbinger::hcp_gft(),
  hcp_pelt = harbinger::hcp_pelt(),
  hcp_scp = harbinger::hcp_scp(),
  hcp_joinpoint = harbinger::hcp_joinpoint()
)

run_detector <- function(model, series_df,
                         target_col = "mortality_smoothed") {
  signal <- series_df[[target_col]]
  
  fitted_model <- fit(model, signal)
  detection <- harbinger::detect(fitted_model, signal)
  
  detected_idx <- which(detection$event)
  
  list(
    fitted_model = fitted_model,
    detection = detection,
    detected_idx = detected_idx,
    detected_dates = series_df$date[detected_idx]
  )
}

# Número de processos paralelos
n_workers <- min(
  4L,
  max(1L, parallelly::availableCores() - 1L)
)

message("Número de workers: ", n_workers)
message("Total de hospitais: ", length(hospital_series))

# Cada worker processa um hospital por vez
future::plan(future::multisession, workers = n_workers)

inicio_total <- Sys.time()

detections <- tryCatch(
  furrr::future_imap(
    hospital_series,
    function(series_df, cnes) {
      
      message("Iniciando hospital: ", cnes, " | ", Sys.time())
      
      resultado_hospital <- purrr::imap(
        models,
        function(model, model_name) {
          
          inicio <- Sys.time()
          
          message(
            "Iniciando | Hospital: ", cnes,
            " | Modelo: ", model_name,
            " | ", inicio
          )
          
          resultado <- tryCatch(
            run_detector(model, series_df),
            error = function(e) {
              list(
                error = conditionMessage(e),
                detection = NULL,
                detected_idx = integer(),
                detected_dates = as.Date(character())
              )
            }
          )
          
          message(
            "Finalizado | Hospital: ", cnes,
            " | Modelo: ", model_name,
            " | Duração: ",
            round(as.numeric(difftime(
              Sys.time(), inicio, units = "secs"
            )), 2),
            " segundos"
          )
          
          c(resultado, list(
            model_name = model_name,
            CODE_CNES = cnes
          ))
        }
      )
      
      resultado_hospital
    },
    .options = furrr::furrr_options(
      packages = c("harbinger", "purrr")
    )
  ),
  finally = {
    future::plan(future::sequential)
  }
)

message(
  "Tempo total: ",
  round(as.numeric(difftime(
    Sys.time(), inicio_total, units = "mins"
  )), 2),
  " minutos"
)

#save_object(detections, "05-detections.rds")

config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

analysis_base <- load_object("03-analysis_base.rds")
hospital_series <- load_object("04-hospital_series.rds")

################################################################################


cnes_hospital <- names(hospital_series)


hospital_info <- analysis_base %>%
  filter(CODE_CNES %in% cnes_hospital) %>%
  group_by(CODE_CNES) %>%
  summarise(
    
    # Identificação/localização
    CODE_MUNIC = first(na.omit(CODE_MUNIC)),
    uf_code    = first(na.omit(uf_code)),
    LAT_GIS    = first(na.omit(LAT_GIS)),
    LNG_GIS    = first(na.omit(LNG_GIS)),
    
    # Número de nascimentos
    nascimentos_total = sum(
      NU_LB_ALL,
      na.rm = TRUE
    ),
    nascimentos_media = mean(
      NU_LB_ALL,
      na.rm = TRUE
    ),
    nascimentos_sd = sd(
      NU_LB_ALL,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


hospital_period <- map_dfr(hospital_series, function(df) {
  
  tibble(
    CODE_CNES = first(df$CODE_CNES),
    data_inicio = min(df$date, na.rm = TRUE),
    data_fim = max(df$date, na.rm = TRUE),
    n_meses = n_distinct(df$date)
  )
})

hospital_annual <- analysis_base %>%
  filter(CODE_CNES %in% cnes_hospital) %>%
  group_by(CODE_CNES, YEAR) %>%
  summarise(
    nascimentos_ano = sum(NU_LB_ALL, na.rm = TRUE),
    obitos_ano = sum(NU_DEATH_NEO_ALL, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(CODE_CNES) %>%
  summarise(
    nascimentos_media_anual = mean(nascimentos_ano, na.rm = TRUE),
    obitos_media_anual = mean(obitos_ano, na.rm = TRUE),
    
    mortalidade = (obitos_media_anual / nascimentos_media_anual) * 1000,
    
    .groups = "drop"
  )




hospital_info <- hospital_info %>%
  left_join(
    hospital_annual,
    by = "CODE_CNES"
  ) %>%
  left_join(
    hospital_period,
    by = "CODE_CNES"
  )
  



hospital_info <- hospital_info %>%
  mutate(
    porte_anual = case_when(
      nascimentos_media_anual < 500 ~ "Pequeno Porte",
      nascimentos_media_anual < 1500 ~ "Porte I",
      nascimentos_media_anual < 3000 ~ "Porte II",
      nascimentos_media_anual >= 3000 ~ "Grande Porte",
      TRUE ~ NA_character_
    )
  )

hospital_info <- hospital_info %>%
  mutate(
    porte_anual = factor(
      porte_anual,
      levels = c(
        "Pequeno Porte",
        "Porte I",
        "Porte II",
        "Grande Porte"
      )
    )
  )


################################################################################
# Tabela


hospital_iniciativas <- analysis_base %>%
  filter(CODE_CNES %in% cnes_hospital) %>%
  group_by(CODE_CNES) %>%
  summarise(
    IHAC = any(!is.na(cred_IHAC)),
    BLH  = any(!is.na(cred_BLH)),
    MC   = any(!is.na(cred_MC)),
    
    .groups = "drop"
  )


hospital_info <- hospital_info %>%
  left_join(
    hospital_iniciativas,
    by = "CODE_CNES"
  ) %>%
  mutate(
    n_iniciativas = rowSums(
      cbind(IHAC, BLH, MC),
      na.rm = TRUE
    )
  )


tabela_porte_iniciativa <- hospital_info %>%
  group_by(porte = porte_anual) %>%
  summarise(
    N = n(),
    
    IHAC = sum(IHAC, na.rm = TRUE),
    IHAC_pct = round(IHAC / N * 100, 1),
    
    BLH = sum(BLH, na.rm = TRUE),
    BLH_pct = round(BLH / N * 100, 1),
    
    MC = sum(MC, na.rm = TRUE),
    MC_pct = round(MC / N * 100, 1),
    
    mais_uma_iniciativa = sum(n_iniciativas >= 2, na.rm = TRUE),
    mais_uma_iniciativa_pct = round(
      mais_uma_iniciativa / N * 100,1
    ),
    
    .groups = "drop"
  ) %>%
  bind_rows(
    hospital_info %>%
      summarise(
        porte = "Total",
        N = n(),
        
        IHAC = sum(IHAC, na.rm = TRUE),
        IHAC_pct = round(IHAC / N * 100, 1),
        
        BLH = sum(BLH, na.rm = TRUE),
        BLH_pct = round(BLH / N * 100, 1),
        
        MC = sum(MC, na.rm = TRUE),
        MC_pct = round(MC / N * 100, 1),
        
        mais_uma_iniciativa = sum(
          n_iniciativas >= 2,
          na.rm = TRUE
        ),
        mais_uma_iniciativa_pct = round(
          mais_uma_iniciativa / N * 100,1
        )
      )
  )


tabela_porte_medias <- hospital_info %>%
  group_by(porte = porte_anual) %>%
  summarise(
    N = n(),
    nascimentos_media = mean(
      nascimentos_media_anual,
      na.rm = TRUE
    ),
    obitos_media = mean(
      obitos_media_anual,
      na.rm = TRUE
    ),
    mortalidade = (
      obitos_media / nascimentos_media
    ) * 1000,
    .groups = "drop"
  ) %>%
  bind_rows(
    hospital_info %>%
      summarise(
        porte = "Total",
        N = n(),
        nascimentos_media = mean(
          nascimentos_media_anual,
          na.rm = TRUE
        ),
        obitos_media = mean(
          obitos_media_anual,
          na.rm = TRUE
        ),
        mortalidade = (
          obitos_media / nascimentos_media
        ) * 1000
      )
  )

save_object(hospital_info, "07.5-hospital_info.rds")
save_object(tabela_porte_iniciativa, "07.5-tabela_porte_iniciativa.rds")
save_object(tabela_porte_medias, "07.5-tabela_porte_medias.rds")


config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)


brasil_uf <- geobr::read_state(
  year = 2020,
  simplified = TRUE
)


uf_regiao <- brasil_uf %>%
  st_drop_geometry() %>%
  select(
    uf_code = code_state,
    uf = abbrev_state,
    regiao = name_region
  ) %>%
  distinct()

hospital_info_regiao <- hospital_info %>%
  left_join(
    uf_regiao,
    by = "uf_code"
  )



tabela_regiao_iniciativa <- hospital_info_regiao %>%
  group_by(regiao) %>%
  summarise(
    N = n(),
    
    # ------------------------------------------------------------------------
    # Iniciativas
    # ------------------------------------------------------------------------
    
    IHAC = sum(IHAC, na.rm = TRUE),
    IHAC_pct = round(IHAC / N * 100, 1),
    
    BLH = sum(BLH, na.rm = TRUE),
    BLH_pct = round(BLH / N * 100, 1),
    
    MC = sum(MC, na.rm = TRUE),
    MC_pct = round(MC / N * 100, 1),
    
    n_2mais_iniciativas = sum(
      n_iniciativas > 1,
      na.rm = TRUE
    ),
    n_2mais_iniciativas_pct = round(
      n_2mais_iniciativas / N * 100,
      1
    ),
    
    # ------------------------------------------------------------------------
    # Porte
    # ------------------------------------------------------------------------
    
    n_pequeno_porte = sum(
      porte_anual == "Pequeno Porte",
      na.rm = TRUE
    ),
    
    n_porte_I = sum(
      porte_anual == "Porte I",
      na.rm = TRUE
    ),
    
    n_porte_II = sum(
      porte_anual == "Porte II",
      na.rm = TRUE
    ),
    
    n_grande_porte = sum(
      porte_anual == "Grande Porte",
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------------------------
    # Médias
    # ------------------------------------------------------------------------
    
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
  arrange(regiao)



tabela_estado_iniciativa <- hospital_info_regiao %>%
  group_by(regiao, uf) %>%
  summarise(
    N = n(),
    
    # ------------------------------------------------------------------------
    # Iniciativas
    # ------------------------------------------------------------------------
    
    IHAC = sum(IHAC, na.rm = TRUE),
    IHAC_pct = round(IHAC / N * 100, 1),
    
    BLH = sum(BLH, na.rm = TRUE),
    BLH_pct = round(BLH / N * 100, 1),
    
    MC = sum(MC, na.rm = TRUE),
    MC_pct = round(MC / N * 100, 1),
    
    n_2mais_iniciativas = sum(
      n_iniciativas > 1,
      na.rm = TRUE
    ),
    n_2mais_iniciativas_pct = round(
      n_2mais_iniciativas / N * 100,
      1
    ),
    
    # ------------------------------------------------------------------------
    # Porte
    # ------------------------------------------------------------------------
    
    n_pequeno_porte = sum(
      porte_anual == "Pequeno Porte",
      na.rm = TRUE
    ),
    
    n_porte_I = sum(
      porte_anual == "Porte I",
      na.rm = TRUE
    ),
    
    n_porte_II = sum(
      porte_anual == "Porte II",
      na.rm = TRUE
    ),
    
    n_grande_porte = sum(
      porte_anual == "Grande Porte",
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------------------------
    # Médias
    # ------------------------------------------------------------------------
    
    nascimentos_media = mean(
      nascimentos_media_anual,
      na.rm = TRUE
    ),
    
    obitos_media = mean(
      obitos_media_anual,
      na.rm = TRUE
    ),
    
    mortalidade = sum(obitos_media_anual) / sum(nascimentos_media_anual) * 1000,
    
    .groups = "drop"
  ) %>%
  arrange(regiao, uf)


# ------------------------------------------------------------------------

tabela_regiao_iniciativas_latex <- tabela_regiao_iniciativa %>%
  transmute(
    Região = regiao,
    N = N,
    IHAC = IHAC,
    `IHAC (%)` = IHAC_pct,
    BLH = BLH,
    `BLH (%)` = BLH_pct,
    MC = MC,
    `MC (%)` = MC_pct,
    Múltiplas = n_2mais_iniciativas,
    `Múltiplas (%)` = n_2mais_iniciativas_pct
  ) %>%
  arrange(N)

tabela_regiao_caracteristicas_latex <- tabela_regiao_iniciativa %>%
  transmute(
    Região = regiao,
    N = N,
    `Peq. porte` = n_pequeno_porte,
    `Porte I` = n_porte_I,
    `Porte II` = n_porte_II,
    `Grande porte` = n_grande_porte,
    `Mortalidade` = mortalidade
  ) %>%
  arrange(N)




save_object(tabela_estado_iniciativa, "07.6-tabela_estado_iniciativa.rds")
save_object(tabela_regiao_iniciativa, "07.6-tabela_regiao_iniciativa.rds")
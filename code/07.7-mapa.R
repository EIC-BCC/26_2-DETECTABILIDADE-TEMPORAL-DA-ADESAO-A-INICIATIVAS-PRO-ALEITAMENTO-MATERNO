config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)



brasil_uf <- geobr::read_state(
  year = 2020,
  simplified = TRUE
)


criar_mapa_porte_anual <- function(
    hospital_info,
    brasil_uf,
    uf = NULL,
    titulo = NULL,
    subtitulo = NULL
) {
  
  # --------------------------------------------------------------------------
  # Seleciona estado ou Brasil
  # --------------------------------------------------------------------------
  
  if (!is.null(uf)) {
    
    codigo_uf <- brasil_uf %>%
      filter(abbrev_state %in% uf) %>%
      pull(code_state) %>%
      unique()
    
    hospitais <- hospital_info %>%
      filter(uf_code %in% codigo_uf)
    
    mapa <- brasil_uf %>%
      filter(abbrev_state %in% uf)
    
    # Municípios do estado
    municipios <- geobr::read_municipality(
      code_muni = codigo_uf,
      year = 2020,
      simplified = TRUE
    )
    
    if (is.null(titulo)) {
      titulo <- paste(
        "Estabelecimentos de Saúde -",
        mapa$name_state
      )
    }
    
  } else {
    
    hospitais <- hospital_info
    mapa <- brasil_uf
    
    # Não desenha municípios no mapa do Brasil
    municipios <- NULL
    
    if (is.null(titulo)) {
      titulo <- "Estabelecimentos de Saúde - Brasil"
    }
  }
  
  
  # --------------------------------------------------------------------------
  # Subtítulo
  # --------------------------------------------------------------------------
  
  if (is.null(subtitulo)) {
    subtitulo <- "Classificação pelo número médio anual de nascimentos"
  }
  
  
  # --------------------------------------------------------------------------
  # MAPA
  # --------------------------------------------------------------------------
  
  p <- ggplot() +
    
    # Estados
    geom_sf(
      data = mapa,
      fill = "gray95",
      color = "gray40",
      linewidth = 0.4
    )
  
  
  # --------------------------------------------------------------------------
  # Limites municipais
  # --------------------------------------------------------------------------
  
  if (!is.null(municipios)) {
    
    p <- p +
      geom_sf(
        data = municipios,
        fill = NA,
        color = "gray70",
        linewidth = 0.15
      )
  }
  
  
  # --------------------------------------------------------------------------
  # Hospitais
  # --------------------------------------------------------------------------
  
  p <- p +
    geom_point(
      data = hospitais,
      aes(
        x = LNG_GIS,
        y = LAT_GIS,
        color = porte_anual
      ),
      size = 2.5,
      alpha = 0.9
    ) +
    
    # Paleta Mako
    scale_color_viridis_d(
      option = "mako",
      direction = -1,
      begin = 0.2,
      end = 0.8,
      drop = FALSE,
      name = "Porte anual"
    ) +
    
    coord_sf() +
    
    theme_void() +
    
    labs(
      title = titulo,
      subtitle = subtitulo,
      color = "Porte anual"
    )

  return(p)
}


# MAPA BRASIL##############################################
p_mapa_brasil_anual <- criar_mapa_porte_anual(
  hospital_info,
  brasil_uf
)


# MAPA RIO DE JANEIRO##############################################
p_mapa_rj_anual <- criar_mapa_porte_anual(
  hospital_info,
  brasil_uf,
  uf = "RJ"
) +
  coord_sf(
    xlim = c(-45, -42.5),
    ylim = c(-23.3, -22),
    expand = FALSE
  )

# MAPA SÃO PAULO##############################################
p_mapa_sp_anual <- criar_mapa_porte_anual(
  hospital_info,
  brasil_uf,
  uf = "SP"
)


# EXIBIR###########################################################
print(p_mapa_brasil_anual)
print(p_mapa_rj_anual)
print(p_mapa_sp_anual)


# MAPA DE SÃO PAULO COM ZOOM########################################

## 1. MAPA PRINCIPAL DE SÃO PAULO ##################################

p_sp <- p_mapa_sp_anual+
  
  # Retângulo indicando a área ampliada
  annotate(
    "rect",
    xmin = -47.2,
    xmax = -46.0,
    ymin = -24.2,
    ymax = -23.1,
    fill = NA,
    color = "black",
    linewidth = 0.8
  )

## 2. MAPA AMPLIADO ##################################################

p_sp_zoom <- criar_mapa_porte_anual(
  hospital_info,
  brasil_uf,
  uf = "SP",
  titulo = "Detalhe"
) +
  
  # Área de ampliação
  coord_sf(
    xlim = c(-47.2, -46.0),
    ylim = c(-24.2, -23.1),
    expand = FALSE
  ) +
  
  # Remove elementos desnecessários do detalhe
  theme(
    legend.position = "none",
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    
    # Borda ao redor do mapa ampliado
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 1
    )
  )

## 3. COMPOSIÇÃO DO MAPA PRINCIPAL + ZOOM# ------------------------------------------------------------------------------

p_sp_final <- ggdraw() +
  
  # Mapa principal sem título
  draw_plot(
    p_sp +
      theme(
        plot.title = element_blank(),
        plot.subtitle = element_blank()
      ),
    x = 0,
    y = 0,
    width = 1,
    height = 1
  ) +
  
  # Mapa ampliado no canto inferior esquerdo
  draw_plot(
    p_sp_zoom +
      theme(
        plot.title = element_blank(),
        plot.subtitle = element_blank()
      ),
    x = 0.01,
    y = 0.06,
    width = 0.43,
    height = 0.43
  )


## EXIBIR MAPA FINAL DE SÃO PAULO###########################################

print(p_sp_final)


# MAPAS INICIATIVAS########################################################

criar_mapa_campanha <- function(
    hospital_info,
    brasil_uf,
    campanha,
    uf = NULL,
    titulo = NULL,
    subtitulo = NULL,
    cor = "#2166AC"
) {
  
  # --------------------------------------------------------------------------
  # Filtra estabelecimentos pela campanha
  # --------------------------------------------------------------------------
  
  hospitais <- hospital_info %>%
    filter(.data[[campanha]] == TRUE)
  
  
  # --------------------------------------------------------------------------
  # Seleciona estado ou Brasil
  # --------------------------------------------------------------------------
  
  if (!is.null(uf)) {
    
    codigo_uf <- brasil_uf %>%
      filter(abbrev_state %in% uf) %>%
      pull(code_state) %>%
      unique()
    
    hospitais <- hospitais %>%
      filter(uf_code %in% codigo_uf)
    
    mapa <- brasil_uf %>%
      filter(abbrev_state %in% uf)
    
    municipios <- geobr::read_municipality(
      code_muni = codigo_uf,
      year = 2020,
      simplified = TRUE
    )
    
  } else {
    
    mapa <- brasil_uf
    municipios <- NULL
  }
  
  
  # --------------------------------------------------------------------------
  # Título
  # --------------------------------------------------------------------------
  
  if (is.null(titulo)) {
    titulo <- paste("Estabelecimentos -", campanha)
  }
  
  
  # --------------------------------------------------------------------------
  # Subtítulo
  # --------------------------------------------------------------------------
  
  if (is.null(subtitulo)) {
    subtitulo <- "Estabelecimentos participantes da iniciativa"
  }
  
  
  # --------------------------------------------------------------------------
  # MAPA
  # --------------------------------------------------------------------------
  
  p <- ggplot() +
    
    geom_sf(
      data = mapa,
      fill = "gray95",
      color = "gray40",
      linewidth = 0.4
    )
  
  
  # --------------------------------------------------------------------------
  # Limites municipais
  # --------------------------------------------------------------------------
  
  if (!is.null(municipios)) {
    
    p <- p +
      geom_sf(
        data = municipios,
        fill = NA,
        color = "gray70",
        linewidth = 0.15
      )
  }
  
  
  # --------------------------------------------------------------------------
  # Estabelecimentos
  # --------------------------------------------------------------------------
  
  p <- p +
    geom_point(
      data = hospitais,
      aes(
        x = LNG_GIS,
        y = LAT_GIS
      ),
      color = cor,
      size = 2.0,
      alpha = 0.7
    ) +
    
    coord_sf() +
    
    theme_void() +
    
    labs(
      title = titulo,
    )
  
  
  return(p)
}


p_ihac <- criar_mapa_campanha(
  hospital_info,
  brasil_uf,
  campanha = "IHAC",
  titulo = "IHAC",
  cor = "#D73027"
)

p_blh <- criar_mapa_campanha(
  hospital_info,
  brasil_uf,
  campanha = "BLH",
  titulo = "BLH",
  cor = "#4575B4"
)

p_mc <- criar_mapa_campanha(
  hospital_info,
  brasil_uf,
  campanha = "MC",
  titulo = "MC",
  cor = "#1A9850"
)


p_mapa_campanhas <- plot_grid(
  p_ihac,
  p_blh,
  p_mc,
  ncol = 3,
  align = "hv"
)

print(p_mapa_campanhas)




# Salvar mapas ############################################################

save_plot(
  p_mapa_brasil_anual +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      legend.key.size = unit(0.8, "cm")
    ),
  code = "mapas",
  filename = "mapa_brasil_porte_anual",
  width = 10,
  height = 7
)

save_plot(
  p_mapa_rj_anual +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      legend.key.size = unit(0.8, "cm")
    ),
  code = "mapas",
  filename = "mapa_rj_porte_anual",
  width = 10,
  height = 7
)

save_plot(
  p_mapa_sp_anual +
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      legend.key.size = unit(0.8, "cm")
    ),
  code = "mapas",
  filename = "mapa_sp_porte_anual",
  width = 10,
  height = 7
)

save_plot(
  p_sp_final+
    theme(
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      legend.key.size = unit(0.8, "cm")
    ),
  code = "mapas",
  filename = "mapa_sp_porte_anual_zoom",
  width = 10,
  height = 7
)



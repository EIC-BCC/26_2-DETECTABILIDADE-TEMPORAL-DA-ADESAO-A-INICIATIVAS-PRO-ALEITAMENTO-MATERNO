
config_path <- if (
  file.exists(file.path("code", "01-config.R"))
) {
  file.path("code", "01-config.R")
} else {
  "01-config.R"
}

source(config_path)


# Objetos de entrada
hospital_series <- load_object("04-hospital_series.rds")
detections <- load_object("05-detections.rds")
evaluation_summary <- load_object("06-evaluation_summary.rds")


# Modelos avaliados
MODELS <- c(
  "hcp_cf_lr",
  "hcp_garch",
  "hcp_scp"
)

# Iniciativas
campaign_columns <- c(
  IHAC = "event_IHAC",
  BLH = "event_BLH",
  MC = "event_MC"
)

# Janelas de avaliação
K_VALUES <- c(6, 12, 24)

# Número de permutações
N_PERMUTATIONS <- 5000

# Semente para reprodutibilidade
set.seed(123)


# ------------------------------------------------------------
# 2. Função para calcular a SoftED
# ------------------------------------------------------------

calculate_softed <- function(predicted_events,
                             real_events,
                             k) {
  
  result <- daltoolbox::evaluate(
    harbinger::har_eval_soft(sw_size = k),
    predicted_events,
    real_events
  )
  
  # Extrai o F1 do resultado da avaliação.
  result_values <- unlist(result)
  
  result_names <- tolower(names(result_values))
  
  f1_position <- which(
    result_names %in% c("f1", "f1_score", "f1-score")
  )
  
  if (length(f1_position) == 0) {
    stop(
      "Não foi possível identificar o F1 no resultado de ",
      "daltoolbox::evaluate(). Verifique str(result)."
    )
  }
  
  as.numeric(result_values[f1_position[1]])
}


# ------------------------------------------------------------
# 3. Preparação das séries e detecções
# ------------------------------------------------------------

prepare_hospital_data <- function(cnes, model_name) {
  
  series_df <- hospital_series[[cnes]]
  
  detection_obj <- detections[[cnes]][[model_name]]
  
  if (
    is.null(series_df) ||
    is.null(detection_obj) ||
    is.null(detection_obj$detection)
  ) {
    return(NULL)
  }
  
  if (!("date" %in% names(series_df))) {
    return(NULL)
  }
  
  dates <- as.Date(series_df$date)
  
  predicted_events <- as.logical(
    detection_obj$detection$event
  )
  
  if (length(predicted_events) != nrow(series_df)) {
    warning(
      "Tamanhos incompatíveis | CNES: ", cnes,
      " | Modelo: ", model_name
    )
    
    return(NULL)
  }
  
  predicted_events[is.na(predicted_events)] <- FALSE
  
  # Identifica as posições das datas reais de adesão.
  campaign_events <- map(
    campaign_columns,
    function(column) {
      
      if (!(column %in% names(series_df))) {
        return(integer(0))
      }
      
      which(
        !is.na(series_df[[column]]) &
          series_df[[column]] %in% TRUE
      )
    }
  )
  
  # Mantém hospitais com pelo menos uma iniciativa.
  if (!any(lengths(campaign_events) > 0)) {
    return(NULL)
  }
  
  list(
    CODE_CNES = as.character(cnes),
    dates = dates,
    n = length(dates),
    predicted_events = predicted_events,
    campaign_events = campaign_events
  )
}


# ------------------------------------------------------------
# 4. Preparação de todos os hospitais para um modelo
# ------------------------------------------------------------

prepare_model_data <- function(model_name) {
  
  # Hospitais com avaliação válida para o modelo.
  valid_cases <- evaluation_summary %>%
    filter(
      model == model_name,
      !is.na(f1),
      !is.nan(f1)
    ) %>%
    pull(CODE_CNES) %>%
    as.character() %>%
    unique()
  
  valid_cases <- intersect(
    valid_cases,
    names(hospital_series)
  )
  
  prepared <- map(
    valid_cases,
    ~ prepare_hospital_data(
      cnes = .x,
      model_name = model_name
    )
  )
  
  names(prepared) <- valid_cases
  
  compact(prepared)
}


# ------------------------------------------------------------
# 5. Função para deslocar circularmente as datas de adesão
# ------------------------------------------------------------

shift_campaign_events <- function(event_indices,
                                  shift,
                                  n) {
  
  if (length(event_indices) == 0) {
    return(integer(0))
  }
  
  # Deslocamento circular das posições na série.
  shifted <- ((event_indices - 1 + shift) %% n) + 1
  
  sort(shifted)
}


# ------------------------------------------------------------
# 6. Calcula a SoftED para um hospital
# ------------------------------------------------------------

calculate_hospital_score <- function(hospital,
                                     campaign,
                                     k,
                                     shift = 0) {
  
  n <- hospital$n
  
  event_indices <- hospital$campaign_events[[campaign]]
  
  if (length(event_indices) == 0) {
    return(NA_real_)
  }
  
  # Desloca as datas de adesão, quando necessário.
  if (shift != 0) {
    
    event_indices <- shift_campaign_events(
      event_indices = event_indices,
      shift = shift,
      n = n
    )
  }
  
  # Constrói o vetor binário de eventos reais.
  real_events <- rep(FALSE, n)
  
  real_events[event_indices] <- TRUE
  
  # Calcula a avaliação SoftED.
  calculate_softed(
    predicted_events = hospital$predicted_events,
    real_events = real_events,
    k = k
  )
}


# ------------------------------------------------------------
# 7. Estatísticas observadas
# ------------------------------------------------------------

calculate_observed_scores <- function(prepared) {
  
  results <- list()
  
  combinations <- expand_grid(
    campaign = names(campaign_columns),
    k = K_VALUES
  )
  
  for (i in seq_len(nrow(combinations))) {
    
    campaign <- combinations$campaign[i]
    k <- combinations$k[i]
    
    # Hospitais com adesão à iniciativa.
    eligible_hospitals <- prepared[
      map_lgl(
        prepared,
        ~ length(.x$campaign_events[[campaign]]) > 0
      )
    ]
    
    scores <- map_dbl(
      eligible_hospitals,
      ~ calculate_hospital_score(
        hospital = .x,
        campaign = campaign,
        k = k,
        shift = 0
      )
    )
    
    results[[i]] <- tibble(
      campaign = campaign,
      k = k,
      n_hospitais = sum(!is.na(scores)),
      softed_observada = if (all(is.na(scores))) {
        NA_real_
      } else {
        mean(scores, na.rm = TRUE)
      }
    )
  }
  
  bind_rows(results)
}


# ------------------------------------------------------------
# 8. Distribuição nula por permutação
# ------------------------------------------------------------

calculate_null_distribution <- function(prepared,
                                        n_permutations = 5000) {
  
  combinations <- expand_grid(
    campaign = names(campaign_columns),
    k = K_VALUES
  )
  
  # Matriz para armazenar os resultados.
  null_matrix <- matrix(
    NA_real_,
    nrow = n_permutations,
    ncol = nrow(combinations)
  )
  
  colnames(null_matrix) <- paste(
    combinations$campaign,
    combinations$k,
    sep = "_"
  )
  
  # Hospitais que possuem ao menos uma iniciativa.
  eligible_hospitals <- prepared[
    map_lgl(
      prepared,
      ~ any(lengths(.x$campaign_events) > 0)
    )
  ]
  
  for (b in seq_len(n_permutations)) {
    
    # Um deslocamento aleatório por hospital.
    #
    # Todas as iniciativas do mesmo hospital recebem
    # o mesmo deslocamento, preservando sua estrutura
    # temporal relativa.
    
    hospital_shifts <- map_int(
      eligible_hospitals,
      function(hospital) {
        
        if (hospital$n <= 1) {
          return(0L)
        }
        
        sample.int(
          hospital$n - 1,
          size = 1
        )
      }
    )
    
    names(hospital_shifts) <- names(eligible_hospitals)
    
    for (j in seq_len(nrow(combinations))) {
      
      campaign <- combinations$campaign[j]
      k <- combinations$k[j]
      
      # Hospitais com a iniciativa correspondente.
      campaign_hospitals <- eligible_hospitals[
        map_lgl(
          eligible_hospitals,
          ~ length(.x$campaign_events[[campaign]]) > 0
        )
      ]
      
      scores <- map_dbl(
        names(campaign_hospitals),
        function(cnes) {
          
          calculate_hospital_score(
            hospital = campaign_hospitals[[cnes]],
            campaign = campaign,
            k = k,
            shift = hospital_shifts[[cnes]]
          )
        }
      )
      
      null_matrix[b, j] <- if (all(is.na(scores))) {
        NA_real_
      } else {
        mean(scores, na.rm = TRUE)
      }
    }
    
    if (b %% 500 == 0) {
      message(
        "Permutações realizadas: ",
        b,
        "/",
        n_permutations
      )
    }
  }
  
  as.data.frame(null_matrix)
}


# ------------------------------------------------------------
# 9. Teste de hipótese e cálculo do valor-p
# ------------------------------------------------------------

summarise_permutation_test <- function(observed,
                                       null_distribution) {
  
  results <- vector(
    "list",
    ncol(null_distribution)
  )
  
  for (j in seq_len(ncol(null_distribution))) {
    
    observed_value <- observed$softed_observada[j]
    
    null_values <- null_distribution[[j]]
    
    null_values <- null_values[
      !is.na(null_values) & is.finite(null_values)
    ]
    
    if (
      is.na(observed_value) ||
      length(null_values) == 0
    ) {
      results[[j]] <- tibble(
        p_valor = NA_real_,
        media_nula = NA_real_,
        desvio_nulo = NA_real_,
        quantil_025 = NA_real_,
        quantil_975 = NA_real_,
        diferenca = NA_real_,
        significativo = NA
      )
      
      next
    }
    
    # H1: F1 observado maior que o esperado ao acaso.
    p_value <- (
      1 + sum(null_values >= observed_value)
    ) / (
      length(null_values) + 1
    )
    
    null_mean <- mean(null_values)
    
    results[[j]] <- tibble(
      p_valor = p_value,
      media_nula = null_mean,
      desvio_nulo = sd(null_values),
      quantil_025 = quantile(
        null_values,
        0.025,
        names = FALSE
      ),
      quantil_975 = quantile(
        null_values,
        0.975,
        names = FALSE
      ),
      diferenca = observed_value - null_mean,
      significativo = p_value < 0.05
    )
  }
  
  bind_cols(
    observed,
    bind_rows(results)
  ) %>%
    mutate(
      n_permutacoes = nrow(null_distribution),
      hipotese = case_when(
        is.na(p_valor) ~ "Não avaliado",
        significativo ~ "Evidência de alinhamento temporal",
        TRUE ~ "Sem evidência de alinhamento temporal"
      )
    )
}


# ------------------------------------------------------------
# 10. Execução para todos os modelos
# ------------------------------------------------------------

permutation_results <- list()

null_distributions <- list()

for (model_name in MODELS) {
  
  message("\n========================================")
  message("Modelo: ", model_name)
  message("========================================")
  
  # Prepara os hospitais.
  prepared <- prepare_model_data(model_name)
  
  if (length(prepared) == 0) {
    warning(
      "Nenhum hospital disponível para o modelo ",
      model_name
    )
    
    next
  }
  
  message(
    "Hospitais preparados: ",
    length(prepared)
  )
  
  # Calcula a estatística observada.
  observed <- calculate_observed_scores(prepared)
  
  # Calcula a distribuição nula.
  null_distribution <- calculate_null_distribution(
    prepared = prepared,
    n_permutations = N_PERMUTATIONS
  )
  
  # Teste estatístico.
  test_results <- summarise_permutation_test(
    observed = observed,
    null_distribution = null_distribution
  ) %>%
    mutate(
      model = model_name,
      .before = 1
    )
  
  permutation_results[[model_name]] <- test_results
  
  null_distributions[[model_name]] <- null_distribution
  
  # Salva resultados por modelo.
  save_object(
    test_results,
    paste0(
      "09-permutation-test_",
      model_name,
      ".rds"
    )
  )
  
  save_object(
    null_distribution,
    paste0(
      "09-permutation-null_",
      model_name,
      ".rds"
    )
  )
}


# ------------------------------------------------------------
# 11. Consolidação dos resultados
# ------------------------------------------------------------

permutation_results <- bind_rows(
  permutation_results
)


# Correção de múltiplos testes:
# Benjamini-Hochberg para as comparações realizadas.

permutation_results <- permutation_results %>%
  mutate(
    p_ajustado = p.adjust(
      p_valor,
      method = "BH"
    ),
    significativo_ajustado = p_ajustado < 0.05
  )


# Salva os resultados consolidados.
save_object(
  permutation_results,
  "09-permutation-test_results.rds"
)

save_object(
  null_distributions,
  "09-permutation-null_distributions.rds"
)


# ------------------------------------------------------------
# 12. Resultado resumido
# ------------------------------------------------------------

print(
  permutation_results %>%
    select(
      model,
      campaign,
      k,
      n_hospitais,
      softed_observada,
      media_nula,
      quantil_025,
      quantil_975,
      p_valor,
      p_ajustado,
      significativo_ajustado
    )
)


message("\nTeste de permutação concluído.")
message(
  "Resultados salvos em: ",
  output_dir
)






# ------------------------------------------------------------
# 13. Gráficos agrupados das distribuições nulas por detector
# ------------------------------------------------------------

for (model_name in names(null_distributions)) {
  
  null_distribution <- null_distributions[[model_name]]
  
  model_results <- permutation_results %>%
    filter(model == model_name)
  
  # Converte a matriz de distribuições nulas para formato longo
  null_df <- null_distribution %>%
    mutate(permutation = row_number()) %>%
    pivot_longer(
      cols = -permutation,
      names_to = "combination",
      values_to = "softed"
    ) %>%
    separate(
      combination,
      into = c("campaign", "k"),
      sep = "_",
      convert = TRUE
    ) %>%
    filter(is.finite(softed))
  
  # Adiciona os valores observados
  observed_df <- model_results %>%
    select(
      campaign,
      k,
      softed_observada,
      p_valor,
      p_ajustado
    ) %>%
    mutate(
      campaign = as.character(campaign),
      k = as.numeric(k)
    )
  
  # Combina os resultados observados com as distribuições nulas
  plot_df <- null_df %>%
    left_join(
      observed_df,
      by = c("campaign", "k")
    ) %>%
    mutate(
      campaign = factor(
        campaign,
        levels = c("IHAC", "BLH", "MC")
      ),
      k = factor(
        k,
        levels = K_VALUES
      )
    )
  
  # Rótulos com os valores-p
  facet_labels <- observed_df %>%
    mutate(
      campaign = factor(
        campaign,
        levels = c("IHAC", "BLH", "MC")
      ),
      k = factor(
        k,
        levels = K_VALUES
      ),
      label = paste0(
        "p = ",
        format.pval(p_valor, digits = 2, eps = 0.001),
        "\np ajust. = ",
        format.pval(p_ajustado, digits = 2, eps = 0.001)
      )
    )
  
  # Gráfico agrupado
  p <- ggplot(
    plot_df,
    aes(x = softed)
  ) +
    
    # Distribuição nula
    geom_histogram(
      bins = 40,
      color = "white",
      fill = "grey70"
    ) +
    
    # Valor observado
    geom_vline(
      aes(xintercept = softed_observada),
      color = "#D55E00",
      linewidth = 1
    ) +
    
    # Identificação das combinações
    facet_grid(
      campaign ~ k,
      labeller = labeller(
        campaign = label_value,
        k = function(x) paste0("k = ", x)
      )
    ) +
    
    # Valores-p no topo dos painéis
    geom_text(
      data = facet_labels,
      aes(
        x = Inf,
        y = Inf,
        label = label
      ),
      inherit.aes = FALSE,
      hjust = 1.1,
      vjust = 1.2,
      size = 3
    ) +
    
    labs(
      title = paste(
        "Distribuições nulas da SoftED -",
        model_name
      ),
      subtitle = paste(
        "Linha vertical: SoftED observada |",
        N_PERMUTATIONS,
        "permutações"
      ),
      x = "F1 SoftED",
      y = "Frequência"
    ) +
    
    theme_minimal() +
    
    theme(
      plot.title = element_text(
        face = "bold"
      ),
      strip.text = element_text(
        face = "bold"
      ),
      panel.spacing = unit(1, "lines")
    )
  
  # Salva uma figura por detector
  save_plot(
    plot_obj = p,
    code = "09-permutation-test",
    filename = paste0(
      "null_distributions_",
      model_name
    ),
    width = 13,
    height = 10
  )
  
  print(p)
}

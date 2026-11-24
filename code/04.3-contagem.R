create_processing_table <- function(
    base_total,
    after_base,
    after_filter,
    after_final){
  
  n0 <- base_total
  n1 <- length(after_base)
  n2 <- length(after_filter)
  n3 <- length(after_final)
  
  tibble(
    Etapa = 1:4,
    
    Descrição = c(
      "Criação da série hospitalar (recorte temporal, validação e ajuste)",
      "Filtro por excesso de NA e zero",
      "Interpolação de valores ausentes",
      "Suavização da série temporal"
    ),
    
    Antes = c(
      n0,
      n1,
      n2,
      n2
    ),
    
    Depois = c(
      n1,
      n2,
      n3,
      n3
    )
  ) %>%
    mutate(
      Removidos = Antes - Depois,
      
      `Proporção removida` = case_when(
        Removidos == 0 ~ 0,
        TRUE ~ Removidos / Antes
      ),
      
      `Proporção removida` = scales::percent(
        `Proporção removida`,
        accuracy = 0.01
      )
    )
}
# Carregar pacote
library(ggplot2)

# Função de extração segue a mesma
extrair_impacto_summary <- function(impact_obj, nome) {
  s <- impact_obj$summary
  media <- s["Average", "AbsEffect"]
  erro  <- s["Average", "AbsEffect.sd"]
  p_val <- s["Average", "p"]
  
  ic_inf <- media - 1.96 * erro
  ic_sup <- media + 1.96 * erro
  
  return(data.frame(
    campanha = nome,
    impacto_medio = media,
    erro = erro,
    IC_inf = ic_inf,
    IC_sup = ic_sup,
    p_valor = p_val
  ))
}

# Juntar os resultados
df_resultados <- rbind(
  extrair_impacto_summary(impact_ihac, "IHAC"),
  extrair_impacto_summary(impact_blh, "BLH"),
  extrair_impacto_summary(impact_mc, "MC")
)

# Calcular limite máximo para texto acima da barra
df_resultados$texto_y <- df_resultados$IC_sup + 2  # 2 unidades acima do erro superior

# Gerar gráfico limpo
ggplot(df_resultados, aes(x = campanha, y = impacto_medio)) +
  geom_col(width = 0.6, fill = "skyblue4", alpha = 0.7) +
  geom_errorbar(aes(ymin = IC_inf, ymax = IC_sup), width = 0.15, linewidth = 1.1) +
  geom_text(aes(y = texto_y, label = paste0("p = ", round(p_valor, 3))),
            size = 4.5, color = "black") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30") +
  labs(title = "Comparação do impacto médio estimado das campanhas",
       y = "Redução na mortalidade neonatal (média)",
       x = "Campanha") +
  ylim(min(df_resultados$IC_inf) - 5, max(df_resultados$texto_y) + 5) +
  theme_minimal(base_size = 14)
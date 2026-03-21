library(readr)
library(dplyr)
library(lubridate)
library(forecast)
library(ggplot2)

# Carregar o dataset
dados <- read_csv("/home/vitoria_brito/grupo6/data/dados_rj.csv")

# Agregar os dados por ano e mês, calculando a média da taxa de mortalidade neonatal
dados_agg <- dados %>%
  group_by(YEAR, MONTH) %>%
  summarise(mortalidade_neo = mean(MORTALITY_NEO_ALL, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(data = ym(paste(YEAR, MONTH, sep = "-"))) %>%
  arrange(data)

# Criar série temporal mensal
serie <- ts(dados_agg$mortalidade_neo,
            start = c(min(dados_agg$YEAR), min(dados_agg$MONTH)),
            frequency = 12)

# Visualizar a série original
plot(serie, main = "Taxa de Mortalidade Neonatal - RJ", ylab = "Taxa", xlab = "Ano")

# Definir ponto de intervenção da campanha (AJUSTE AQUI se necessário)
ponto_intervencao <- c(2010, 1)

# Definir o fim real do dataset (ajuste conforme necessário)
fim_real <- c(2025, 6)

# Separar dados em treino (antes da campanha) e teste (após)
train <- window(serie, end = c(ponto_intervencao[1] - 1, 12))
test <- window(serie, start = ponto_intervencao, end = fim_real)

# Ajustar modelo ARIMA no conjunto de treino
model <- auto.arima(train)

# Diagnóstico do modelo
checkresiduals(model)

# Garantir horizonte de previsão baseado nos dados disponíveis
horizonte <- length(test[!is.na(test)])
cat("Horizonte de previsão:", horizonte, "meses\n")

# Fazer previsão para o período de teste
prev <- forecast(model, h = horizonte)

# Visualização da previsão com dados reais
autoplot(prev) +
  autolayer(test, series = "Real", color = "black") +
  labs(title = "Impacto da campanha sobre mortalidade neonatal",
       y = "Taxa de mortalidade", x = "Ano") +
  theme_minimal() +
  scale_color_manual(values = c("black", "red")) +
  guides(colour = guide_legend(title = NULL)) +
  theme(legend.position = "top")

# Calcular resíduo e impacto médio
residuo <- test[1:horizonte] - prev$mean
impacto_medio <- mean(residuo)
impacto_sd <- sd(residuo)
ic_inf <- impacto_medio - 1.96 * impacto_sd / sqrt(horizonte)
ic_sup <- impacto_medio + 1.96 * impacto_sd / sqrt(horizonte)

cat("Redução média estimada após a campanha:", round(impacto_medio, 2), "\n")
cat("Intervalo de confiança 95%:", round(ic_inf, 2), "-", round(ic_sup, 2), "\n")

# Salvar resultados em CSV
datas_futuras <- seq(as.Date(paste(ponto_intervencao[1], ponto_intervencao[2], "01", sep = "-")),
                     by = "month", length.out = horizonte)

resultados <- data.frame(
  data = datas_futuras,
  real = as.numeric(test[1:horizonte]),
  previsto = as.numeric(prev$mean),
  resíduo = as.numeric(residuo)
)

write.csv(resultados, "resultados_previsao.csv", row.names = FALSE)
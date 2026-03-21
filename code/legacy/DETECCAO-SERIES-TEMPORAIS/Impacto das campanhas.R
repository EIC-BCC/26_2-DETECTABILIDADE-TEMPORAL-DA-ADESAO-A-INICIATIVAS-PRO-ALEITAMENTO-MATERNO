# Instalar e carregar pacotes necessários
install.packages(c("readr", "dplyr", "lubridate", "forecast", "ggplot2"))
library(readr)
library(dplyr)
library(lubridate)
library(forecast)
library(ggplot2)

# Carregar os dados
dados <- read_csv("/home/vitoria_brito/grupo6/data/dados_rj.csv")

# Filtrar hospitais com ao menos uma campanha aplicada
dados <- dados %>%
  filter(!is.na(cred_IHAC) | !is.na(cred_BLH) | !is.na(cred_MC))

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
plot(serie, main = "Taxa de Mortalidade Neonatal - Hospitais com Campanha",
     ylab = "Taxa", xlab = "Ano")

# Definir ponto de intervenção e fim da série
ponto_intervencao <- c(2013, 1)
fim_real <- c(2023, 12)

# Separar dados em treino e teste
train <- window(serie, end = c(ponto_intervencao[1] - 1, 12))
test <- window(serie, start = ponto_intervencao, end = fim_real)

# Ajustar modelo ARIMA no conjunto de treino
model <- auto.arima(train)

# Diagnóstico do modelo
checkresiduals(model)

# Garantir horizonte de previsão
horizonte <- length(test[!is.na(test)])

# Fazer previsão
prev <- forecast(model, h = horizonte)

# Calcular impacto
media_prevista <- mean(prev$mean)
media_real <- mean(test[1:horizonte], na.rm = TRUE)
residuo <- test[1:horizonte] - prev$mean
impacto_medio <- mean(residuo)
impacto_sd <- sd(residuo)
ic_inf <- impacto_medio - 1.96 * impacto_sd / sqrt(horizonte)
ic_sup <- impacto_medio + 1.96 * impacto_sd / sqrt(horizonte)

cat("Redução média estimada após a campanha:", round(impacto_medio, 2), "\n")
cat("Intervalo de confiança 95%:", round(ic_inf, 2), "-", round(ic_sup, 2), "\n")

# 🔴 Visualização com ponto discreto indicando média prevista
autoplot(prev) +
  autolayer(test, series = "Real", color = "black") +
  labs(title = "Impacto da campanha sobre mortalidade neonatal",
       y = "Taxa de mortalidade", x = "Ano") +
  theme_minimal() +
  scale_color_manual(values = c("black" = "black")) +
  theme(legend.position = "top")

# Exportar CSV com resultados
datas_futuras <- seq(as.Date(paste(ponto_intervencao[1], ponto_intervencao[2], "01", sep = "-")),
                     by = "month", length.out = horizonte)

resultados <- data.frame(
  data = datas_futuras,
  real = as.numeric(test[1:horizonte]),
  previsto = as.numeric(prev$mean),
  resíduo = as.numeric(residuo)
)

write.csv(resultados, "resultados_previsao.csv", row.names = FALSE)

# Carregar o dataset
dados <- read_csv("grupo6/data/dados_rj.csv")

# Hospitais que não participaram de nenhuma campanha
dados <- dados %>%
  filter(is.na(cred_IHAC) & is.na(cred_BLH) & is.na(cred_MC))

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
plot(serie, main = "Taxa de Mortalidade Neonatal - Hospitais SEM Campanha",
     ylab = "Taxa", xlab = "Ano")

# Definir ponto de intervenção e fim da série
ponto_intervencao <- c(2013, 1)
fim_real <- c(2023, 12)

# Separar dados em treino e teste
train <- window(serie, end = c(ponto_intervencao[1] - 1, 12))
test <- window(serie, start = ponto_intervencao, end = fim_real)

# Ajustar modelo ARIMA no conjunto de treino
model <- auto.arima(train)

# Diagnóstico do modelo
checkresiduals(model)

# Garantir horizonte de previsão
horizonte <- length(test[!is.na(test)])

# Fazer previsão
prev <- forecast(model, h = horizonte)

# Calcular impacto
media_prevista <- mean(prev$mean)
media_real <- mean(test[1:horizonte], na.rm = TRUE)
residuo <- test[1:horizonte] - prev$mean
impacto_medio <- mean(residuo)
impacto_sd <- sd(residuo)
ic_inf <- impacto_medio - 1.96 * impacto_sd / sqrt(horizonte)
ic_sup <- impacto_medio + 1.96 * impacto_sd / sqrt(horizonte)

cat("Redução média estimada após a campanha:", round(impacto_medio, 2), "\n")
cat("Intervalo de confiança 95%:", round(ic_inf, 2), "-", round(ic_sup, 2), "\n")

# 📈 Visualização
autoplot(prev) +
  autolayer(test, series = "Real", color = "black") +
  labs(title = "Hospitais sem campanha",
       y = "Taxa de mortalidade", x = "Ano") +
  theme_minimal() +
  scale_color_manual(values = c("black" = "black")) +
  theme(legend.position = "top")

# Exportar CSV com resultados
datas_futuras <- seq(as.Date(paste(ponto_intervencao[1], ponto_intervencao[2], "01", sep = "-")),
                     by = "month", length.out = horizonte)

resultados <- data.frame(
  data = datas_futuras,
  real = as.numeric(test[1:horizonte]),
  previsto = as.numeric(prev$mean),
  resíduo = as.numeric(residuo)
)

write.csv(resultados, "resultados_previsao_sem_campanha.csv", row.names = FALSE)

# Carregar pacotes
library(dplyr)
library(lubridate)
library(ggplot2)

# Carregar os dados
dados <- read.csv("data/dados_rj.csv", stringsAsFactors = FALSE)

# Criar colunas de data e filtrar hospital
hospital <- dados %>%
  filter(CODE_CNES == 2295407) %>%
  mutate(
    data = as.Date(paste(YEAR, MONTH, 1, sep = "-")),
    cred_IHAC = as.Date(cred_IHAC),
    cred_BLH = as.Date(cred_BLH)
  ) %>%
  arrange(data)

# Plotar evolução da mortalidade neonatal
ggplot(hospital, aes(x = data, y = NU_DEATH_NEO_ALL)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "steelblue") +
  geom_vline(xintercept = as.numeric(as.Date("2015-01-01")), color = "darkgreen", linetype = "dashed", size = 1.1) +
  geom_vline(xintercept = as.numeric(as.Date("2019-01-01")), color = "purple", linetype = "dashed", size = 1.1) +
  labs(
    title = "Evolução das Mortes Neonatais Totais - HOSPITAL ROCHA FARIA (CODE_CNES 2295407)",
    subtitle = "Linhas verticais marcam credenciamento IHAC (2015) e BLH (2019)",
    x = "Ano", y = "Número de Mortes Neonatais"
  ) +
  theme_minimal()

# Criar coluna de período
hospital <- hospital %>%
  mutate(periodo = case_when(
    data < as.Date("2015-01-01") ~ "Antes de 2015",
    data >= as.Date("2015-01-01") & data < as.Date("2019-01-01") ~ "2015-2018",
    data >= as.Date("2019-01-01") ~ "Após 2019"
  ))

# Calcular médias
media_por_periodo <- hospital %>%
  group_by(periodo) %>%
  summarise(
    media_mortes = mean(NU_DEATH_NEO_ALL, na.rm = TRUE),
    n = n()
  )

print(media_por_periodo)


# Carregar pacotes
library(dplyr)
library(lubridate)
library(ggplot2)

# Carregar dados
dados <- read.csv("data/dados_rj.csv", stringsAsFactors = FALSE)

# Filtrar hospital Carmela Dutra
hospital_carmela <- dados %>%
  filter(CODE_CNES == 2280248) %>%
  mutate(
    data = as.Date(paste(YEAR, MONTH, 1, sep = "-")),
    cred_IHAC = as.Date("2002-10-28"),
    cred_BLH = as.Date("2000-10-01"),
    cred_MC = as.Date("2012-08-01")
  ) %>%
  arrange(data)

ggplot(hospital_carmela, aes(x = data, y = NU_DEATH_NEO_ALL)) +
  geom_line(color = "darkblue", size = 1) +
  geom_point(color = "darkblue", size = 1) +
  geom_vline(xintercept = as.numeric(as.Date("2000-10-01")), linetype = "dashed", color = "purple", size = 1) +
  geom_vline(xintercept = as.numeric(as.Date("2002-10-28")), linetype = "dashed", color = "darkgreen", size = 1) +
  geom_vline(xintercept = as.numeric(as.Date("2012-08-01")), linetype = "dashed", color = "orange", size = 1) +
  labs(
    title = "Evolução das Mortes Neonatais - MATERNIDADE CARMELA DUTRA (CODE_CNES 2280248)",
    subtitle = "Linhas verticais marcam: BLH (2000), IHAC (2002), MC (2012)",
    x = "Ano", y = "Nº de Mortes Neonatais"
  ) +
  theme_minimal()

hospital_carmela <- hospital_carmela %>%
  mutate(periodo = case_when(
    data < as.Date("2000-10-01") ~ "Antes de 2000",
    data >= as.Date("2000-10-01") & data < as.Date("2002-10-28") ~ "2000–2002 (BLH)",
    data >= as.Date("2002-10-28") & data < as.Date("2012-08-01") ~ "2002–2012 (BLH + IHAC)",
    data >= as.Date("2012-08-01") ~ "Após 2012 (BLH + IHAC + MC)"
  ))

media_periodos_carmela <- hospital_carmela %>%
  group_by(periodo) %>%
  summarise(
    media_mortes = mean(NU_DEATH_NEO_ALL, na.rm = TRUE),
    n = n()
  )

print(media_periodos_carmela)


library(dplyr)
library(ggplot2)

# Carregar os dados
dados <- read.csv("data/dados_rj.csv", stringsAsFactors = FALSE)

# Filtrar e preparar dados para o hospital 2270390
hospital <- dados %>%
  filter(CODE_CNES == 2270390) %>%
  mutate(
    data = as.Date(paste(YEAR, MONTH, 1, sep = "-")),
    periodo = case_when(
      data < as.Date("1997-05-01") ~ "Antes de 1997",
      data >= as.Date("1997-05-01") & data < as.Date("2000-02-29") ~ "1997–2000 (BLH)",
      data >= as.Date("2000-02-29") & data < as.Date("2013-05-01") ~ "2000–2013 (BLH + IHAC)",
      data >= as.Date("2013-05-01") ~ "Após 2013 (BLH + IHAC + MC)"
    )
  ) %>%
  arrange(data)

# Calcular a média de mortes por período
media_periodos <- hospital %>%
  group_by(periodo) %>%
  summarise(
    media_mortes = mean(NU_DEATH_NEO_ALL, na.rm = TRUE),
    n = n()
  )

print(media_periodos)

# Plotar evolução das mortes neonatais
ggplot(hospital, aes(x = data, y = NU_DEATH_NEO_ALL)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "steelblue") +
  geom_vline(xintercept = as.numeric(as.Date("1997-05-01")), color = "red", linetype = "dashed", size = 1) +
  geom_vline(xintercept = as.numeric(as.Date("2000-02-29")), color = "darkgreen", linetype = "dashed", size = 1) +
  geom_vline(xintercept = as.numeric(as.Date("2013-05-01")), color = "purple", linetype = "dashed", size = 1) +
  labs(
    title = "Evolução das Mortes Neonatais Totais - HOSPITAL SMS MATERNIDADE HERCULANO PINHEIRO AP 33",
    subtitle = "Linhas verticais: BLH (1997), IHAC (2000), MC (2013)",
    x = "Ano", y = "Número de Mortes Neonatais"
  ) +
  theme_minimal()

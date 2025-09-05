#IHAC - ANALISE

# Instalar e carregar pacotes necessários
install.packages(c("readr", "dplyr", "lubridate", "zoo", "CausalImpact"))
library(readr)
library(dplyr)
library(lubridate)
library(zoo)
library(CausalImpact)

# Carregar os dados
dados <- read_csv("/home/vitoria_brito/grupo6/data/dados_rj.csv")

# Definir campanha
campanha_nome <- "IHAC"
coluna_campanha <- "cred_IHAC"

# Grupo tratado: hospitais com a campanha
com_campanha <- dados %>%
  filter(!is.na(.data[[coluna_campanha]]))

# Grupo controle: hospitais sem nenhuma campanha
sem_campanha <- dados %>%
  filter(is.na(cred_IHAC) & is.na(cred_BLH) & is.na(cred_MC))

# Agregar por mês
agg_com <- com_campanha %>%
  group_by(YEAR, MONTH) %>%
  summarise(mortalidade_com = mean(MORTALITY_NEO_ALL, na.rm = TRUE), .groups = "drop") %>%
  mutate(data = as.yearmon(paste(YEAR, MONTH), "%Y %m")) %>%
  arrange(data)

agg_sem <- sem_campanha %>%
  group_by(YEAR, MONTH) %>%
  summarise(mortalidade_sem = mean(MORTALITY_NEO_ALL, na.rm = TRUE), .groups = "drop") %>%
  mutate(data = as.yearmon(paste(YEAR, MONTH), "%Y %m")) %>%
  arrange(data)

# Unir dados
dados_impacto <- inner_join(agg_com, agg_sem, by = "data") %>%
  select(data, mortalidade_com, mortalidade_sem) %>%
  filter(!is.na(mortalidade_com) & !is.na(mortalidade_sem))

# Criar série temporal zoo
serie_zoo <- zoo(dados_impacto[, -1], order.by = dados_impacto$data)

# Definir datas de intervenção
data_pre_fim <- as.yearmon("2012-12")
data_post_ini <- as.yearmon("2013-01")

# Rodar o modelo
impact <- CausalImpact(serie_zoo,
                       pre.period = c(start(serie_zoo), data_pre_fim),
                       post.period = c(data_post_ini, end(serie_zoo)))

# Mostrar resumo e gráfico
summary(impact)
summary(impact, "report")
plot(impact)

# Salvar relatório como .txt
relatorio <- capture.output(summary(impact, "report"))
writeLines(relatorio, "/home/vitoria_brito/grupo6/data/relatorio_impacto_cred_IHAC.txt")
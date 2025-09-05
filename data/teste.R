arquivos_rdata <- list.files(pattern = "mortality_data_cefet_.*\\.RData$")
lista_dados <- list()

for (arquivo in arquivos_rdata) {
  e <- new.env()
  load(arquivo, envir = e)
  nome_objeto <- ls(e)[1]  # Pega o nome do primeiro objeto carregado
  lista_dados[[arquivo]] <- e[[nome_objeto]]
}

library(ggplot2)
library(dplyr)

dados_rj <- read.csv("dados_rj.csv")

# Agrupar por ano somando nascidos vivos e mortes neonatais totais
dados_ano <- dados_rj %>%
  group_by(YEAR) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = mortes_neonatais / nascidos_vivos * 1000)  # taxa por 1000 nascidos vivos

ggplot(dados_ano, aes(x = YEAR)) +
  geom_line(aes(y = taxa_mortalidade), color = "red", size = 1) +
  geom_point(aes(y = taxa_mortalidade), color = "red") +
  labs(
    title = "Taxa de Mortalidade Neonatal no RJ (por 1000 nascidos vivos)",
    x = "Ano",
    y = "Taxa de Mortalidade Neonatal"
  ) +
  theme_minimal()


# Filtrar ano de interesse, por exemplo 2010
dados_2010 <- dados_rj %>%
  filter(YEAR == 2010) %>%
  group_by(CODE_MUNIC) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = mortes_neonatais / nascidos_vivos * 1000) %>%
  arrange(desc(taxa_mortalidade))

# Top 10 municípios com maior taxa de mortalidade neonatal
top10 <- head(dados_2010, 10)

ggplot(top10, aes(x = reorder(CODE_MUNIC, taxa_mortalidade), y = taxa_mortalidade)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 Municípios do RJ com Maior Taxa de Mortalidade Neonatal em 2010",
    x = "Código Município",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)"
  ) +
  theme_minimal()

library(dplyr)
library(ggplot2)

dados_rj <- read.csv("data/dados_rj.csv", stringsAsFactors = FALSE)
dados_rj$CODE_MUNIC <- as.character(dados_rj$CODE_MUNIC)

# Criar um campo que indique se o hospital tem credenciamento BLH (exemplo)
dados_rj$tem_cred_blh <- !is.na(dados_rj$cred_BLH)

# Calcular taxa de mortalidade neonatal por ano e por credenciamento BLH
taxas <- dados_rj %>%
  group_by(YEAR, tem_cred_blh) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = mortes_neonatais / nascidos_vivos * 1000)

# Plotar comparativo temporal
ggplot(taxas, aes(x = YEAR, y = taxa_mortalidade, color = tem_cred_blh)) +
  geom_line(size = 1) +
  geom_point() +
  scale_color_manual(values = c("red", "blue"), labels = c("Sem Credenciamento BLH", "Com Credenciamento BLH")) +
  labs(
    title = "Comparação da Taxa de Mortalidade Neonatal entre Hospitais com/sem Credenciamento BLH",
    x = "Ano",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)",
    color = "Credenciamento BLH"
  ) +
  theme_minimal()


library(dplyr)
library(ggplot2)

# Carregar dados
dados_rj <- read.csv("data/dados_rj.csv", stringsAsFactors = FALSE)

# Converter CODE_CNES em caractere
dados_rj$CODE_CNES <- as.character(dados_rj$CODE_CNES)

# Converter cred_BLH para data
dados_rj$cred_BLH <- as.Date(dados_rj$cred_BLH)

# Criar variável de ano
dados_rj$YEAR <- as.numeric(dados_rj$YEAR)

# Filtrar hospitais que aderiram ao BLH em algum momento
hospitais_com_blh <- dados_rj %>%
  filter(!is.na(cred_BLH)) %>%
  distinct(CODE_CNES, cred_BLH)

# Juntar essa informação no banco completo
dados_blh <- dados_rj %>%
  inner_join(hospitais_com_blh, by = "CODE_CNES", suffix = c("", "_cred"))

# Criar variável 'antes_depois' comparando ano/mês com data de credenciamento
dados_blh <- dados_blh %>%
  mutate(
    data_registro = as.Date(paste(YEAR, MONTH, "01", sep = "-")),
    antes_depois = ifelse(data_registro < cred_BLH, "Antes do BLH", "Depois do BLH")
  )

# Calcular taxas agregadas por ano e antes/depois da adesão
taxas <- dados_blh %>%
  group_by(YEAR, antes_depois) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = (mortes_neonatais / nascidos_vivos) * 1000)

# Plotar gráfico
ggplot(taxas, aes(x = YEAR, y = taxa_mortalidade, color = antes_depois)) +
  geom_line(size = 1) +
  geom_point() +
  labs(
    title = "Taxa de Mortalidade Neonatal Antes e Depois da Adesão ao BLH",
    x = "Ano",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)",
    color = "Período"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("red", "blue"))


taxas <- dados_blh %>%
  group_by(antes_depois) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = (mortes_neonatais / nascidos_vivos) * 1000)

ggplot(taxas, aes(x = antes_depois, y = taxa_mortalidade, fill = antes_depois)) +
  geom_col(width = 0.5) +
  labs(
    title = "Taxa de Mortalidade Neonatal Antes e Depois da Adesão ao BLH",
    x = "Período",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Antes do BLH" = "red", "Depois do BLH" = "blue")) +
  theme(legend.position = "none")

dados_mc <- dados_rj %>%
  filter(!is.na(cred_MC))

dados_mc <- dados_mc %>%
  mutate(
    antes_depois = ifelse(as.Date(paste0(YEAR, "-01-01")) < as.Date(cred_MC), "Antes do MC", "Depois do MC")
  )

taxas_mc <- dados_mc %>%
  group_by(antes_depois) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = (mortes_neonatais / nascidos_vivos) * 1000)

ggplot(taxas_mc, aes(x = antes_depois, y = taxa_mortalidade, fill = antes_depois)) +
  geom_col(width = 0.5) +
  labs(
    title = "Taxa de Mortalidade Neonatal Antes e Depois da Adesão ao Método Canguru",
    x = "Período",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Antes do MC" = "red", "Depois do MC" = "blue")) +
  theme(legend.position = "none")


dados_ihac <- dados_rj %>%
  filter(!is.na(cred_IHAC))

dados_ihac <- dados_ihac %>%
  mutate(
    antes_depois = ifelse(as.Date(paste0(YEAR, "-01-01")) < as.Date(cred_IHAC), "Antes do IHAC", "Depois do IHAC")
  )

taxas_ihac <- dados_ihac %>%
  group_by(antes_depois) %>%
  summarise(
    nascidos_vivos = sum(NU_LB_ALL, na.rm = TRUE),
    mortes_neonatais = sum(NU_DEATH_NEO_ALL, na.rm = TRUE)
  ) %>%
  mutate(taxa_mortalidade = (mortes_neonatais / nascidos_vivos) * 1000)

ggplot(taxas_ihac, aes(x = antes_depois, y = taxa_mortalidade, fill = antes_depois)) +
  geom_col(width = 0.5) +
  labs(
    title = "Taxa de Mortalidade Neonatal Antes e Depois da Adesão ao IHAC",
    x = "Período",
    y = "Taxa de Mortalidade Neonatal (por 1000 nascidos vivos)"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Antes do IHAC" = "red", "Depois do IHAC" = "blue")) +
  theme(legend.position = "none")



library(dplyr)

load("C:/Users/eduar/Downloads/IE4EV/mortality_data_cefet_20250320.RData")

municipios <- read_excel("C:/Users/eduar/Downloads/IE4EV/municipios.xlsx")

y <- x |> filter(!is.na(CODE_MUNIC))
y$UF <- as.integer(as.integer(y$CODE_MUNIC) / 10000)

UFs <- unique(y$UF)

for (uf in UFs) {
  data <- y |> filter(UF == uf)
  data$UF <- NULL
  save(data, file=sprintf("C:/Users/eduar/Downloads/IE4EV/mortality_data_cefet_%d.RData", uf))
}



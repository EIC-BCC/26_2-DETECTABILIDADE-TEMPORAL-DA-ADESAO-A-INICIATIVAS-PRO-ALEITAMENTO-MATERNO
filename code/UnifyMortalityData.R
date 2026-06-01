config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

# Garantir que data_dir existe
if (!dir.exists(data_dir)) {
  stop("Diretorio data_dir nao existe: ", data_dir)
}

# Listar arquivos no padrão
files <- list.files(
  data_dir,
  pattern = "^mortality_data_cefet_\\d{2}\\.RData$",
  full.names = TRUE
)

if (length(files) == 0) {
  stop("Nenhum arquivo mortality_data_cefet_xx.RData encontrado.")
}

# Ordenar pelos códigos (opcional, mas recomendado)
files <- files[order(as.integer(sub(".*_(\\d{2})\\.RData$", "\\1", files)))]

# Função para carregar cada arquivo
load_rdata <- function(path) {
  env <- new.env(parent = emptyenv())
  load(path, envir = env)
  
  objs <- mget(ls(env), envir = env)
  
  is_tabular <- vapply(
    objs,
    function(x) is.data.frame(x) || tibble::is_tibble(x),
    logical(1)
  )
  
  if (!any(is_tabular)) {
    warning("Nenhum objeto tabular em: ", path)
    return(NULL)
  }
  
  tabular <- objs[is_tabular]
  sizes <- vapply(tabular, nrow, numeric(1))
  df <- tabular[[which.max(sizes)]]
  
  # 🔥 CORREÇÃO AQUI
  df <- df %>%
    dplyr::mutate(
      dplyr::across(
        where(~ inherits(.x, "IDate")),
        ~ as.Date(.x)
      )
    )
  
  # Adicionar UF
  df$uf_code <- as.integer(sub(".*_(\\d{2})\\.RData$", "\\1", path))
  
  return(df)
}

# Carregar todos
data_list <- lapply(files, load_rdata)
data_list <- Filter(Negate(is.null), data_list)

# Combinar tudo
library(dplyr)
mortality_data_cefet_all <- bind_rows(data_list)

# Caminho de saída
output_path <- file.path(data_dir, "mortality_data_cefet_all.RData")

# Salvar como RData
save(mortality_data_cefet_all, file = output_path)

# Mensagem final
message(
  "Arquivo criado: ", output_path,
  " | Linhas: ", nrow(mortality_data_cefet_all),
  " | Colunas: ", ncol(mortality_data_cefet_all)
)
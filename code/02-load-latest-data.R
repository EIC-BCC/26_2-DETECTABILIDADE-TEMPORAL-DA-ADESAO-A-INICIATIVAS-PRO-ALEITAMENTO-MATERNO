config_path <- if (file.exists(file.path("code", "01-config.R"))) file.path("code", "01-config.R") else "01-config.R"
source(config_path)

# use UnifyMortalityData para unir todos os dados

candidate_pattern <- "(dados|mortality|cefet|cnes).*(\\.csv|\\.rds|\\.RData)$"
candidates <- list.files(
  data_dir,
  pattern = candidate_pattern,
  full.names = TRUE,
  recursive = FALSE,
  ignore.case = TRUE
)

if (length(candidates) == 0) {
  stop("Nenhuma base analitica encontrada em data/.")
}

candidates_info <- file.info(candidates)
candidates_tbl <- tibble(
  path = rownames(candidates_info),
  mtime = candidates_info$mtime
) %>%
  arrange(desc(mtime))

load_latest_data <- function(path) {
  ext <- tools::file_ext(path)

  if (tolower(ext) == "csv") {
    return(readr::read_csv(path, show_col_types = FALSE))
  }

  if (tolower(ext) == "rds") {
    return(readRDS(path))
  }

  if (ext == "RData") {
    env <- new.env(parent = emptyenv())
    load(path, envir = env)
    object_names <- ls(env)
    object_values <- mget(object_names, envir = env)

    is_tabular <- vapply(
      object_values,
      function(x) is.data.frame(x) || tibble::is_tibble(x),
      logical(1)
    )

    if (!any(is_tabular)) {
      stop("Arquivo RData sem objeto tabular: ", path)
    }

    tabular_values <- object_values[is_tabular]
    sizes <- vapply(tabular_values, nrow, numeric(1))
    return(tabular_values[[which.max(sizes)]])
  }

  stop("Extensao nao suportada: ", ext)
}

latest_path <- candidates_tbl$path[[1]]
latest_data <- load_latest_data(latest_path)

attr(latest_data, "source_path") <- latest_path
save_object(latest_data, "latest_data.rds")

message("Base carregada: ", latest_path)

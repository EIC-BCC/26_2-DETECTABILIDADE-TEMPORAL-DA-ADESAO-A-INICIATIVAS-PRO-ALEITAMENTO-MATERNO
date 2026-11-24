suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(stringr)
  library(readr)
  library(tibble)
  library(tidyr)
  library(lubridate)
  library(ggplot2)
  library(zoo)
  library(daltoolbox)
  library(geobr)
  library(cowplot)
  library(sf)
})

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

cwd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (basename(cwd) == "code") {
  project_root <- dirname(cwd)
} else if (dir.exists(file.path(cwd, "data")) && dir.exists(file.path(cwd, "code"))) {
  project_root <- cwd
} else {
  project_root <- normalizePath(file.path(cwd, ".."), winslash = "/", mustWork = FALSE)
}

code_dir <- file.path(project_root, "code")
data_dir <- file.path(project_root, "data")
output_dir <- file.path(code_dir, "output")
plots_dir <- file.path(output_dir, "plots")
figures_dir <- file.path(output_dir, "figures")
harbinger_repo <- "C:/Git/dal/harbinger"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

if (!requireNamespace("harbinger", quietly = TRUE)) {
  if (!requireNamespace("pkgload", quietly = TRUE)) {
    stop("Pacote 'pkgload' nao encontrado. Instale-o para carregar o Harbinger local.")
  }
  pkgload::load_all(harbinger_repo, quiet = TRUE)
} else {
  suppressPackageStartupMessages(library(harbinger))
}

if (!"harbinger" %in% loadedNamespaces() && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(harbinger_repo, quiet = TRUE)
}

save_object <- function(object, name) {
  saveRDS(object, file.path(output_dir, name))
}

load_object <- function(name) {
  readRDS(file.path(output_dir, name))
}

save_plot <- function(plot_obj, code, filename, width = 7, height = 4) {
  
  target_dir <- file.path(figures_dir, code)
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  
  ggsave(
    filename = file.path(target_dir, paste0(filename, '.pdf')),
    plot = plot_obj,
    width = width,
    height = height
  )
}


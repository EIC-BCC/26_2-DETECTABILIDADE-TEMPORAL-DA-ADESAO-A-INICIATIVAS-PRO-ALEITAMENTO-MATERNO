base_dir <- if (file.exists(file.path("code", "01-config.R"))) "code" else "."
source(file.path(base_dir, "01-config.R"))
source(file.path(base_dir, "02-load-latest-data.R"))
source(file.path(base_dir, "03-prepare-analysis-base.R"))
source(file.path(base_dir, "04-build-series-by-hospital.R"))
source(file.path(base_dir, "05-run-harbinger-change-points.R"))
source(file.path(base_dir, "06-evaluate-and-summarize.R"))
source(file.path(base_dir, "07-plot-case-studies.R"))

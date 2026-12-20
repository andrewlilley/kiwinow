#!/usr/bin/env Rscript
setwd(Sys.getenv("KIWINOW_ROOT", "."))
for (f in c("R/data.R", "R/model.R", "R/pipeline.R", "R/site.R", list.files("R", "\\.R$", full.names = TRUE))) source(f)
run_nowcast()
